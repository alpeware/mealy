(ns mealy.intelligence.adapters.agy
  "Headless Streaming Agy Adapter for Mealy Intelligence.
   Routes LLM turns through a long-lived `agy --input-format stream-json
   --output-format stream-json --model <model> --dangerously-skip-permissions`
   process, preserving conversation state across turns.

   Wire protocol (matching Bitecho's `dev/bitecho/experiments/runner.clj`):
   - Each turn writes one NDJSON user frame to stdin:
     `{\"event\":\"user\",\"message\":{\"content\":<turn-text>}}`
   - Stdout emits NDJSON frames (`init`, `step_update`, `result`):
     - Tool executions appear as `step_update` frames with `\"step_type\":\"tool\"`.
     - Subagent invocations carry `\"subagent_info\"`.
     - The turn terminates when `{\"event\":\"result\",\"result\":{...}}` arrives.
   - Timeout or unexpected EOF before the `result` frame is an explicit error
     (never silent).

   This namespace is 100% pure (Sans-IO `.cljc`). Process spawning, stdin/stdout
   streaming, and session lifecycle live in `mealy.runtime.jvm.process`."
  (:require [clojure.string :as str]
            [mealy.sandbox.policy :as policy]
            #?(:clj [cheshire.core :as json])))

(defn- encode-json [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

(defn- decode-json [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

(def supported-agy-models
  "Canonical set of valid model identifiers supported by `agy --model <model>`,
   aliased directly from `mealy.sandbox.policy/supported-agy-models` (MEALY-BIP-002 Gate 5)."
  policy/supported-agy-models)

(def default-model
  "Default headless `agy` model when none is specified in provider config."
  "gemini-4-neon-low")

(def default-timeout-ms
  "Default per-turn deadline in milliseconds (120 seconds)."
  120000)

(defn valid-model?
  "Returns true if `model` is in `supported-agy-models`."
  [model]
  (contains? supported-agy-models model))

(defn- system-content
  "Content of the first system message, or nil when there is none."
  [messages]
  (when (sequential? messages)
    (:content (first (filter #(= (:role %) "system") messages)))))

(defn- render-non-system-messages
  "Renders non-system messages as `\"role: content\"` lines."
  [messages]
  (if (string? messages)
    messages
    (->> messages
         (remove #(= (:role %) "system"))
         (map (fn [m] (str (:role m) ": " (:content m))))
         (str/join "\n"))))

(defn- render-latest-delta-message
  "Renders only the latest non-system message (or string) for Turn 2+ delta-only framing."
  [messages]
  (if (string? messages)
    messages
    (if-let [last-msg (last (remove #(= (:role %) "system") messages))]
      (str (:role last-msg) ": " (:content last-msg))
      "")))

(defn build-request
  "Pure function to build an `:agy-turn` request descriptor map.
   Accepts either `(build-request messages config)` or
   `(build-request model working-dir messages & [opts])`.
   MEALY-BIP-002 L2: When `(pos? (long (or (:turn-index cfg) 0)))` or `(:initialized? cfg)`
   is true, omits `:system` and sends strictly `:delta-prompt` or the latest non-system
   message so long-lived streaming `agy` sessions never re-flatten prior history."
  ([messages-or-prompt config]
   (let [cfg (or config {})
         model (or (:model cfg) (:model-type cfg) default-model)
         working-dir (str (or (:working-dir cfg) (:workspace-dir cfg) "."))
         timeout-ms (long (or (:timeout-ms cfg) default-timeout-ms))
         stream-log-path (:stream-log-path cfg)
         seat-id (:seat-id cfg)
         session-key (:session-key cfg)
         delta-mode? (boolean (or (:initialized? cfg)
                                  (pos? (long (or (:turn-index cfg) 0)))))
         sys (when-not delta-mode?
               (or (:system cfg) (system-content messages-or-prompt)))
         user-body (if delta-mode?
                     (str (or (:delta-prompt cfg) (render-latest-delta-message messages-or-prompt)))
                     (render-non-system-messages messages-or-prompt))
         turn-text (if (and sys (not (str/blank? sys)))
                     (str "system: " sys "\n\n" user-body)
                     user-body)
         frame {"event" "user"
                "message" {"content" turn-text}}]
     (when-not (or (:allow-unlisted-model? cfg) (valid-model? model))
       (throw (ex-info (str "Unsupported agy model: " model)
                       {:model model :supported-models supported-agy-models})))
     (cond-> {:model model
              :working-dir working-dir
              :prompt turn-text
              :frame frame
              :ndjson-line (str (encode-json frame) "\n")
              :timeout-ms timeout-ms
              :delta-mode? delta-mode?}
       (some? seat-id) (assoc :seat-id seat-id)
       (some? session-key) (assoc :session-key session-key)
       (and sys (not (str/blank? sys))) (assoc :system sys)
       stream-log-path (assoc :stream-log-path (str stream-log-path)))))
  ([model working-dir messages]
   (build-request messages {:model model :working-dir working-dir}))
  ([model working-dir messages opts]
   (build-request messages (assoc (or opts {}) :model model :working-dir working-dir))))

(defn- normalize-event-map
  "Coerces a raw NDJSON line or map into a keyword-keyed map, or `::unparseable`."
  [ev]
  (cond
    (map? ev) ev
    (string? ev) (let [trimmed (str/trim ev)]
                   (if (str/blank? trimmed)
                     nil
                     (try
                       (decode-json trimmed)
                       (catch #?(:clj Exception :cljs :default) _
                         ::unparseable))))
    :else ::unparseable))

(defn- step-type-of
  [ev]
  (or (:step_type ev) (get ev "step_type")
      (get-in ev [:step_update :step_type])
      (get-in ev ["step_update" "step_type"])
      (:type ev) (get ev "type")))

(defn- tool-step?
  [ev]
  (let [st (step-type-of ev)]
    (or (= st "tool")
        (= st :tool)
        (= st "tool_use")
        (contains? ev :tool_calls)
        (contains? ev "tool_calls"))))

(defn- subagent-step?
  [ev]
  (or (some? (:subagent_info ev))
      (some? (get ev "subagent_info"))
      (some? (get-in ev [:step_update :subagent_info]))
      (some? (get-in ev ["step_update" "subagent_info"]))))

(defn- text-delta-of
  [ev]
  (let [st (step-type-of ev)]
    (when (or (= st "agent_response") (= st :agent_response) (nil? st))
      (or (get-in ev [:step_update :text_delta])
          (get-in ev ["step_update" "text_delta"])
          (:text_delta ev)
          (get ev "text_delta")))))

(defn- result-event?
  [ev]
  (let [e (or (:event ev) (get ev "event"))]
    (or (= e "result") (= e :result))))

(defn- extract-usage-fields
  [usage-or-map]
  (if (map? usage-or-map)
    (let [in-raw (or (:input_tokens usage-or-map) (get usage-or-map "input_tokens")
                     (:prompt_tokens usage-or-map) (get usage-or-map "prompt_tokens"))
          out-raw (or (:output_tokens usage-or-map) (get usage-or-map "output_tokens")
                      (:completion_tokens usage-or-map) (get usage-or-map "completion_tokens"))
          in-toks (when (number? in-raw) (long in-raw))
          out-toks (when (number? out-raw) (long out-raw))
          total-raw (or (:total_tokens usage-or-map) (get usage-or-map "total_tokens")
                        (:totalTokens usage-or-map) (get usage-or-map "totalTokens")
                        (:tokens usage-or-map) (get usage-or-map "tokens")
                        (when (or (some? in-toks) (some? out-toks))
                          (+ (long (or in-toks 0)) (long (or out-toks 0)))))]
      {:tokens (if (number? total-raw) (long total-raw) 0)
       :input-tokens in-toks
       :output-tokens out-toks})
    {:tokens 0 :input-tokens nil :output-tokens nil}))

(defn- rate-limited-reason?
  [status error-code reason]
  (let [r-lower (str/lower-case (str (or reason "")))
        c-lower (str/lower-case (str (or error-code "")))]
    (or (= status 429)
        (= c-lower "rate_limited")
        (= c-lower "rate-limited")
        (str/includes? r-lower "429")
        (str/includes? r-lower "rate_limited")
        (str/includes? r-lower "rate limit"))))

(defn fold-stream-events
  "Pure function folding a sequence of `stream-json` events (maps or raw JSON lines)
   into `{:response <string> :tokens <long> :tool-calls <long> :subagents <long>}`
   on a successful `result` frame, or `{:error true :reason <string> :backoff-ms <long> ...}`
   when an error occurs or the stream ends without a `result` frame."
  [raw-events]
  (let [norm-events (keep normalize-event-map raw-events)]
    (if (some #(= % ::unparseable) norm-events)
      {:error true
       :reason "Agy stream contained invalid JSON frame"
       :backoff-ms 1000
       :tool-calls 0
       :subagents 0}
      (loop [evs norm-events
             tools 0
             subagents 0
             deltas []
             last-usage nil
             result-frame nil]
        (if (empty? evs)
          (if (nil? result-frame)
            {:error true
             :reason "Agy stream ended before emitting a result frame (unexpected EOF)"
             :backoff-ms 1000
             :tool-calls tools
             :subagents subagents}
            (let [res-inner (let [r (or (:result result-frame) (get result-frame "result"))]
                              (if (map? r) r {}))
                  res-status (or (:status res-inner) (get res-inner "status")
                                 (:status result-frame) (get result-frame "status"))
                  err-val (or (:error res-inner) (get res-inner "error")
                              (:error result-frame) (get result-frame "error"))
                  err-code (or (:error_code res-inner) (get res-inner "error_code")
                               (:error_code result-frame) (get result-frame "error_code"))
                  failed? (or (boolean err-val)
                              (false? (:ok result-frame))
                              (contains? #{"ERROR" "FAILED" :error :failed} res-status))]
              (if failed?
                (let [reason (str (or err-val (str "Agy result status: " res-status)))]
                  {:error true
                   :reason reason
                   :backoff-ms (if (rate-limited-reason? nil err-code reason) 60000 1000)
                   :tool-calls tools
                   :subagents subagents})
                (let [raw-text (or (:response res-inner) (get res-inner "response")
                                   (:text res-inner) (get res-inner "text")
                                   (when (string? (:result result-frame)) (:result result-frame))
                                   (when (string? (get result-frame "result")) (get result-frame "result"))
                                   (:response result-frame) (get result-frame "response")
                                   (:text result-frame) (get result-frame "text")
                                   (str/join "" deltas))
                      usage (or (:usage res-inner) (get res-inner "usage")
                                (:usage result-frame) (get result-frame "usage")
                                last-usage
                                result-frame)
                      {:keys [tokens input-tokens output-tokens]} (extract-usage-fields usage)
                      raw-denied (or (:denied_actions res-inner) (get res-inner "denied_actions")
                                     (:denied_actions result-frame) (get result-frame "denied_actions"))
                      denied-actions (if (sequential? raw-denied) (vec raw-denied) [])]
                  (cond-> {:response (str/trim (str (or raw-text "")))
                           :tokens tokens
                           :tool-calls tools
                           :subagents subagents
                           :denied-actions denied-actions
                           :has-denied-actions? (boolean (seq denied-actions))}
                    (some? input-tokens) (assoc :input-tokens input-tokens)
                    (some? output-tokens) (assoc :output-tokens output-tokens))))))
          (let [ev (first evs)
                next-tools (if (tool-step? ev) (inc tools) tools)
                next-subs (if (subagent-step? ev) (inc subagents) subagents)
                delta (text-delta-of ev)
                next-deltas (if (string? delta) (conj deltas delta) deltas)
                ev-usage (or (get-in ev [:step_update :usage])
                             (get-in ev ["step_update" "usage"])
                             (:usage ev)
                             (get ev "usage"))
                next-usage (or ev-usage last-usage)]
            (if (result-event? ev)
              (recur '() next-tools next-subs next-deltas next-usage ev)
              (recur (rest evs) next-tools next-subs next-deltas next-usage result-frame))))))))

(defn parse-response
  "Pure function to parse the response envelope delivered by `:agy-turn`.
   Accepts `:body` as:
   - `{:events [...]}` (from `mealy.runtime.jvm.process/send-agy-turn!`),
   - a vector/sequence of NDJSON event maps or raw JSON lines,
   - a raw multiline NDJSON string, or
   - a single `result` event map.
   Returns `{:response <string> :tokens <long> :tool-calls <long> :subagents <long>}`
   on success, or `{:error true :reason <string> :backoff-ms <long>}` on failure."
  [response-map]
  (let [status (or (:status response-map) 200)
        body (if (contains? response-map :body)
               (:body response-map)
               (when (:events response-map)
                 (:events response-map)))]
    (cond
      (:error response-map)
      (let [reason (or (:reason response-map)
                       (when (map? body) (:reason body))
                       (when (map? body) (:error body))
                       (str "Agy turn error: " status))]
        {:error true
         :reason reason
         :backoff-ms (if (rate-limited-reason? status (:error_code body) reason) 60000 1000)})

      (and (map? body) (or (:timed-out? body) (:eof? body) (:error body)))
      (let [reason (or (:reason body)
                       (:error body)
                       (if (:timed-out? body)
                         "Agy turn timed out waiting for result frame"
                         "Agy process closed stdout before emitting result frame"))]
        {:error true
         :reason (str reason)
         :backoff-ms (if (rate-limited-reason? status (:error_code body) reason) 60000 1000)})

      (or (< status 200) (>= status 300))
      (let [reason (or (when (map? body) (or (:reason body) (:error body)))
                       (str "Agy process error: " status))]
        {:error true
         :reason (str reason)
         :backoff-ms (if (rate-limited-reason? status nil reason) 60000 1000)})

      (and (map? body) (sequential? (:events body)))
      (fold-stream-events (:events body))

      (sequential? body)
      (fold-stream-events body)

      (string? body)
      (let [lines (remove str/blank? (str/split-lines body))]
        (if (empty? lines)
          {:error true
           :reason "Agy stream was empty (no result frame)"
           :backoff-ms 1000}
          (fold-stream-events lines)))

      (and (map? body) (result-event? body))
      (fold-stream-events [body])

      :else
      {:error true
       :reason "Agy response missing stream events or result frame"
       :backoff-ms 1000})))
