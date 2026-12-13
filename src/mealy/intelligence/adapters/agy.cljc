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
            [clojure.walk :as walk]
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

(def ^:private secret-patterns
  [#"(?i)sk-or-v1-[A-Za-z0-9_-]{8,}"
   #"(?i)sk-[A-Za-z0-9_-]{20,}"
   #"(?i)INV-[A-Z0-9]+-[A-Za-z0-9_-]{4,}"
   #"(?i)(--invite-code\s+)\S+"
   #"(?i)(?:OPENROUTER_API_KEY|API_KEY)\s*[=:]\s*\S+"
   #"(?i)Authorization\s*:\s*Bearer\s+[A-Za-z0-9._-]{8,}"
   #"(?i)Bearer\s+sk-[A-Za-z0-9._-]{8,}"])

(defn scrub-secrets
  "Recursively redacts API keys, Bearer tokens, and invite codes inside `x`
   before emitting canonical `:trace-events`."
  [x]
  (walk/postwalk
   (fn [node]
     (if (string? node)
       (reduce (fn [s pat]
                 (if (= pat #"(?i)(--invite-code\s+)\S+")
                   (str/replace s pat "$1[REDACTED]")
                   (str/replace s pat "[REDACTED]")))
               node
               secret-patterns)
       node))
   x))

(defn- safe-nonneg-long
  [x]
  (when (and (number? x) (>= x 0))
    (long x)))

(defn- extract-usage-fields
  [usage-or-map]
  (if (map? usage-or-map)
    (let [in-raw (or (:input_tokens usage-or-map) (get usage-or-map "input_tokens")
                     (:prompt_tokens usage-or-map) (get usage-or-map "prompt_tokens"))
          out-raw (or (:output_tokens usage-or-map) (get usage-or-map "output_tokens")
                      (:completion_tokens usage-or-map) (get usage-or-map "completion_tokens"))
          think-raw (or (:thinking_tokens usage-or-map) (get usage-or-map "thinking_tokens")
                        (:reasoning_tokens usage-or-map) (get usage-or-map "reasoning_tokens")
                        (:reasoningTokens usage-or-map) (get usage-or-map "reasoningTokens"))
          cache-raw (or (:cache_read_tokens usage-or-map) (get usage-or-map "cache_read_tokens")
                        (:cache_read_input_tokens usage-or-map) (get usage-or-map "cache_read_input_tokens")
                        (:cached_tokens usage-or-map) (get usage-or-map "cached_tokens"))
          in-toks (safe-nonneg-long in-raw)
          out-toks (safe-nonneg-long out-raw)
          think-toks (safe-nonneg-long think-raw)
          cache-toks (safe-nonneg-long cache-raw)
          total-raw (or (:total_tokens usage-or-map) (get usage-or-map "total_tokens")
                        (:totalTokens usage-or-map) (get usage-or-map "totalTokens")
                        (:tokens usage-or-map) (get usage-or-map "tokens")
                        (when (or (some? in-toks) (some? out-toks))
                          (+ (long (or in-toks 0)) (long (or out-toks 0)))))]
      {:tokens (if (number? total-raw) (long total-raw) 0)
       :input-tokens in-toks
       :output-tokens out-toks
       :thinking-tokens think-toks
       :cache-read-tokens cache-toks})
    {:tokens 0
     :input-tokens nil
     :output-tokens nil
     :thinking-tokens nil
     :cache-read-tokens nil}))

(defn- step-update-map
  [ev]
  (or (:step_update ev) (get ev "step_update") ev))

(defn- step-index-of
  [ev]
  (let [su (step-update-map ev)
        idx (or (:step_index su) (get su "step_index"))]
    (when (integer? idx) (long idx))))

(defn- step-state-of
  [ev]
  (let [su (step-update-map ev)
        st (or (:state su) (get su "state"))]
    (when (some? st) (str/upper-case (name st)))))

(defn- extract-tool-record
  [ev seq-pos]
  (let [su (step-update-map ev)
        ti (or (:tool_info su) (get su "tool_info") {})
        tname (str (or (:tool_name su) (get su "tool_name")
                       (:name ti) (get ti "name")
                       "agy_tool"))
        params (or (:parameters ti) (get ti "parameters")
                   (:args su) (get su "args")
                   (:arguments su) (get su "arguments"))
        dur-s (or (:duration_seconds su) (get su "duration_seconds"))
        dur-ms (if (number? dur-s) (long (Math/round (* 1000.0 (double dur-s)))) 10)
        st (step-state-of ev)
        exit-code (if (or (= st "ERROR") (= st "FAILED")) 1 0)]
    {:seq-pos seq-pos
     :step-index (step-index-of ev)
     :state st
     :tool tname
     :args (scrub-secrets params)
     :duration-ms dur-ms
     :exit-code exit-code}))

(defn- build-trace-events
  [tool-records response-text usage-map]
  (let [tool-evs (vec (mapcat
                       (fn [idx tr]
                         (let [base-ts (* (inc idx) 10)]
                           [{:kind :tool-call
                             :ts-ms base-ts
                             :payload (cond-> {:tool (:tool tr)}
                                        (some? (:args tr)) (assoc :args (:args tr))
                                        (some? (:step-index tr)) (assoc :step-index (:step-index tr)))}
                            {:kind :tool-result
                             :ts-ms (+ base-ts 5)
                             :payload {:tool (:tool tr)
                                       :exit-code (:exit-code tr)
                                       :duration-ms (:duration-ms tr)}}]))
                       (range)
                       tool-records))
        think-toks (:thinking-tokens usage-map)
        next-ts (* (+ (count tool-records) 2) 10)
        with-think (if (and (number? think-toks) (pos? (long think-toks)))
                     (conj tool-evs {:kind :thinking
                                     :ts-ms next-ts
                                     :payload {:thinking-tokens (long think-toks)}})
                     tool-evs)]
    (conj with-think
          {:kind :output
           :ts-ms (+ next-ts 10)
           :payload {:text (scrub-secrets response-text)
                     :usage (cond-> {}
                              (some? (:input-tokens usage-map)) (assoc :input (:input-tokens usage-map))
                              (some? (:output-tokens usage-map)) (assoc :output (:output-tokens usage-map))
                              (some? think-toks) (assoc :reasoning think-toks)
                              (some? (:cache-read-tokens usage-map)) (assoc :cacheRead (:cache-read-tokens usage-map)))}})))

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
   into `{:response <string> :tokens <long> :tool-calls <long> :subagents <long> ...}`
   with deduplicated per-step `:trace-events`, `:thinking-tokens`, `:cache-read-tokens`,
   `:num-turns`, and `:duration-ms` on a successful `result` frame, or
   `{:error true :reason <string> :backoff-ms <long> ...}` when an error occurs."
  [raw-events]
  (let [norm-events (keep normalize-event-map raw-events)]
    (if (some #(= % ::unparseable) norm-events)
      {:error true
       :reason "Agy stream contained invalid JSON frame"
       :backoff-ms 1000
       :tool-calls 0
       :subagents 0}
      (loop [evs norm-events
             seq-pos 0
             indexed-tools {}
             anon-tools []
             subagents 0
             deltas []
             last-usage nil
             step-think-sum 0
             step-think-seen? false
             step-cache-sum 0
             step-cache-seen? false
             result-frame nil]
        (if (empty? evs)
          (let [ordered-tools (vec (concat (sort-by :step-index (vals indexed-tools))
                                           anon-tools))
                tools-count (count ordered-tools)]
            (if (nil? result-frame)
              {:error true
               :reason "Agy stream ended before emitting a result frame (unexpected EOF)"
               :backoff-ms 1000
               :tool-calls tools-count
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
                     :tool-calls tools-count
                     :subagents subagents})
                  (let [raw-text (or (:response res-inner) (get res-inner "response")
                                     (:text res-inner) (get res-inner "text")
                                     (when (string? (:result result-frame)) (:result result-frame))
                                     (when (string? (get result-frame "result")) (get result-frame "result"))
                                     (:response result-frame) (get result-frame "response")
                                     (:text result-frame) (get result-frame "text")
                                     (str/join "" deltas))
                        resp-str (str/trim (str (or raw-text "")))
                        usage (or (:usage res-inner) (get res-inner "usage")
                                  (:usage result-frame) (get result-frame "usage")
                                  last-usage
                                  result-frame)
                        parsed-u (extract-usage-fields usage)
                        think-toks (if (some? (:thinking-tokens parsed-u))
                                     (:thinking-tokens parsed-u)
                                     (when step-think-seen? step-think-sum))
                        cache-toks (if (some? (:cache-read-tokens parsed-u))
                                     (:cache-read-tokens parsed-u)
                                     (when step-cache-seen? step-cache-sum))
                        final-u (assoc parsed-u
                                       :thinking-tokens think-toks
                                       :cache-read-tokens cache-toks)
                        num-turns (safe-nonneg-long (or (:num_turns res-inner) (get res-inner "num_turns")
                                                        (:num_turns result-frame) (get result-frame "num_turns")))
                        dur-sec (or (:duration_seconds res-inner) (get res-inner "duration_seconds")
                                    (:duration_seconds result-frame) (get result-frame "duration_seconds"))
                        dur-ms (when (number? dur-sec) (long (Math/round (* 1000.0 (double dur-sec)))))
                        raw-denied (or (:denied_actions res-inner) (get res-inner "denied_actions")
                                       (:denied_actions result-frame) (get result-frame "denied_actions"))
                        denied-actions (if (sequential? raw-denied) (vec raw-denied) [])
                        trace-evs (build-trace-events ordered-tools resp-str final-u)]
                    (cond-> {:response resp-str
                             :tokens (:tokens final-u)
                             :tool-calls tools-count
                             :subagents subagents
                             :denied-actions denied-actions
                             :has-denied-actions? (boolean (seq denied-actions))
                             :trace-events trace-evs}
                      (some? (:input-tokens final-u)) (assoc :input-tokens (:input-tokens final-u))
                      (some? (:output-tokens final-u)) (assoc :output-tokens (:output-tokens final-u))
                      (some? think-toks) (assoc :thinking-tokens think-toks)
                      (some? cache-toks) (assoc :cache-read-tokens cache-toks)
                      (some? num-turns) (assoc :num-turns num-turns)
                      (some? dur-ms) (assoc :duration-ms dur-ms)))))))
          (let [ev (first evs)
                is-tool? (tool-step? ev)
                idx (when is-tool? (step-index-of ev))
                tr (when is-tool? (extract-tool-record ev seq-pos))
                next-indexed (if (and is-tool? (some? idx))
                               (let [prev (get indexed-tools idx)]
                                 (if (or (nil? prev) (not= "DONE" (:state prev)) (= "DONE" (:state tr)))
                                   (assoc indexed-tools idx tr)
                                   indexed-tools))
                               indexed-tools)
                next-anon (if (and is-tool? (nil? idx))
                            (conj anon-tools tr)
                            anon-tools)
                next-subs (if (subagent-step? ev) (inc subagents) subagents)
                delta (text-delta-of ev)
                next-deltas (if (string? delta) (conj deltas delta) deltas)
                ev-usage (or (get-in ev [:step_update :usage])
                             (get-in ev ["step_update" "usage"])
                             (:usage ev)
                             (get ev "usage"))
                next-usage (or ev-usage last-usage)
                st-done-resp? (and (= "DONE" (step-state-of ev))
                                   (let [st (step-type-of ev)]
                                     (or (= st "agent_response") (= st :agent_response)))
                                   (map? ev-usage))
                step-u (when st-done-resp? (extract-usage-fields ev-usage))
                next-think-sum (if (some? (:thinking-tokens step-u))
                                 (+ step-think-sum (long (:thinking-tokens step-u)))
                                 step-think-sum)
                next-think-seen? (or step-think-seen? (some? (:thinking-tokens step-u)))
                next-cache-sum (if (some? (:cache-read-tokens step-u))
                                 (+ step-cache-sum (long (:cache-read-tokens step-u)))
                                 step-cache-sum)
                next-cache-seen? (or step-cache-seen? (some? (:cache-read-tokens step-u)))]
            (if (result-event? ev)
              (recur '() (inc seq-pos) next-indexed next-anon next-subs next-deltas next-usage
                     next-think-sum next-think-seen? next-cache-sum next-cache-seen? ev)
              (recur (rest evs) (inc seq-pos) next-indexed next-anon next-subs next-deltas next-usage
                     next-think-sum next-think-seen? next-cache-sum next-cache-seen? result-frame))))))))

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
