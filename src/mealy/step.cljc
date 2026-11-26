(ns mealy.step
  "MEALY-BIP-001 M5: `mealy-step` Pure Two-Phase Reducer & CLI Surface.

   Packages the host-driven inverted reducer loop into two pure, stateless phases
   backed by M1 (`mealy.graph.runtime` hash-chain tips), M3 (`agy-remote`), and
   M4 (`mealy.event.source` middleware):

   1. `step-begin`: event + middleware-state + chain-tip ->
      - `{:status :dropped :diagnose ... :middleware-state ... :chain-tip ...}` or
      - `{:status :awaiting-completion :prompt ... :pending-turn ... :event-log-entries [...] :chain-tip ... :middleware-state ...}`
   2. `step-complete`: pending-turn + completion ->
      - `{:status :completed :response ... :actions [...] :event-log-entries [...] :chain-tip ...}`

   Zero Bitecho or clj-einsum dependencies. 100% cross-platform .cljc (JVM & Node.js)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [mealy.event.source :as source]
            [mealy.graph.runtime :as runtime]
            [mealy.intelligence.adapters.agy-remote :as agy-remote]
            #?(:clj [cheshire.core :as json]))
  #?(:clj (:gen-class)))

;; =============================================================================
;; 1. Cross-Platform JSON / EDN Helpers
;; =============================================================================

(defn encode-json
  "Encodes a Clojure value as a JSON string."
  [v]
  #?(:clj (json/generate-string v)
     :cljs (.stringify js/JSON (clj->js v))))

(defn decode-json
  "Decodes a JSON string into keywordized Clojure data."
  [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

;; =============================================================================
;; 2. M1 Hash-Chained Event-Log Helpers
;; =============================================================================

(def default-chain-tip
  "Initial M1 hash-chain tip `{:tx 0 :prev-hash GENESIS-HASH}`."
  {:tx 0 :prev-hash runtime/GENESIS-HASH})

(defn append-chain-entry
  "Appends one deterministic M1-compatible event-log envelope to `chain-tip`.
   Returns `[envelope next-chain-tip]`."
  [chain-tip source target payload]
  (let [tip (runtime/validate-chain-tip! (or chain-tip default-chain-tip))
        next-tx (inc (long (:tx tip)))
        prev-hash (:prev-hash tip)
        h (runtime/compute-event-hash prev-hash source target payload)
        envelope {:event/tx next-tx
                  :event/prev-hash prev-hash
                  :event/hash h
                  :event/source source
                  :event/target target
                  :event/payload payload}]
    [envelope {:tx next-tx :prev-hash h}]))

;; =============================================================================
;; 3. Prompt & Action Helpers
;; =============================================================================

(defn- default-prompt-for-event
  "Builds a deterministic prompt string from an incoming event map when no
   explicit `:prompt` is supplied."
  [event]
  (let [from (or (:from_petname event) (:from-petname event) (:from event) "unknown")
        subnet (or (:subnet_id event) (:subnet-id event) (:subnet event) "dm")
        text (or (:text event) (:body event) (pr-str event))]
    (str "Incoming event from " from " on " subnet ":\n" text)))

(defn extract-actions
  "Extracts structured action maps from completion `:text` when JSON is present
   (supporting fenced ```json blocks, single JSON objects, or JSON arrays).
   Falls back to `[{:type :raw :text text}]` for plain-text completions."
  [text]
  (let [trimmed (str/trim (or text ""))]
    (if (str/blank? trimmed)
      []
      (let [candidate (if-let [[_ inner] (re-find #"(?s)```(?:json)?\s*\n?(.*?)\n?```" trimmed)]
                        (str/trim inner)
                        trimmed)
            parsed (when (or (str/starts-with? candidate "{")
                             (str/starts-with? candidate "["))
                     (try
                       (decode-json candidate)
                       (catch #?(:clj Exception :cljs :default) _
                         nil)))]
        (cond
          (map? parsed) [parsed]
          (sequential? parsed) (vec parsed)
          :else [{:type :raw :text text}])))))

;; =============================================================================
;; 4. Pure Two-Phase Reducer API (`step-begin` / `step-complete`)
;; =============================================================================

(defn step-begin
  "Phase 1 of `mealy-step`:
   1. Optionally applies M4 middleware (`:middleware-state` or `:middleware-opts`).
      If dropped, returns `{:status :dropped :diagnose ... :middleware-state ... :chain-tip ...}`.
   2. Chains an `:ingress` envelope onto M1 `:chain-tip`.
   3. Calls M3 `agy-remote/prepare-turn` to emit `:prompt`, `:system`, `:json-schema`,
      and a serializable `:pending-turn` checkpoint embedding the updated `:chain-tip`."
  [{:keys [event middleware-state middleware-opts chain-tip prompt system
           messages json-schema model turn-id now-ms]}]
  (let [tip (runtime/validate-chain-tip! (or chain-tip default-chain-tip))
        now (long (or now-ms 0))
        mw-state (or middleware-state
                     (when middleware-opts
                       (source/init-middleware-state middleware-opts)))
        [mw-state' mw-result] (if mw-state
                                (source/apply-middleware mw-state event now)
                                [nil {:action :pass :event event}])]
    (if (= :drop (:action mw-result))
      (cond-> {:status :dropped
               :reason (:reason mw-result)
               :diagnose (:diagnose mw-result)
               :chain-tip tip}
        mw-state' (assoc :middleware-state mw-state'))
      (let [[ingress-env tip'] (append-chain-entry tip
                                                   [:host :ingress]
                                                   [:mealy :step]
                                                   {:event event})
            prompt-text (or prompt (default-prompt-for-event event))
            req (cond-> {:prompt prompt-text
                         :chain-tip tip'}
                  system (assoc :system system)
                  messages (assoc :messages messages)
                  json-schema (assoc :json-schema json-schema)
                  model (assoc :model model)
                  turn-id (assoc :turn-id turn-id))
            envelope (agy-remote/prepare-turn req {:created-at-ms now})
            pending-turn (assoc (:pending-turn envelope)
                                :event event
                                :chain-tip tip')]
        (cond-> {:status :awaiting-completion
                 :turn-id (:turn-id envelope)
                 :prompt (:prompt envelope)
                 :pending-turn pending-turn
                 :event-log-entries [ingress-env]
                 :chain-tip tip'}
          (:system envelope) (assoc :system (:system envelope))
          (:messages envelope) (assoc :messages (:messages envelope))
          (:json-schema envelope) (assoc :json-schema (:json-schema envelope))
          (:model envelope) (assoc :model (:model envelope))
          mw-state' (assoc :middleware-state mw-state'))))))

(defn step-complete
  "Phase 2 of `mealy-step`:
   1. Validates `:pending-turn` and `:completion` via M3 `agy-remote/finish-turn`.
   2. Chains a `:completion` envelope onto M1 `:chain-tip` (defaulting to
      `(:chain-tip pending-turn)`).
   3. Extracts structured `:actions` and returns `:status :completed`."
  [{:keys [pending-turn completion chain-tip]}]
  (let [token (agy-remote/validate-pending-turn! pending-turn)
        base-tip (runtime/validate-chain-tip! (or chain-tip (:chain-tip token) default-chain-tip))
        resp (agy-remote/finish-turn token completion)
        actions (if (:error resp)
                  []
                  (extract-actions (:text resp)))
        [comp-env tip'] (append-chain-entry base-tip
                                            [:host :llm]
                                            [:mealy :step]
                                            {:turn-id (:turn-id token)
                                             :response resp
                                             :actions actions})]
    {:status :completed
     :turn-id (:turn-id token)
     :response resp
     :actions actions
     :event-log-entries [comp-env]
     :chain-tip tip'}))

;; =============================================================================
;; 5. CLI Surface (`step` / `complete`)
;; =============================================================================

(defn- read-text
  [path]
  #?(:clj (if (= path "-")
            (slurp *in*)
            (slurp path))
     :cljs (let [fs (js/require "fs")]
             (if (= path "-")
               (.readFileSync fs 0 "utf8")
               (.readFileSync fs path "utf8")))))

(defn- parse-payload
  [s]
  (let [trimmed (str/trim (or s ""))]
    (cond
      (str/blank? trimmed) {}
      (or (str/starts-with? trimmed "{")
          (str/starts-with? trimmed "[")) (decode-json trimmed)
      :else (edn/read-string trimmed))))

(defn- parse-cli-args
  [args]
  (let [cmd (first args)]
    (loop [rest-args (rest args)
           opts {:cmd cmd :format :json}]
      (if (empty? rest-args)
        opts
        (let [[flag val & more] rest-args]
          (case flag
            "--input" (recur more (assoc opts :input val))
            "--pending-turn" (recur more (assoc opts :pending-turn val))
            "--completion" (recur more (assoc opts :completion val))
            "--format" (recur more (assoc opts :format (keyword (str/lower-case (or val "json")))))
            (throw (ex-info (str "Unknown mealy-step flag: " flag)
                            {:flag flag :args args}))))))))

(defn run-cli
  "Pure-ish CLI dispatcher for `mealy-step`. Returns `[exit-code output-string]`."
  [args]
  (let [{:keys [cmd input pending-turn completion format]} (parse-cli-args args)
        base-map (if input
                   (parse-payload (read-text input))
                   {})
        res (case cmd
              "step" (step-begin base-map)
              "complete" (let [pt (if pending-turn
                                    (parse-payload (read-text pending-turn))
                                    (:pending-turn base-map))
                               comp-val (cond
                                          (and completion (str/starts-with? completion "@"))
                                          (parse-payload (read-text (subs completion 1)))
                                          (some? completion) completion
                                          :else (:completion base-map))]
                           (step-complete (assoc base-map
                                                 :pending-turn pt
                                                 :completion comp-val)))
              (throw (ex-info (str "Unknown mealy-step command: " cmd " (expected step|complete)")
                              {:cmd cmd})))
        out-str (case format
                  :edn (pr-str res)
                  :json (encode-json res)
                  (throw (ex-info (str "Unsupported --format: " format) {:format format})))]
    [0 out-str]))

(defn -main
  "CLI entrypoint for `mealy-step` (`step` | `complete`)."
  [& args]
  (try
    (let [[code out] (run-cli args)]
      (println out)
      #?(:clj (System/exit code)
         :cljs (.exit js/process code)))
    (catch #?(:clj Exception :cljs :default) e
      (let [err {:ok false
                 :error (or (ex-message e) (str e))
                 :data (ex-data e)}]
        (println (encode-json err))
        #?(:clj (System/exit 1)
           :cljs (.exit js/process 1))))))
