(ns mealy.intelligence.llm
  "Pure helper functions for LLM orchestration.
   Extracts provider routing, response parsing, and consent evaluation
   from the reducer so they can be reused across different contexts."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.intelligence.adapters.gemini :as gemini]
            [mealy.intelligence.adapters.hatch :as hatch]
            [mealy.intelligence.adapters.llama :as llama]
            [mealy.intelligence.adapters.openrouter :as openrouter]
            [mealy.intelligence.core :as intel]))

(defn- now-ms []
  #?(:clj (System/currentTimeMillis)
     :cljs (.now js/Date)))

(defn route-llm-request
  "Pure function to select the best provider, construct an HTTP request action,
   and update the state with the selected provider.
   Accepts an optional opts map with:
     :fallback — strategy for failure recovery:
       :downgrade (default) — on failure, try the next-best provider
       :retry               — on failure, retry the same provider with backoff
     :exclude-providers — set of provider IDs to skip (used internally for downgrade chains)"
  ([state messages required-complexity estimated-tokens callback-event]
   (route-llm-request state messages required-complexity estimated-tokens callback-event {}))
  ([state messages required-complexity estimated-tokens callback-event opts]
   (let [providers (get-in state [:memory :providers] {})
         exclude (get opts :exclude-providers #{})
         eligible (into {} (remove (fn [[k _]] (exclude k)) providers))
         fallback-strategy (get opts :fallback :downgrade)
         best-provider-id (intel/select-best-provider eligible required-complexity estimated-tokens)]
     (if best-provider-id
       (let [provider (get providers best-provider-id)
             url (:url provider)
             model (:model provider)
             api-key (:api-key provider)
             ;; Hatch IPC socket path + slug; defaults are the daemon-owned
             ;; inference socket (HATCH_SPACE_INFERENCE_SOCKET) and the mealy slug.
             socket-path (or (:socket-path provider) "/run/hatch/sandbox/space-inference.sock")
             slug (or (:slug provider) "mealy")
             [action-type req] (case (:adapter-type provider)
                                 :gemini [:http-request (gemini/build-request api-key model messages)]
                                 :llama [:http-request (llama/build-request url model messages)]
                                 :hatch [:ipc-request (hatch/build-request socket-path slug messages)]
                                 :agy [:agy-turn (agy/build-request messages provider)]
                                 :openrouter [:http-request (openrouter/build-request
                                                             api-key model messages
                                                             {:url url
                                                              :referer (:referer provider)
                                                              :title (:title provider)
                                                              :instructions (:instructions provider)
                                                              :max-output-tokens (:max-output-tokens provider)})])
             ;; Store routing context so response handlers can reroute on failure
             new-state (-> state
                           (assoc-in [:memory :active-provider] best-provider-id)
                           (assoc-in [:memory :llm-routing-context]
                                     {:messages messages
                                      :required-complexity required-complexity
                                      :estimated-tokens estimated-tokens
                                      :callback-event callback-event
                                      :fallback fallback-strategy
                                      :exclude-providers (conj exclude best-provider-id)}))]
         {:state new-state
          :actions [{:type action-type
                     :req req
                     :callback-event callback-event}]})
       {:state (-> state
                   (assoc :phase :idle)
                   (assoc :last-error "No available provider for request")
                   (update :memory dissoc :llm-routing-context))
        :actions []}))))

(defn reroute-on-failure
  "When an LLM response indicates an error, attempt to reroute using the stored
   routing context and fallback strategy. Returns nil if no reroute is possible
   (caller should handle the error normally)."
  [state]
  (when-let [ctx (get-in state [:memory :llm-routing-context])]
    (let [{:keys [messages required-complexity estimated-tokens
                  callback-event fallback exclude-providers]} ctx]
      (case fallback
        :downgrade
        (let [result (route-llm-request state messages required-complexity
                                        estimated-tokens callback-event
                                        {:fallback :downgrade
                                         :exclude-providers (or exclude-providers #{})})]
          (when (seq (:actions result))
            result))

        :retry
        ;; Retry emits an inject-event to let the backoff timer expire, then re-routes
        ;; The caller (update-provider-state) already set the backoff on the provider
        {:state (update state :memory dissoc :llm-routing-context)
         :actions [{:type :inject-event
                    :event [:retry-llm-request ctx]}]}

        ;; Unknown strategy — no reroute
        nil))))

(defn parse-llm-response
  "Pure function to route the response to the correct parser based on the active provider.
   When the provider is unknown (e.g., :active-provider was cleared by a concurrent response),
   auto-detects format by trying Gemini first, then falling back to raw body extraction.
   Note: :body in response-data may be pre-parsed EDN (via :http-request auto-parsing)
   or a raw string."
  [state response-data]
  (let [provider-id (get-in state [:memory :active-provider])
        provider (get-in state [:memory :providers provider-id])
        adapter-type (:adapter-type provider)]
    (case adapter-type
      :gemini (gemini/parse-response response-data)
      :llama (llama/parse-response response-data)
      :hatch (hatch/parse-response response-data)
      :agy (agy/parse-response response-data)
      :openrouter (openrouter/parse-response response-data)
      ;; Fallback: provider unknown (race condition). Try Gemini format first,
      ;; since it's the most structured. If that fails, use raw body.
      (if (:error response-data)
        {:error true :reason (:reason response-data) :backoff-ms 1000}
        (let [gemini-result (try (gemini/parse-response response-data) (catch #?(:clj Exception :cljs :default) _ nil))]
          (if (and gemini-result (:response gemini-result) (not (:error gemini-result)))
            gemini-result
            (let [body (:body response-data)]
              {:response (if (string? body) body (pr-str body))
               :tokens 0})))))))

(defn update-provider-state
  "Pure function to apply budget deductions or backoffs based on parsed response."
  [state parsed-response]
  (let [provider-id (get-in state [:memory :active-provider])
        provider (get-in state [:memory :providers provider-id])
        now (now-ms)]
    (if provider-id
      (let [updated-provider (if (:error parsed-response)
                               (intel/set-backoff provider (or (:backoff-ms parsed-response) 1000) now)
                               (intel/deduct-budget provider (:tokens parsed-response)))
            new-state (-> state
                          (assoc-in [:memory :providers provider-id] updated-provider)
                          (update :memory dissoc :active-provider))]
        new-state)
      state)))

(defn parse-consent
  "Pure function to parse the LLM's response string.
  Returns a map containing :consent (boolean) and the original :response."
  [response]
  (let [response-str (if response (str response) "")
        upper (str/upper-case response-str)
        consent? (and (str/includes? upper "CONSENT")
                      (not (str/includes? upper "OBJECTION")))]
    {:consent consent?
     :response response-str}))

(defn extract-edn-array
  "Helper to safely extract an EDN array of action maps from an LLM response.
   Filters out any entries that are not maps with a :type keyword."
  [s]
  (try
    (let [m (re-find #"(?s)\[.*\]" (or s ""))]
      (if m
        (let [parsed (edn/read-string m)]
          (if (vector? parsed)
            (filterv #(and (map? %) (:type %)) parsed)
            []))
        []))
    (catch #?(:clj Exception :cljs :default) _ [])))
