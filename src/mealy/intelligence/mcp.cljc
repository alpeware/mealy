(ns mealy.intelligence.mcp
  "Pure Sans-IO Model Context Protocol (MCP) JSON-RPC 2.0 Client & Bounded Tool Loop.
   Frames MCP stdio requests (`initialize`, `notifications/initialized`, `tools/list`, `tools/call`),
   decodes JSON-RPC responses cleanly, and drives a deterministic bounded multi-turn tool loop
   on top of `mealy.intelligence.adapters.openrouter`."
  (:require #?(:clj [cheshire.core :as json])
            [clojure.string :as str]
            [mealy.intelligence.adapters.openrouter :as openrouter]))

(def default-protocol-version
  "Canonical MCP JSON-RPC protocol version supported by bitecho-mcp."
  "2024-11-05")

(def ^:private default-max-tool-turns 5)
(def ^:private max-allowed-tool-turns 16)

(defn- decode-json [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

(defn initialize-request
  "Builds an MCP `initialize` JSON-RPC 2.0 request map."
  ([id] (initialize-request id "mealy" "0.1.0"))
  ([id client-name client-version]
   {:jsonrpc "2.0"
    :id id
    :method "initialize"
    :params {:protocolVersion default-protocol-version
             :capabilities {}
             :clientInfo {:name (str client-name)
                          :version (str client-version)}}}))

(defn initialized-notification
  "Builds an MCP `notifications/initialized` JSON-RPC 2.0 notification map."
  []
  {:jsonrpc "2.0"
   :method "notifications/initialized"})

(defn tools-list-request
  "Builds an MCP `tools/list` JSON-RPC 2.0 request map."
  [id]
  {:jsonrpc "2.0"
   :id id
   :method "tools/list"})

(defn tools-call-request
  "Builds an MCP `tools/call` JSON-RPC 2.0 request map."
  [id tool-name arguments]
  {:jsonrpc "2.0"
   :id id
   :method "tools/call"
   :params {:name (str tool-name)
            :arguments (if (map? arguments) arguments {})}})

(defn parse-jsonrpc-response
  "Parses a JSON-RPC 2.0 response line or map into `{:ok? :id :result}` or `{:ok? false :id :error :reason}`."
  [line-or-map]
  (let [parsed (cond
                 (map? line-or-map) line-or-map
                 (string? line-or-map) (try
                                         (let [d (decode-json line-or-map)]
                                           (when (map? d) d))
                                         (catch #?(:clj Exception :cljs :default) _ nil))
                 :else nil)]
    (cond
      (not (map? parsed))
      {:ok? false :reason "Malformed JSON-RPC response"}

      (some? (:error parsed))
      {:ok? false
       :id (:id parsed)
       :error (:error parsed)
       :reason (str (or (get-in parsed [:error :message])
                        (:error parsed)))}

      :else
      {:ok? true
       :id (:id parsed)
       :result (:result parsed)})))

(defn extract-tool-result-text
  "Extracts text content from an MCP `tools/call` result map."
  [rpc-result]
  (cond
    (string? rpc-result) rpc-result
    (map? rpc-result) (let [content (or (:content rpc-result) (get rpc-result "content"))]
                        (cond
                          (string? content) content
                          (sequential? content)
                          (->> content
                               (keep (fn [item]
                                       (cond
                                         (string? item) item
                                         (map? item) (or (:text item) (get item "text"))
                                         :else nil)))
                               (str/join "\n"))
                          :else (pr-str rpc-result)))
    (nil? rpc-result) ""
    :else (pr-str rpc-result)))

(defn- clamp-max-turns [max-turns]
  (if (number? max-turns)
    (min max-allowed-tool-turns (max 1 (long max-turns)))
    default-max-tool-turns))

(defn init-tool-loop
  "Initializes pure state for a bounded OpenRouter + MCP multi-turn tool-call loop."
  ([messages tools] (init-tool-loop messages tools nil))
  ([messages tools opts]
   {:messages (if (sequential? messages) (vec messages) [{:role "user" :content (str (or messages ""))}])
    :tools (vec (or tools []))
    :turn 0
    :max-turns (clamp-max-turns (:max-turns opts))
    :total-tokens 0
    :tool-calls-executed []}))

(defn- parse-args-safe [args-raw]
  (cond
    (map? args-raw) {:args args-raw}
    (or (nil? args-raw) (and (string? args-raw) (str/blank? args-raw))) {:args {}}
    (string? args-raw) (try
                         (let [parsed (decode-json args-raw)]
                           (if (map? parsed)
                             {:args parsed}
                             {:args {} :parse-error "Tool arguments JSON must decode to an object"}))
                         (catch #?(:clj Exception :cljs :default) e
                           {:args {} :parse-error (str "Invalid tool arguments JSON: "
                                                       #?(:clj (.getMessage e) :cljs (.-message e)))}))
    :else {:args {} :parse-error "Unsupported tool arguments type"}))

(defn step-tool-loop
  "Advances the bounded tool loop given an OpenRouter `parsed` response map.
   Returns one of:
   - `{:status :done :response <str> :state <next-state>}`
   - `{:status :call-tools :tool-calls [...] :state <next-state>}`
   - `{:status :error :exhausted? <bool> :reason <str> :state <next-state>}`"
  [state parsed]
  (let [tokens (long (or (:tokens parsed) 0))
        next-state (update state :total-tokens + tokens)
        turn (long (:turn next-state))
        max-turns (long (:max-turns next-state))
        tool-calls (:tool-calls parsed)]
    (cond
      (:error parsed)
      {:status :error
       :exhausted? false
       :reason (str (or (:reason parsed) "OpenRouter request failed"))
       :state next-state}

      (seq tool-calls)
      (if (>= turn max-turns)
        {:status :error
         :exhausted? true
         :reason (str "Exceeded max tool-call turns (" max-turns ")")
         :state next-state}
        (let [fc-items (mapv (fn [tc]
                               {:type "function_call"
                                :call_id (:call-id tc)
                                :name (:name tc)
                                :arguments (or (:arguments tc) "{}")})
                             tool-calls)
              normalized-calls (mapv (fn [tc]
                                       (let [{:keys [args parse-error]} (parse-args-safe (:arguments tc))]
                                         (cond-> {:call-id (:call-id tc)
                                                  :name (:name tc)
                                                  :arguments (or (:arguments tc) "{}")
                                                  :args args}
                                           parse-error (assoc :parse-error parse-error))))
                                     tool-calls)]
          {:status :call-tools
           :tool-calls normalized-calls
           :state (update next-state :messages into fc-items)}))

      :else
      {:status :done
       :response (str (or (:response parsed) ""))
       :state next-state})))

(defn append-tool-outputs
  "Appends executed tool results to loop `:messages`, increments `:turn`, and records audit entries."
  [state call-outputs]
  (let [output-items (mapv #(openrouter/format-tool-call-output (:call-id %) (:output %))
                           call-outputs)
        audit-entries (mapv #(select-keys % [:call-id :name :args :output :error])
                            call-outputs)]
    (-> state
        (update :messages into output-items)
        (update :tool-calls-executed into audit-entries)
        (update :turn inc))))
