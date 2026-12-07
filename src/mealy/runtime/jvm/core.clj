(ns mealy.runtime.jvm.core
  "The JVM runtime entry point for Mealy cells. Adapts the pure Sans-IO core to core.async channels
  and wires it to the JVM EventStore and EventBus."
  (:require [cheshire.core :as json]
            [clojure.core.async :as async :refer [go-loop <! >!]]
            [hato.client :as hc]
            [mealy.action.core :as action]
            [mealy.cell.boot :as boot]
            [mealy.cell.core :as cell]
            [mealy.cell.reducer :as reducer]
            [mealy.intelligence.adapters.openrouter :as openrouter]
            [mealy.intelligence.llm :as llm]
            [mealy.runtime.jvm.ipc :as ipc]
            [mealy.runtime.jvm.process :as process]
            [mealy.runtime.jvm.store :as store]
            [mealy.runtime.protocols :as p]))

(defmulti persist-event?
  "Determines whether an event should be persisted to the event log.
  Ephemeral events like `:tick` provide no historical value and are bypassed
  to prevent log bloat, as their impact (time progression) is captured in periodic state snapshots."
  first)

(defmethod persist-event? :default
  [_]
  true)

(defmethod persist-event? :tick
  [_]
  false)

(defmethod persist-event? :heartbeat
  [_]
  false)

(defn- json-content-type?
  "Returns true if the response headers indicate a JSON content type."
  [headers]
  (when-let [ct (or (get headers "content-type")
                    (get headers "Content-Type"))]
    (re-find #"application/json" ct)))

(defn- maybe-parse-json-body
  "If the response has a JSON content-type header, parse the body string
   into an EDN map using Cheshire. Otherwise return the body as-is."
  [resp]
  (let [headers (:headers resp)
        body (:body resp)]
    (if (and (string? body) (json-content-type? headers))
      (try
        (json/parse-string body true)
        (catch Exception _ body))
      body)))

(defn- exception->failure-map
  "Extracts a pure failure descriptor map from an async HTTP exception."
  [ex]
  (let [cause (if (instance? java.util.concurrent.CompletionException ex)
                (.getCause ex)
                ex)
        timed-out? (or (instance? java.util.concurrent.TimeoutException cause)
                       (instance? java.net.SocketTimeoutException cause)
                       (instance? java.net.http.HttpTimeoutException cause))]
    (if (instance? clojure.lang.ExceptionInfo cause)
      (let [resp (ex-data cause)
            body (maybe-parse-json-body resp)]
        {:error true
         :status (:status resp)
         :headers (:headers resp)
         :body body})
      {:error true
       :reason (or (.getMessage cause)
                   (when timed-out? "HTTP request timed out"))
       :timed-out? timed-out?})))

(defn sanitize-timeout-ms
  "Coerces `timeout-ms` to a positive finite long millisecond duration, or falls back to `default-ms`."
  ([timeout-ms]
   (sanitize-timeout-ms timeout-ms openrouter/default-timeout-ms))
  ([timeout-ms default-ms]
   (if (and (number? timeout-ms)
            (Double/isFinite (double timeout-ms))
            (pos? timeout-ms))
     (long timeout-ms)
     (long default-ms))))

(defn execute-http-async
  "Executes an HTTP request asynchronously via `hato.client/request` with hard `.orTimeout` enforcement
   (defaulting to `openrouter/default-timeout-ms`, 30000 ms, when `:timeout` is missing/invalid)
   and bounded `core.async` exponential-backoff retries when `:retry-policy` is supplied.
   Non-2xx responses fail closed (`{:ok? false :failure {:error true :status ...}}`) whenever
   `:retry-policy` is set or `:throw-exceptions? false` is passed.
   Returns a `CompletableFuture` resolving to `{:ok? true :status ... :headers ... :body ...}`
   or `{:ok? false :failure <failure-map> :exhausted? <bool>}`."
  [req]
  (let [result-fut (java.util.concurrent.CompletableFuture.)
        retry-policy (:retry-policy req)
        clean-req (dissoc req :retry-policy)
        timeout-ms (sanitize-timeout-ms (:timeout clean-req) openrouter/default-timeout-ms)
        req-with-defaults (merge {:connection-timeout openrouter/default-timeout-ms}
                                 clean-req
                                 {:timeout timeout-ms
                                  :async? true})]
    (letfn [(fail! [failure-map exhausted?]
              (.complete result-fut {:ok? false
                                     :failure failure-map
                                     :exhausted? (boolean exhausted?)}))
            (handle-failure! [attempt failure-map]
              (if retry-policy
                (let [plan (openrouter/plan-retry retry-policy attempt failure-map)]
                  (if (:retry? plan)
                    (async/go
                      (<! (async/timeout (:delay-ms plan)))
                      (dispatch-attempt! (:next-attempt plan)))
                    (fail! failure-map (:exhausted? plan))))
                (fail! failure-map false)))
            (dispatch-attempt! [attempt]
              (-> (.orTimeout (hc/request req-with-defaults)
                              timeout-ms
                              java.util.concurrent.TimeUnit/MILLISECONDS)
                  (.thenAccept
                   (reify java.util.function.Consumer
                     (accept [_ resp]
                       (let [status (:status resp)
                             body (maybe-parse-json-body resp)
                             envelope {:status status
                                       :headers (:headers resp)
                                       :body body}]
                         (if (or (and retry-policy
                                      (or (< status 200)
                                          (>= status 300)
                                          (openrouter/retryable-failure? envelope)))
                                 (and (false? (:throw-exceptions? clean-req))
                                      (or (< status 200) (>= status 300))))
                           (handle-failure! attempt (assoc envelope :error true))
                           (.complete result-fut {:ok? true
                                                  :status status
                                                  :headers (:headers resp)
                                                  :body body}))))))
                  (.exceptionally
                   (reify java.util.function.Function
                     (apply [_ ex]
                       (handle-failure! attempt (exception->failure-map ex))
                       nil)))))]
      (dispatch-attempt! 0))
    result-fut))

(.addMethod action/execute :http-request
            (with-meta
              (fn [{:keys [req callback-event]} env]
                (let [cell-in-chan (or (:cell-in-chan env) (:in-chan env))]
                  (.thenAccept
                   (execute-http-async req)
                   (reify java.util.function.Consumer
                     (accept [_ res]
                       (if (:ok? res)
                         (async/put! cell-in-chan
                                     [callback-event {:response {:status (:status res)
                                                                 :body (:body res)}}])
                         (let [payload (cond-> (dissoc (:failure res) :headers :timed-out?)
                                         (:exhausted? res) (assoc :exhausted? true))]
                           (async/put! cell-in-chan [callback-event payload]))))))))
              {:doc "HTTP-request: async HTTP call via hato. Params: :req (hato request map with :url, :method, optional :headers, :body, :timeout [default 30000ms], :throw-exceptions?, :retry-policy), :callback-event (keyword — the event type to emit with the response). JSON response bodies are automatically parsed into EDN based on content-type headers. Non-2xx responses fail closed as `{:error true :status ...}` when :retry-policy or `:throw-exceptions? false` is supplied; when :retry-policy is supplied, transient 408/429/5xx/timeout errors retry up to :max-retries (hard-capped) with exponential backoff and emit `:exhausted? true` on exhaustion. Example: {:type :http-request :req {:url \"https://api.example.com/data\" :method :get} :callback-event :api-response}"}))

(.addMethod action/execute :ipc-request
            (with-meta
              (fn [{:keys [req callback-event]} env]
                (let [cell-in-chan (or (:cell-in-chan env) (:in-chan env))
                      socket-path (:socket-path req)
                      payload (:payload req)
                      timeout-ms (or (:timeout-ms req) 120000)]
                  (future
                    (try
                      (let [resp (ipc/send-ipc-request! socket-path payload timeout-ms)]
                        (async/put! cell-in-chan [callback-event {:response {:status 200 :body resp}}]))
                      (catch Exception e
                        (async/put! cell-in-chan [callback-event {:error true :reason (.getMessage e)}]))))))
              {:doc "IPC-request: async Unix-domain-socket call speaking length-prefixed JSON frames (4-byte big-endian length + UTF-8 JSON). Params: :req {:socket-path <string> :payload <map> :timeout-ms <long, optional, default 120000>}, :callback-event (keyword — the event type to emit with the response). The decoded response map is delivered as {:response {:status 200 :body <map>}}; failures as {:error true :reason <string>}. Used by the :hatch intelligence adapter (Hatch daemon inference socket). Example: {:type :ipc-request :req {:socket-path \"/run/hatch/sandbox/space-inference.sock\" :payload {:kind \"complete\" :slug \"mealy\" :prompt \"hi\"}} :callback-event :llm-response}"}))

(.addMethod action/execute :agy-turn
            (with-meta
              (fn [{:keys [req callback-event]} env]
                (let [cell-in-chan (or (:cell-in-chan env) (:in-chan env))]
                  (future
                    (try
                      (let [resp (process/send-agy-turn! req)]
                        (async/put! cell-in-chan [callback-event {:response {:status 200 :body resp}}]))
                      (catch Exception e
                        (async/put! cell-in-chan [callback-event {:error true :reason (.getMessage e)}]))))))
              {:doc "Agy-turn: async turn over a long-lived headless `agy --input-format stream-json --output-format stream-json` process. Params: :req {:model <string> :working-dir <string> :frame <map> :timeout-ms <long, optional, default 120000> :stream-log-path <string, optional>}, :callback-event (keyword). Preserves conversation state across turns per [working-dir model] session. Example: {:type :agy-turn :req {:model \"gemini-3.8-flash-low\" :working-dir \".\" :frame {\"event\" \"user\" \"message\" {\"content\" \"hi\"}}} :callback-event :llm-response}"}))

(.addMethod action/execute :bus-publish
            (with-meta
              (fn [{:keys [topic event]} {:keys [event-bus]}]
                (when event-bus
                  (p/publish event-bus topic event)))
              {:doc "Bus-publish: publishes an event to a topic on the EventBus for inter-cell communication. Params: :topic (keyword — target cell/circle id), :event (map with :type and payload). Example: {:type :bus-publish :topic :parent-circle :event {:type :consent-request :from :child-1 :policy \"Be concise\"}}"}))

;; ---------------------------------------------------------------------------
;; Subscription (Source) action handlers — IO boundary concerns
;; ---------------------------------------------------------------------------

(defonce ^:private subscription-registry (atom {}))

(.addMethod action/execute :start-subscription
            (with-meta
              (fn [{:keys [config]} {:keys [cell-in-chan]}]
                (let [raw-handle ((requiring-resolve 'mealy.subscription.core/start-subscription) config {:cell-in-chan cell-in-chan})
                      handle-id (keyword (gensym "sub-"))]
                  (swap! subscription-registry assoc handle-id raw-handle)
                  (async/put! cell-in-chan [:observation {:type :subscription-started :config config :handle handle-id}])))
              {:doc "Start-subscription: registers a new IO source that feeds events into the cell. Params: :config (map with :type and source-specific keys). Example: {:type :start-subscription :config {:type :tick :interval-ms 5000}}"}))

(.addMethod action/execute :stop-subscription
            (with-meta
              (fn [{:keys [config handle]} {:keys [cell-in-chan]}]
                (if-let [raw-handle (get @subscription-registry handle)]
                  (do
                    ((requiring-resolve 'mealy.subscription.core/stop-subscription) config raw-handle)
                    (swap! subscription-registry dissoc handle)
                    (async/put! cell-in-chan [:observation {:type :subscription-stopped :config config :handle handle}]))
                  (async/put! cell-in-chan [:observation {:type :subscription-stop-failed
                                                          :handle handle
                                                          :reason "Handle not found in registry (may have been lost on restart)"}])))
              {:doc "Stop-subscription: stops a running IO source. Params: :config (original config map), :handle (keyword returned by :start-subscription via :subscription-started observation). Example: {:type :stop-subscription :config {:type :tick :interval-ms 5000} :handle :sub-123}"}))

;; ---------------------------------------------------------------------------
;; :spawn-cell — LLM-driven mitosis
;; ---------------------------------------------------------------------------

(.addMethod action/execute :spawn-cell
            (with-meta
              (fn [{:keys [child-aim partition-keys bootstrap-mode]} {:keys [cell-in-chan]}]
                (let [mode (or bootstrap-mode :fresh)]
                  (async/put! cell-in-chan
                              [:observation {:type :spawn-request
                                             :child-aim child-aim
                                             :partition-keys (set (or partition-keys []))
                                             :bootstrap-mode mode}])))
              {:doc "Spawn-cell: requests cell mitosis to create a specialized child. Params: :child-aim (string), :partition-keys (optional set of memory keys to transfer), :bootstrap-mode (:fresh for canonical bootstrap or :inherit for parent's handlers). Example: {:type :spawn-cell :child-aim \"Monitor RSS feeds\" :partition-keys #{:feeds} :bootstrap-mode :fresh}"}))

(defn- start-worker-pool
  "Starts a generic worker pool to drain `out-chan` and execute actions via `mealy.action.core/execute`."
  [out-chan opts]
  (let [num-workers (:workers opts 4)
        env (assoc opts :out-chan out-chan)]
    (dotimes [_ num-workers]
      (go-loop []
        (when-let [cmd (<! out-chan)]
          (try
            (action/execute cmd env)
            (catch Exception e
              (println "Worker execution failed:" (.getMessage e))))
          (recur))))))

(defn start-node
  "Starts the JVM runtime node for a cell.
  Spawns a go-loop that consumes events from `in-chan`, processes them
  through the pure `reducer/handle-event`, persists them via `event-store`,
  and routes resulting commands to `out-chan` or `app-out-chan`.
  Registers the node on the `event-bus`.
  Returns a map containing the running channels and loop."
  ([event-store event-bus id initial-state in-chan out-chan]
   (start-node event-store event-bus id initial-state in-chan out-chan {}))
  ([event-store event-bus id initial-state in-chan out-chan opts]
   (let [snapshot-interval (:snapshot-interval opts)
         app-out-chan (:app-out-chan opts (async/chan 100))
         ;; Pass the cell's SCI context and the event-bus into the worker env
         cell-sci-ctx (:sci-ctx initial-state)
         opts-with-extras (assoc opts
                                 :app-out-chan app-out-chan
                                 :cell-sci-ctx cell-sci-ctx
                                 :event-bus event-bus)
         recovered-state (store/restore-cell event-store id initial-state)]

     ;; Boot the Cell's SCI context: register bootstrap namespaces + eval bootstrap.clj
     (boot/boot-cell! (:sci-ctx recovered-state))

     (p/register event-bus id)
     (start-worker-pool out-chan opts-with-extras)

     (let [node-loop (go-loop [state recovered-state
                               event-count (count (p/get event-store id))]
                       (if-let [event (<! in-chan)]
                         (let [_ (when (persist-event? event)
                                   (<! (async/thread (p/put event-store id event))))
                               ;; Centralized LLM error interception: if this event is an
                               ;; HTTP error response for a routed LLM request, intercept
                               ;; before the handler, set backoff on the failed provider,
                               ;; and reroute to the next-best provider.
                               {:keys [state actions]}
                               (let [[event-type event-data] event
                                     routing-ctx (get-in state [:memory :llm-routing-context])
                                     is-llm-error? (and (map? event-data)
                                                        (:error event-data)
                                                        routing-ctx
                                                        (= event-type (:callback-event routing-ctx)))]
                                 (if is-llm-error?
                                   (let [;; Set backoff on the failed provider
                                         err-map (get-in event-data [:body :error])
                                         raw-msg (when (map? err-map) (get-in err-map [:metadata :raw]))
                                         nested-msg (when (map? err-map) (:message err-map))
                                         error-msg (or (when (and (= "Provider returned error" nested-msg)
                                                                  (string? raw-msg))
                                                         raw-msg)
                                                       nested-msg
                                                       (:reason event-data)
                                                       "HTTP error")
                                         status (or (:status event-data) 500)
                                         rate-limited? (or (= status 429)
                                                           (and (map? err-map) (= 429 (:code err-map))))
                                         backoff-ms (if rate-limited? 60000 1000)
                                         state-with-backoff (llm/update-provider-state
                                                             state
                                                             {:error true :reason error-msg :backoff-ms backoff-ms})]
                                     ;; Try reroute to next-best provider
                                     (or (llm/reroute-on-failure state-with-backoff)
                                         ;; No fallback available — dispatch to handler normally
                                         (reducer/handle-event state-with-backoff event)))
                                   ;; Not an LLM error — normal dispatch
                                   (reducer/handle-event state event)))
                               new-count (inc event-count)]

                           (when-let [sa (:state-atom opts)]
                             (reset! sa state))

                           (when (and snapshot-interval
                                      (zero? (mod new-count snapshot-interval)))
                             (<! (async/thread
                                   (p/snapshot event-store id
                                               {:state (cell/sanitize-for-snapshot state)
                                                :event-count new-count}))))

                           (doseq [cmd actions]
                             (if (= (:type cmd) :app-event)
                               (>! app-out-chan cmd)
                               (when cmd (>! out-chan (assoc cmd :cell-state state)))))
                           (recur state new-count))
                         (do
                           (async/close! out-chan)
                           (async/close! app-out-chan))))]
       {:in-chan in-chan
        :out-chan out-chan
        :app-out-chan app-out-chan
        :node-loop node-loop}))))
