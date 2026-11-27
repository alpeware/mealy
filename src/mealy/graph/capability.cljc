#?(:clj (ns mealy.graph.capability
          "Extensible Capability Service Provider Interface (SPI) and built-in capabilities:
           :eval/sci, :storage/cas, :io/terminal, :compute/einsum, :compute/agy, :compute/state-tracker, and :net/bitecho.
           100% cross-platform .cljc (JVM, Node.js, Browser)."
          {:clj-kondo/config '{:linters {:missing-docstring {:level :off}}}}
          (:require [clojure.java.io :as io]
                    [clojure.set :as set]
                    [clojure.string :as str]
                    [mealy.agent.core :as agent-core]
                    [mealy.capability.bitecho :as bitecho-cap]
                    [mealy.graph.cas :as cas]
                    [mealy.intelligence.adapters.agy :as agy]
                    [mealy.intelligence.port :as intel-port]
                    [mealy.runtime.jvm.process :as agy-proc]))
   :cljs (ns mealy.graph.capability
           "Extensible Capability Service Provider Interface (SPI) and built-in capabilities:
            :eval/sci, :storage/cas, :io/terminal, :intelligence/port, :compute/einsum, :compute/agy, :compute/state-tracker, and :net/bitecho.
            100% cross-platform .cljc (JVM, Node.js, Browser)."
           {:clj-kondo/config '{:linters {:missing-docstring {:level :off}}}}
           (:require [clojure.set :as set]
                     [clojure.string :as str]
                     [mealy.agent.core :as agent-core]
                     [mealy.capability.bitecho :as bitecho-cap]
                     [mealy.graph.cas :as cas]
                     [mealy.intelligence.adapters.agy :as agy]
                     [mealy.intelligence.port :as intel-port])))

(defn- nano-time []
  #?(:clj (System/nanoTime)
     :cljs (* 1e6 (if (and (exists? js/performance) (.-now js/performance))
                    (.now js/performance)
                    (.now js/Date)))))

;; =============================================================================
;; 1. Capability Protocol & Reusable Instance Wrapper
;; =============================================================================

(defprotocol ICapability
  "Extensible Capability Service Provider Interface (SPI) for single-device and distributed nodes."
  (start-cap! [this] "Initializes resources (e.g. SCI sandbox, VRAM session, thread pool) and returns started instance.")
  (invoke-cap! [this in-port payload cas-store] "Executes capability on incoming port and payload with CAS store access, returning an output map.")
  (stop-cap! [this] "Tears down resources and returns nil."))

(defrecord CapabilityInstance [id type attrs state printed start-fn invoke-fn stop-fn]
  ICapability
  (start-cap! [this]
    (if start-fn
      (or (start-fn this) this)
      this))
  (invoke-cap! [this in-port payload cas-store]
    (invoke-fn this in-port payload cas-store))
  (stop-cap! [this]
    (when stop-fn
      (stop-fn this))
    nil)

  #?@(:clj
      [clojure.lang.IFn
       (invoke [this in-port payload]
               (invoke-cap! this in-port payload nil))
       (invoke [this in-port payload cas-store]
               (invoke-cap! this in-port payload cas-store))
       (applyTo [this args]
                (clojure.lang.AFn/applyToHelper this args))]
      :cljs
      [IFn
       (-invoke [this in-port payload]
                (invoke-cap! this in-port payload nil))
       (-invoke [this in-port payload cas-store]
                (invoke-cap! this in-port payload cas-store))]))

(defn make-capability-instance
  "Constructs a standard CapabilityInstance with default state and printed atoms."
  [{:keys [id type attrs state printed start-fn invoke-fn stop-fn]}]
  (map->CapabilityInstance
   {:id id
    :type type
    :attrs (or attrs {})
    :state (or state (atom {}))
    :printed (or printed (atom []))
    :start-fn start-fn
    :invoke-fn invoke-fn
    :stop-fn stop-fn}))

;; =============================================================================
;; 2. Extensible Capability Builder Multi-Method
;; =============================================================================

(defmulti build-capability
  "Builds an unstarted capability instance from its Hiccup attributes map and device context.
   Extensible via standard `defmethod build-capability <type> [cap-attrs device-ctx]`."
  (fn [cap-attrs _device-ctx] (:type cap-attrs)))

;; -----------------------------------------------------------------------------
;; 2.1 :eval/sci (SCI Clojure Sandbox Execution)
;; -----------------------------------------------------------------------------

(defmethod build-capability :eval/sci
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        state (atom {:device-ctx device-ctx})
        eval-fn (or (:eval-fn cap-attrs) agent-core/eval-tool-code)
        timeout-ms (:timeout-ms cap-attrs 5000)
        start-fn (fn [this]
                   (let [ctx (or (:sci-ctx cap-attrs)
                                 (case (:sandbox cap-attrs :agent)
                                   :benchmark (agent-core/create-benchmark-sci-ctx)
                                   :agent (agent-core/create-agent-sci-ctx)
                                   (agent-core/create-agent-sci-ctx)))]
                     (swap! (:state this) assoc :sci-ctx ctx)
                     this))
        invoke-fn (fn [this _in-port payload cas-store]
                    (let [sci-ctx (or (get @(:state this) :sci-ctx)
                                      (:sci-ctx cap-attrs)
                                      (agent-core/create-agent-sci-ctx))
                          effective-store (or cas-store (get @(:state this) :cas-store) (:cas-store device-ctx))
                          resolved-payload (if (and effective-store (cas/cas-ptr? payload))
                                             (cas/resolve-ptr effective-store payload)
                                             payload)
                          [code-str turn] (cond
                                            (string? resolved-payload)
                                            [resolved-payload nil]

                                            (map? resolved-payload)
                                            (let [code (:code resolved-payload)
                                                  code-resolved (if (and effective-store (cas/cas-ptr? code))
                                                                  (cas/resolve-ptr effective-store code)
                                                                  code)]
                                              [(str (or code-resolved "")) (:turn resolved-payload)])

                                            :else
                                            [(str (or resolved-payload "")) nil])
                          t0 (nano-time)
                          res (if (and (= eval-fn agent-core/eval-tool-code) (some? turn))
                                (eval-fn sci-ctx code-str timeout-ms)
                                (try
                                  (eval-fn sci-ctx code-str (or turn timeout-ms))
                                  (catch #?(:clj clojure.lang.ArityException :cljs :default) _
                                    (try
                                      (eval-fn code-str (or turn timeout-ms))
                                      (catch #?(:clj clojure.lang.ArityException :cljs :default) _
                                        (eval-fn code-str))))))
                          tool-ms (double (or (:tool-ms res) (/ (- (nano-time) t0) 1e6)))
                          ret (assoc res :tool-ms tool-ms :code code-str :turn turn)]
                      {:result [ret]}))
        stop-fn (fn [this]
                  (swap! (:state this) dissoc :sci-ctx)
                  nil)]
    (make-capability-instance
     {:id id
      :type :eval/sci
      :attrs cap-attrs
      :state state
      :start-fn start-fn
      :invoke-fn invoke-fn
      :stop-fn stop-fn})))

;; -----------------------------------------------------------------------------
;; 2.2 :storage/cas (Content-Addressed Storage)
;; -----------------------------------------------------------------------------

(defmethod build-capability :storage/cas
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        state (atom {:device-ctx device-ctx})
        invoke-fn (fn [this in-port payload cas-store]
                    (let [effective-store (or cas-store
                                              (get @(:state this) :cas-store)
                                              (:cas-store device-ctx)
                                              (:cas-store cap-attrs))]
                      (when-not effective-store
                        (throw (ex-info "No CAS store available for :storage/cas capability"
                                        {:id id :attrs cap-attrs})))
                      (case in-port
                        :put
                        (let [ptr (cas/put! effective-store payload)]
                          {:ptr [ptr]})

                        :get
                        (let [val (cas/resolve-ptr effective-store payload)]
                          {:value [val]})

                        :write-edn
                        (let [[path data] (cond
                                            (and (map? payload) (or (contains? payload :path) (contains? payload :data)))
                                            [(:path payload) (:data payload)]

                                            (string? (:out cap-attrs))
                                            [(:out cap-attrs) payload]

                                            :else
                                            [nil payload])
                              has-path? (and path (not (str/blank? (str path))))
                              _ (when has-path?
                                  #?(:clj
                                     (do
                                       (when-let [p (io/file (str path))]
                                         (when-let [parent (.getParentFile p)]
                                           (.mkdirs parent)))
                                       (spit (str path) (pr-str data)))
                                     :cljs nil))
                              ptr (cas/put! effective-store data)]
                          {:stored [ptr]})

                        ;; Default fallback
                        (if (cas/cas-ptr? payload)
                          {:value [(cas/resolve-ptr effective-store payload)]}
                          {:ptr [(cas/put! effective-store payload)]}))))]
    (make-capability-instance
     {:id id
      :type :storage/cas
      :attrs cap-attrs
      :state state
      :invoke-fn invoke-fn})))

;; -----------------------------------------------------------------------------
;; 2.3 :io/terminal (Terminal / Stdout Output)
;; -----------------------------------------------------------------------------

(defmethod build-capability :io/terminal
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        printed (or (:printed cap-attrs) (atom []))
        state (atom {:device-ctx device-ctx})
        invoke-fn (fn [this _in-port payload _cas-store]
                    (let [quiet? (or (:quiet? cap-attrs) (:quiet cap-attrs))]
                      (when-not quiet?
                        (println payload))
                      (swap! (:printed this) conj payload)
                      {:ack [payload]}))]
    (make-capability-instance
     {:id id
      :type :io/terminal
      :attrs cap-attrs
      :state state
      :printed printed
      :invoke-fn invoke-fn})))

;; -----------------------------------------------------------------------------
;; 2.3b :intelligence/port (MEALY-BIP-001 M2 Canonical Intelligence Port)
;; -----------------------------------------------------------------------------

(defmethod build-capability :intelligence/port
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        state (atom {:device-ctx device-ctx
                     :stopped? false
                     :port (or (:port cap-attrs) (:generate-fn cap-attrs))})
        start-fn (fn [this]
                   (when-let [p (or (:port @(:state this)) (:port cap-attrs) (:generate-fn cap-attrs))]
                     (let [started (intel-port/start-port! p cap-attrs)]
                       (swap! (:state this) assoc :port started :stopped? false)))
                   this)
        invoke-fn (fn [this _in-port payload _cas-store]
                    (when (:stopped? @(:state this))
                      (throw (ex-info "Intelligence port has been stopped and cannot be invoked"
                                      {:error :intelligence-port-stopped
                                       :id id})))
                    (let [p (or (when (map? payload) (:port payload))
                                (:port @(:state this))
                                (:port cap-attrs)
                                (:generate-fn cap-attrs))
                          defaults (select-keys cap-attrs [:model :session :opts])
                          t0 (nano-time)
                          resp (intel-port/invoke-port! p payload defaults)
                          model-ms (/ (- (nano-time) t0) 1e6)
                          reply-val (assoc resp :model-ms (double (or (:model-ms resp) (:total-ms resp) model-ms)))]
                      {:reply [reply-val]}))
        stop-fn (fn [this]
                  (when-let [p (:port @(:state this))]
                    (intel-port/stop-port! p))
                  (swap! (:state this) #(-> % (dissoc :port) (assoc :stopped? true)))
                  nil)]
    (make-capability-instance
     {:id id
      :type :intelligence/port
      :attrs cap-attrs
      :state state
      :start-fn start-fn
      :invoke-fn invoke-fn
      :stop-fn stop-fn})))

;; -----------------------------------------------------------------------------
;; 2.4 :compute/einsum (Declarative Tensor Logic & Model Execution)
;; -----------------------------------------------------------------------------

(defn- invoke-canonical-generate
  "Invokes a canonical 1-arity intelligence port or `(fn [req] ...)` directly
   without 3->2->1 ArityException probing (MEALY-BIP-001 M2)."
  [gen-fn session prompt opts]
  (let [req (intel-port/normalize-request prompt (cond-> {:opts (or opts {})}
                                                   (some? session) (assoc :session session)))]
    (if (satisfies? intel-port/IIntelligencePort gen-fn)
      (intel-port/generate! gen-fn req)
      (gen-fn req))))

(defmethod build-capability :compute/einsum
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        backend (or (:backend cap-attrs) :uop-cpu)
        state (atom {:device-ctx device-ctx
                     :backend backend
                     :kernel-cache (atom {})})
        start-fn (fn [this]
                   (let [b (or (:backend (:attrs this)) :uop-cpu)]
                     (swap! (:state this) assoc :backend b :kernel-cache (atom {}))
                     this))
        invoke-fn (fn [this in-port payload cas-store]
                    (let [effective-store (or cas-store (get @(:state this) :cas-store) (:cas-store device-ctx))]
                      (case in-port
                        :generate
                        (let [prompt (if (map? payload) (:prompt payload) payload)
                              session (or (when (map? payload) (:session payload))
                                          (:session cap-attrs)
                                          (get @(:state this) :session))
                              opts (when (map? payload) (:opts payload))
                              effective-opts (merge (when session (:opts session))
                                                    (select-keys cap-attrs [:decode :max-new-tokens :temperature :top-k :repetition-penalty])
                                                    (select-keys @(:state this) [:decode :max-new-tokens :temperature :top-k :repetition-penalty])
                                                    opts)
                              gen-fn (or (:generate-fn cap-attrs)
                                         (get @(:state this) :generate-fn)
                                         (:generate-fn session))
                              t0 (nano-time)
                              gen-res (if gen-fn
                                        (invoke-canonical-generate gen-fn session prompt effective-opts)
                                        {:text (str prompt)})
                              model-ms (/ (- (nano-time) t0) 1e6)
                              reply-val (if (map? gen-res)
                                          (assoc gen-res :model-ms (double (or (:total-ms gen-res) model-ms)))
                                          {:text gen-res :model-ms model-ms})]
                          {:reply [reply-val]})

                        :forward
                        (let [fwd-fn (or (when (map? payload) (:forward-fn payload))
                                         (:forward-fn cap-attrs)
                                         (get @(:state this) :forward-fn)
                                         (when (map? (:session cap-attrs)) (:forward-fn (:session cap-attrs))))
                              session (or (when (map? payload) (:session payload))
                                          (:session cap-attrs)
                                          (get @(:state this) :session))
                              raw-inputs (cond
                                           (and (map? payload) (contains? payload :inputs)) (:inputs payload)
                                           (and (map? payload) (contains? payload :args)) (:args payload)
                                           (vector? payload) payload
                                           (sequential? payload) (vec payload)
                                           :else [payload])
                              resolved-inputs (mapv (fn [x]
                                                      (if (and effective-store (cas/cas-ptr? x))
                                                        (cas/resolve-ptr effective-store x)
                                                        x))
                                                    raw-inputs)]
                          (if fwd-fn
                            (let [out (try
                                        (fwd-fn session payload)
                                        (catch #?(:clj clojure.lang.ArityException :cljs :default) _
                                          (apply fwd-fn resolved-inputs)))]
                              {:logits [out] :out [out]})
                            {:logits [(first resolved-inputs)] :out [(first resolved-inputs)]}))

                        ;; Default
                        (let [prompt (if (map? payload) (:prompt payload) (str payload))
                              t0 (nano-time)
                              gen-fn (or (:generate-fn cap-attrs) (constantly {:text prompt}))
                              gen-res (try (gen-fn prompt) (catch #?(:clj Exception :cljs :default) _ {:text prompt}))
                              model-ms (/ (- (nano-time) t0) 1e6)]
                          {:reply [(if (map? gen-res) (assoc gen-res :model-ms model-ms) {:text gen-res :model-ms model-ms})]}))))]
    (make-capability-instance
     {:id id
      :type :compute/einsum
      :attrs cap-attrs
      :state state
      :start-fn start-fn
      :invoke-fn invoke-fn})))

;; -----------------------------------------------------------------------------
;; 2.4b :compute/agy (Frontier Headless Agy LLM Capability)
;; -----------------------------------------------------------------------------

(defmethod build-capability :compute/agy
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        model (str (or (:model cap-attrs) agy/default-model))
        mode (or (:mode cap-attrs) :seeded-mock)
        state (atom {:device-ctx device-ctx
                     :model model
                     :mode mode})
        invoke-fn (fn [this _in-port payload _cas-store]
                    (let [prompt (if (map? payload) (:prompt payload) (str (or payload "")))
                          eff-model (str (or (when (map? payload) (:model payload))
                                             (:model (:attrs this))
                                             model))
                          eff-mode (or (when (map? payload) (:mode payload))
                                       (:mode (:attrs this))
                                       mode)
                          gen-fn (or (when (map? payload) (:generate-fn payload))
                                     (:generate-fn (:attrs this))
                                     (get @(:state this) :generate-fn))
                          t0 (nano-time)
                          gen-res (cond
                                    (and (not= eff-mode :live-hybrid) (ifn? gen-fn))
                                    (invoke-canonical-generate gen-fn nil prompt (if (map? payload) payload {}))

                                    (= eff-mode :live-hybrid)
                                    (if (ifn? (:live-fn (:attrs this)))
                                      ((:live-fn (:attrs this)) prompt {:model eff-model})
                                      #?(:clj
                                         (let [req (agy/build-request prompt {:model eff-model
                                                                              :working-dir (or (:working-dir (:attrs this)) ".")
                                                                              :timeout-ms (or (:timeout-ms (:attrs this)) agy/default-timeout-ms)})
                                               raw-turn (agy-proc/send-agy-turn! req)
                                               parsed (agy/parse-response {:status 200 :body raw-turn})
                                               out-text (str (or (:response parsed) ""))
                                               in-toks (:input-tokens parsed)
                                               out-toks (:output-tokens parsed)
                                               real-split? (and (number? in-toks) (number? out-toks))]
                                           (cond-> {:text out-text
                                                    :model eff-model
                                                    :prompt-tokens (when real-split? (long in-toks))
                                                    :new-tokens (when real-split? (long out-toks))
                                                    :token-accounting (if real-split? :real :unavailable)
                                                    :tool-calls (long (or (:tool-calls parsed) 0))}
                                             (number? (:tokens parsed))
                                             (assoc :cumulative-tokens (long (:tokens parsed)))))
                                         :cljs
                                         {:text prompt
                                          :model eff-model
                                          :prompt-tokens 1
                                          :new-tokens 1
                                          :tool-calls 0}))

                                    (ifn? gen-fn)
                                    (invoke-canonical-generate gen-fn nil prompt (if (map? payload) payload {}))

                                    :else
                                    {:text (str prompt)
                                     :model eff-model
                                     :prompt-tokens (max 1 (quot (count prompt) 4))
                                     :new-tokens 8
                                     :tool-calls 0})
                          model-ms (/ (- (nano-time) t0) 1e6)
                          reply-val (if (map? gen-res)
                                      (assoc gen-res
                                             :model (or (:model gen-res) eff-model)
                                             :tool-calls (long (or (:tool-calls gen-res) 0))
                                             :model-ms (double (or (:total-ms gen-res) model-ms)))
                                      {:text (str gen-res)
                                       :model eff-model
                                       :tool-calls 0
                                       :model-ms model-ms})]
                      {:reply [reply-val]}))]
    (make-capability-instance
     {:id id
      :type :compute/agy
      :attrs cap-attrs
      :state state
      :invoke-fn invoke-fn})))

;; -----------------------------------------------------------------------------
;; 2.5 :compute/state-tracker (Datalog Fixpoint State Tracker)
;; -----------------------------------------------------------------------------

(defn compute-affected-entities-host
  "Pure Datalog transitive closure over dependency edges `deps` ([dependent dependency])
   starting from `modified-set`."
  [deps modified-set n]
  (let [rev-adj (reduce (fn [acc [u v]]
                          (update acc v (fnil conj #{}) u))
                        {}
                        deps)]
    (loop [frontier (set (filter #(and (integer? %) (<= 0 %) (< % n)) modified-set))
           visited frontier]
      (if (empty? frontier)
        visited
        (let [next-nodes (into #{}
                               (comp (mapcat #(get rev-adj % #{}))
                                     (remove visited))
                               frontier)]
          (recur next-nodes (into visited next-nodes)))))))

(defmethod build-capability :compute/state-tracker
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        state (atom {:device-ctx device-ctx})
        invoke-fn (fn [this _in-port payload cas-store]
                    (let [effective-store (or cas-store (get @(:state this) :cas-store) (:cas-store device-ctx))
                          resolved-payload (if (and effective-store (cas/cas-ptr? payload))
                                             (cas/resolve-ptr effective-store payload)
                                             payload)
                          n (long (or (:n cap-attrs) 16))
                          deps (set (or (:deps cap-attrs) #{}))
                          tests (set (or (:tests cap-attrs) #{}))
                          modified-set (cond
                                         (and (map? resolved-payload) (contains? resolved-payload :modified))
                                         (set (:modified resolved-payload))

                                         (set? resolved-payload)
                                         resolved-payload

                                         (coll? resolved-payload)
                                         (set resolved-payload)

                                         (number? resolved-payload)
                                         #{(long resolved-payload)}

                                         :else
                                         #{})
                          affected-files (compute-affected-entities-host deps modified-set n)
                          affected-tests (into #{}
                                               (keep (fn [[t target]]
                                                       (when (contains? affected-files target)
                                                         t)))
                                               tests)
                          res {:modified modified-set
                               :affected-files affected-files
                               :affected-tests (set/union affected-tests (set/intersection affected-files (set (map first tests))))}]
                      {:invalidated [res] :out [res]}))]
    (make-capability-instance
     {:id id
      :type :compute/state-tracker
      :attrs cap-attrs
      :state state
      :invoke-fn invoke-fn})))

;; -----------------------------------------------------------------------------
;; 2.6 :net/bitecho (Bitecho Light-Node JSONL Daemon Bridge)
;; -----------------------------------------------------------------------------

(defmethod build-capability :net/bitecho
  [cap-attrs device-ctx]
  (let [id (:id cap-attrs)
        state (atom {:device-ctx device-ctx
                     :cas-store (:cas-store device-ctx)
                     :balance (:balance cap-attrs)
                     :sent-jsonl []
                     :rejected-commands []})]
    (make-capability-instance
     {:id id
      :type :net/bitecho
      :attrs cap-attrs
      :state state
      :invoke-fn bitecho-cap/invoke-bitecho-bridge!})))

(defmethod build-capability :default
  [cap-attrs device-ctx]
  (throw (ex-info (str "Unknown capability type: " (pr-str (:type cap-attrs)))
                  {:cap-attrs cap-attrs :device-ctx device-ctx})))
