(ns mealy.meta.harness
  "Pure Sans-IO Mealy Meta-Harness & Consent-as-Capability Trace Collector (Rules 2, 4, 5).
   - Consent = capability (`:capability/traces`): no consent => zero trace collection,
     with every denied write counted in `:dropped-no-consent` and `:diagnostics`.
   - Pluggable harness specs for interchangeable agents (`:agy`, `:fx`, `:omp`, `:amp`,
     `:pi`, `:opencode`, `:openclaw`, `:hermes-agent`, `:mock`) so identical scenario
     configs run against in-memory simulated fabrics OR live devnet with zero code changes.
   - Hash-chained (`cas/sha256-str`) structured trace events (`:input`, `:thinking`,
     `:tool-call`, `:tool-result`, `:output`) with deterministic verification."
  (:require [clojure.string :as str]
            [mealy.graph.cas :as cas]))

(def ^:const trace-schema-version
  "Canonical schema identifier for finalized Mealy meta-harness traces."
  "mealy.meta-trace/v1")

(def ^:const trace-consent-capability
  "Canonical capability keyword granting opt-in trace collection and publication."
  :capability/traces)

(def supported-harnesses
  "Set of interchangeable harness identifiers supported by the Mealy meta-harness."
  #{:agy :fx :omp :amp :pi :opencode :openclaw :hermes-agent :mock})

(def valid-trace-kinds
  "Canonical trace event kinds."
  #{:input :thinking :tool-call :tool-result :output})

;; =============================================================================
;; 1. Consent-as-Capability (`:capability/traces`)
;; =============================================================================

(defn- find-trace-capability
  "Finds the `:capability/traces` entry in `(:capabilities agent-profile)`, accepting
   either bare keywords (`:capability/traces`) or descriptor maps (`{:id :capability/traces ...}`)."
  [agent-profile]
  (let [caps (:capabilities agent-profile)]
    (when (coll? caps)
      (some (fn [c]
              (cond
                (= c trace-consent-capability)
                {:id trace-consent-capability :scope :subnet}

                (and (map? c) (= trace-consent-capability (:id c)))
                c

                :else nil))
            caps))))

(defn has-trace-consent?
  "Returns true ONLY when `agent-profile` explicitly advertises `:capability/traces`.
   Privacy invariant: absence of `:capability/traces` means zero trace collection."
  [agent-profile]
  (boolean (find-trace-capability agent-profile)))

(defn consent-scope
  "Returns the normalized consented publication scope (`:scenario-only`, `:subnet-only`, or `:public`)
   when `:capability/traces` is present (normalizing legacy `:subnet` -> `:subnet-only`), or `nil`
   when not consented."
  [agent-profile]
  (when-let [cap (find-trace-capability agent-profile)]
    (let [raw (:scope cap :subnet-only)
          sc (if (= :subnet raw) :subnet-only raw)]
      (if (contains? #{:scenario-only :subnet-only :public} sc) sc :subnet-only))))

;; =============================================================================
;; 2. Scenario Configuration Validation
;; =============================================================================

(defn validate-scenario-config
  "Validates a meta-harness scenario configuration map.
   Returns `{:ok? true :config normalized}` or `{:ok? false :error kw :diagnose map}`."
  [cfg]
  (let [harness (:harness cfg)
        prompt (:initial-prompt cfg)
        model (:model cfg)
        pred (:fix-point-predicate cfg)
        raw-max (if (contains? cfg :max-steps) (:max-steps cfg) 1)]
    (cond
      (not (map? cfg))
      {:ok? false :error :invalid-scenario-config
       :diagnose {:effect :diagnose :reason :invalid-scenario-config}}

      (not (contains? supported-harnesses harness))
      {:ok? false :error :unsupported-harness
       :diagnose {:effect :diagnose :reason :unsupported-harness :harness harness}}

      (or (not (string? prompt)) (str/blank? prompt))
      {:ok? false :error :missing-initial-prompt
       :diagnose {:effect :diagnose :reason :missing-initial-prompt}}

      (or (not (string? model)) (str/blank? model))
      {:ok? false :error :missing-model
       :diagnose {:effect :diagnose :reason :missing-model}}

      (not (fn? pred))
      {:ok? false :error :missing-fix-point-predicate
       :diagnose {:effect :diagnose :reason :missing-fix-point-predicate}}

      (or (not (integer? raw-max)) (not (pos? (long raw-max))))
      {:ok? false :error :invalid-max-steps
       :diagnose {:effect :diagnose :reason :invalid-max-steps :max-steps raw-max}}

      :else
      {:ok? true
       :config (assoc cfg
                      :max-steps (long raw-max)
                      :workspace-path (or (:workspace-path cfg) "/workspace"))})))

;; =============================================================================
;; 3. Pluggable Harness Command Specs (Interchangeable CLI & In-Memory Mock)
;; =============================================================================

(defn harness-command-spec
  "Pure builder returning the non-interactive invocation spec for `harness-id`.
   Fails closed with counted `:diagnose` for unknown harnesses."
  [harness-id {:keys [prompt model workspace-path]}]
  (let [p (str (or prompt ""))
        m (str (or model "gemini-4-hydrogen"))
        ws (or workspace-path "/workspace")]
    (if-not (contains? supported-harnesses harness-id)
      {:ok? false
       :error :unsupported-harness
       :diagnose {:effect :diagnose :reason :unsupported-harness :harness harness-id}}
      (case harness-id
        :mock
        {:ok? true :harness :mock :mode :in-memory :model m :prompt p :workspace-path ws}

        :agy
        {:ok? true :harness :agy :mode :cli :workspace-path ws
         :argv ["agy" "--output-format" "stream-json" "--model" m (str "-p=" p)] :stdin nil}

        :fx
        {:ok? true :harness :fx :mode :cli :workspace-path ws
         :argv ["fx" "ask" "--full-access" "--provider" "google" "--model" m] :stdin p}

        :omp
        {:ok? true :harness :omp :mode :cli :workspace-path ws
         :argv ["omp" "-p" "--model" m p] :stdin nil}

        :amp
        {:ok? true :harness :amp :mode :cli :workspace-path ws
         :argv ["amp" "--model" m "--dangerously-allow-all" "-x"] :stdin p}

        :pi
        {:ok? true :harness :pi :mode :cli :workspace-path ws
         :argv ["pi" "-p" "--model" m p] :stdin nil}

        :opencode
        {:ok? true :harness :opencode :mode :cli :workspace-path ws
         :argv ["opencode" "run" "--standalone" "--auto" "--model" m p] :stdin nil}

        :openclaw
        {:ok? true :harness :openclaw :mode :cli :workspace-path ws
         :argv ["openclaw" "agent" "--local" "--model" m "--message" p] :stdin nil}

        :hermes-agent
        {:ok? true :harness :hermes-agent :mode :cli :workspace-path ws
         :argv ["hermes" "chat" "--oneshot" "--yolo" "-m" m "-q" p] :stdin nil}))))

;; =============================================================================
;; 4. Pure Consent-Gated Hash-Chained Trace Collector
;; =============================================================================

(def ^:private genesis-prev-hash
  "0000000000000000000000000000000000000000000000000000000000000000")

(defn- compute-event-hash
  [prev-hash seq-num kind ts-ms harness model payload]
  (cas/sha256-str (pr-str {:prev-hash prev-hash
                           :seq seq-num
                           :kind kind
                           :ts-ms ts-ms
                           :harness harness
                           :model model
                           :payload payload})))

(defn init-trace-session
  "Initializes a pure trace session strictly gated by `agent-profile`'s `:capability/traces`."
  [agent-profile scenario-cfg]
  (let [cap (find-trace-capability agent-profile)
        consented? (boolean cap)]
    {:schema trace-schema-version
     :scenario-id (:scenario-id scenario-cfg)
     :agent-id (:agent-id agent-profile)
     :harness (:harness scenario-cfg)
     :model (:model scenario-cfg)
     :consent? consented?
     :scope (when consented? (consent-scope agent-profile))
     :subnet-id (when consented? (:subnet-id cap))
     :prev-hash genesis-prev-hash
     :next-seq 1
     :events []
     :dropped-no-consent 0
     :diagnostics []}))

(defn record-trace-event
  "Appends a normalized hash-chained trace event when `:consent?` is true.
   When `:consent?` is false, drops the event without retaining any payload and
   emits a counted `:diagnose` `:trace-collection-denied-no-consent`."
  [session event]
  (if-not (:consent? session)
    (-> session
        (update :dropped-no-consent (fnil inc 0))
        (update :diagnostics conj {:effect :diagnose
                                   :reason :trace-collection-denied-no-consent
                                   :agent-id (:agent-id session)
                                   :kind (:kind event)}))
    (let [seq-num (long (:next-seq session))
          raw-kind (:kind event)
          kind (if (contains? valid-trace-kinds raw-kind) raw-kind :output)
          ts-ms (long (or (:ts-ms event) 0))
          payload (:payload event)
          prev-hash (:prev-hash session)
          ev-hash (compute-event-hash prev-hash seq-num kind ts-ms
                                      (:harness session) (:model session) payload)
          entry {:seq seq-num
                 :kind kind
                 :ts-ms ts-ms
                 :harness (:harness session)
                 :model (:model session)
                 :payload payload
                 :prev-hash prev-hash
                 :hash ev-hash}]
      (-> session
          (assoc :prev-hash ev-hash
                 :next-seq (inc seq-num))
          (update :events conj entry)))))

(defn verify-trace-chain?
  "Verifies that every event in `events` has contiguous 1-based `:seq` and an unbroken
   SHA-256 `:prev-hash` -> `:hash` chain starting from `genesis-prev-hash`.
   With 2-arity `[events expected-head-hash]`, also verifies the final event's `:hash`
   matches `expected-head-hash` (rejecting truncated prefixes)."
  ([events]
   (verify-trace-chain? events nil))
  ([events expected-head-hash]
   (loop [rem-events (seq events)
          expected-seq 1
          expected-prev genesis-prev-hash]
     (if-not rem-events
       (if expected-head-hash
         (= expected-head-hash expected-prev)
         true)
       (let [ev (first rem-events)
             recomputed (compute-event-hash expected-prev expected-seq
                                            (:kind ev) (:ts-ms ev)
                                            (:harness ev) (:model ev)
                                            (:payload ev))]
         (if (and (= expected-seq (:seq ev))
                  (= expected-prev (:prev-hash ev))
                  (= recomputed (:hash ev)))
           (recur (next rem-events) (inc expected-seq) (:hash ev))
           false))))))

(defn finalize-trace-session
  "Finalizes a trace session with `:outcome` (`:passed` or `:no-fix-point`) and `:deliverable`."
  [session outcome deliverable]
  {:schema (:schema session)
   :scenario-id (:scenario-id session)
   :agent-id (:agent-id session)
   :harness (:harness session)
   :model (:model session)
   :consent? (boolean (:consent? session))
   :scope (:scope session)
   :subnet-id (:subnet-id session)
   :outcome (if (= :passed outcome) :passed :no-fix-point)
   :deliverable deliverable
   :events (if (:consent? session) (:events session) [])
   :head-hash (when (and (:consent? session) (seq (:events session))) (:prev-hash session))
   :dropped-no-consent (long (or (:dropped-no-consent session) 0))
   :diagnostics (vec (:diagnostics session))})

;; =============================================================================
;; 5. Pure Meta-Harness Scenario Runner (In-Memory Fabric or Live Devnet)
;; =============================================================================

(defn run-meta-scenario
  "Executes a scenario configuration against an interchangeable `harness-fn`
   `(fn [{:keys [step prompt model workspace-path state spec]}] -> {:ok? bool :state map :deliverable any :trace-events [...] :error kw})`.
   Evaluates `(:fix-point-predicate cfg)` after each step, returning `{:outcome (:passed | :no-fix-point) :steps-run n :state map :deliverable any :trace map :diagnostics [...]}`."
  [scenario-cfg agent-profile harness-fn]
  (let [v (validate-scenario-config scenario-cfg)]
    (if-not (:ok? v)
      {:outcome :no-fix-point
       :steps-run 0
       :error (:error v)
       :state nil
       :deliverable nil
       :trace (finalize-trace-session (init-trace-session agent-profile scenario-cfg) :no-fix-point nil)
       :diagnostics [(:diagnose v)]}
      (let [cfg (:config v)
            max-steps (:max-steps cfg)
            pred (:fix-point-predicate cfg)
            spec (harness-command-spec (:harness cfg)
                                       {:prompt (:initial-prompt cfg)
                                        :model (:model cfg)
                                        :workspace-path (:workspace-path cfg)})]
        (loop [step 1
               st (or (:initial-state cfg) {})
               trace-st (init-trace-session agent-profile cfg)
               deliverable nil
               diags []]
          (if (> step max-steps)
            {:outcome :no-fix-point
             :steps-run max-steps
             :state st
             :deliverable deliverable
             :trace (finalize-trace-session trace-st :no-fix-point deliverable)
             :diagnostics (conj diags {:effect :diagnose
                                       :reason :fix-point-not-reached
                                       :max-steps max-steps})}
            (let [t-in (record-trace-event trace-st {:kind :input
                                                     :ts-ms step
                                                     :payload {:step step
                                                               :prompt (:initial-prompt cfg)}})
                  step-res (try
                             (harness-fn {:step step
                                          :prompt (:initial-prompt cfg)
                                          :model (:model cfg)
                                          :workspace-path (:workspace-path cfg)
                                          :spec spec
                                          :state st})
                             (catch #?(:clj Throwable :cljs :default) e
                               {:ok? false
                                :error :harness-invocation-failed
                                :detail (ex-message e)}))]
              (if-not (:ok? step-res)
                (let [err-diag {:effect :diagnose
                                :reason (or (:error step-res) :harness-step-failed)
                                :step step
                                :detail (:detail step-res)}]
                  {:outcome :no-fix-point
                   :steps-run step
                   :error (or (:error step-res) :harness-step-failed)
                   :state st
                   :deliverable deliverable
                   :trace (finalize-trace-session t-in :no-fix-point deliverable)
                   :diagnostics (conj diags err-diag)})
                (let [t-out (reduce record-trace-event t-in (or (:trace-events step-res) []))
                      next-st (if (contains? step-res :state) (:state step-res) st)
                      next-deliv (if (contains? step-res :deliverable) (:deliverable step-res) deliverable)]
                  (if (boolean (pred next-st))
                    {:outcome :passed
                     :steps-run step
                     :state next-st
                     :deliverable next-deliv
                     :trace (finalize-trace-session t-out :passed next-deliv)
                     :diagnostics diags}
                    (recur (inc step) next-st t-out next-deliv diags)))))))))))
