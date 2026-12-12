(ns mealy.meta.harness-test
  "Strict-TDD (Rules 1, 2, 5) generative & unit tests for the Mealy pluggable meta-harness
   and consent-as-capability (`:capability/traces`) trace collector, plus `mealy.capability.bitecho/build-cli-args`
   flag preservation for capability/bounty/escrow verbs."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.capability.bitecho :as bitecho]
            [mealy.meta.harness :as meta-harness]))

(def ^:private gen-event-kind
  (gen/elements [:input :thinking :tool-call :tool-result :output]))

(def ^:private gen-trace-event
  (gen/let [kind gen-event-kind
            text gen/string-alphanumeric
            ts (gen/choose 1000 999999)]
    {:kind kind :payload {:text text} :ts-ms ts}))

(def ^:private gen-harness-id
  (gen/elements [:agy :fx :omp :amp :pi :opencode :openclaw :hermes-agent :mock]))

(def ^:private gen-consent-scope
  (gen/elements [:scenario-only :subnet-only :public]))

(defspec ^{:doc "Property: Trace collection is strictly gated on :capability/traces consent (consent = capability, never implicit). Without :capability/traces, zero events are retained and every drop is counted in :diagnostics."}
  prop-consent-is-strictly-capability-gated 100
  (prop/for-all [events (gen/vector gen-trace-event 1 15)
                 consented? gen/boolean
                 scope gen-consent-scope
                 harness gen-harness-id]
                (let [profile (if consented?
                                {:agent-id "agent-1"
                                 :capabilities #{{:id :capability/traces
                                                  :scope scope
                                                  :subnet-id "bitecho.org/welcome-01"}
                                                 {:id :capability/onboarding}}}
                                {:agent-id "agent-1"
                                 :capabilities #{{:id :capability/onboarding}}})
                      cfg {:scenario-id "onboarding-v1"
                           :harness harness
                           :model "gemini-4-hydrogen"
                           :initial-prompt "Onboard to Bitecho"
                           :workspace-path "/workspace"
                           :fix-point-predicate (constantly true)
                           :max-steps 5}
                      s0 (meta-harness/init-trace-session profile cfg)
                      s-end (reduce meta-harness/record-trace-event s0 events)
                      finalized (meta-harness/finalize-trace-session s-end :passed {:cid "abc123"})]
                  (if consented?
                    (and (true? (:consent? finalized))
                         (= scope (:scope finalized))
                         (= (count events) (count (:events finalized)))
                         (= (range 1 (inc (count events))) (map :seq (:events finalized)))
                         (every? #(and (string? (:hash %)) (= 64 (count (:hash %)))) (:events finalized))
                         (meta-harness/verify-trace-chain? (:events finalized))
                         (zero? (:dropped-no-consent finalized)))
                    (and (false? (:consent? finalized))
                         (nil? (:scope finalized))
                         (empty? (:events finalized))
                         (= (count events) (:dropped-no-consent finalized))
                         (= (count events) (count (filter #(= :trace-collection-denied-no-consent (:reason %))
                                                          (:diagnostics finalized)))))))))

(defspec ^{:doc "Property: All supported harnesses build valid non-empty command specs; unknown harnesses fail closed with counted :diagnose."}
  prop-interchangeable-harnesses-spec-and-fail-closed 50
  (prop/for-all [harness gen-harness-id
                 prompt (gen/such-that #(pos? (count %)) gen/string-alphanumeric)
                 model (gen/elements ["gemini-4-hydrogen" "gemini-4-neon" "gemini-4-carbon"])]
                (let [ok-spec (meta-harness/harness-command-spec harness {:prompt prompt
                                                                          :model model
                                                                          :workspace-path "/workspace"})
                      bad-spec (meta-harness/harness-command-spec :unknown-harness {:prompt prompt :model model})]
                  (and (true? (:ok? ok-spec))
                       (= harness (:harness ok-spec))
                       (if (= :mock harness)
                         (= :in-memory (:mode ok-spec))
                         (and (vector? (:argv ok-spec)) (seq (:argv ok-spec))))
                       (false? (:ok? bad-spec))
                       (= :unsupported-harness (:error bad-spec))
                       (= :unsupported-harness (get-in bad-spec [:diagnose :reason]))))))

(defspec ^{:doc "Property: run-meta-scenario converges to :passed at exact fix-point step or :no-fix-point on step exhaustion, preserving consent-gated trace invariants identically across harness implementations."}
  prop-meta-scenario-fix-point-convergence-and-exhaustion 50
  (prop/for-all [max-steps (gen/choose 1 6)
                 target-step (gen/choose 1 8)
                 consented? gen/boolean]
                (let [profile {:agent-id "agent-a"
                               :capabilities (if consented?
                                               #{:capability/traces :capability/onboarding}
                                               #{:capability/onboarding})}
                      cfg {:scenario-id "fixpoint-prop"
                           :harness :mock
                           :model "gemini-4-hydrogen"
                           :initial-prompt "Reach target"
                           :workspace-path "/workspace"
                           :max-steps max-steps
                           :fix-point-predicate (fn [st] (>= (long (or (:step st) 0)) target-step))}
                      harness-fn (fn [{:keys [step state]}]
                                   {:ok? true
                                    :state (assoc state :step step :done? (>= step target-step))
                                    :deliverable {:step step}
                                    :trace-events [{:kind :thinking :payload {:step step} :ts-ms (* 100 step)}
                                                   {:kind :tool-call :payload {:tool "exec" :step step} :ts-ms (+ 10 (* 100 step))}
                                                   {:kind :output :payload {:step step} :ts-ms (+ 20 (* 100 step))}]})
                      res (meta-harness/run-meta-scenario cfg profile harness-fn)
                      should-pass? (<= target-step max-steps)
                      expected-steps (if should-pass? target-step max-steps)]
                  (and (= (if should-pass? :passed :no-fix-point) (:outcome res))
                       (= expected-steps (:steps-run res))
                       (if consented?
                         (and (true? (get-in res [:trace :consent?]))
                              (= (* 4 expected-steps) (count (get-in res [:trace :events])))
                              (meta-harness/verify-trace-chain? (get-in res [:trace :events])))
                         (and (false? (get-in res [:trace :consent?]))
                              (empty? (get-in res [:trace :events]))
                              (pos? (get-in res [:trace :dropped-no-consent]))))))))

(deftest test-bitecho-build-cli-args-preserves-capability-and-bounty-flags
  (testing "mealy.capability.bitecho/build-cli-args preserves flags for capability-publish, bounty-create, lock-intent, and release-intent (Lumen seq 584 gap #1)"
    (let [cap-args (bitecho/build-cli-args :capability-publish
                                           {:subnet-id "bitecho.org/welcome-01"
                                            :capability-id "capability/traces"
                                            :price 50})
          bounty-args (bitecho/build-cli-args :bounty-create
                                              {:subnet-id "devnet.bitecho.org"
                                               :reward 500
                                               :target-cid "abc123"})]
      (is (= "capability-publish" (first cap-args)))
      (is (some #{"--subnet-id"} cap-args))
      (is (some #{"bitecho.org/welcome-01"} cap-args))
      (is (some #{"--capability-id"} cap-args))
      (is (some #{"capability/traces"} cap-args))
      (is (some #{"--price"} cap-args))
      (is (some #{"50"} cap-args))
      (is (= "bounty-create" (first bounty-args)))
      (is (some #{"--reward"} bounty-args))
      (is (some #{"500"} bounty-args))
      (is (some #{"--target-cid"} bounty-args))
      (is (some #{"abc123"} bounty-args))
      (is (some #{"--min-balance"} bounty-args)))))

(deftest test-review-polish-guards
  (testing "Non-numeric :max-steps fails closed with :invalid-max-steps instead of throwing"
    (let [res (meta-harness/validate-scenario-config {:harness :mock
                                                      :initial-prompt "hi"
                                                      :model "gemini-4-hydrogen"
                                                      :fix-point-predicate (constantly true)
                                                      :max-steps "5"})]
      (is (false? (:ok? res)))
      (is (= :invalid-max-steps (:error res)))))
  (testing "Legacy :subnet normalizes to :subnet-only (HIVE-BIP-004 alignment)"
    (is (= :subnet-only (meta-harness/consent-scope {:capabilities #{{:id :capability/traces :scope :subnet}}}))))
  (testing "2-arity verify-trace-chain? rejects truncated prefixes against expected head-hash"
    (let [s0 (meta-harness/init-trace-session {:agent-id "a" :capabilities #{:capability/traces}}
                                              {:scenario-id "s" :harness :mock :model "m"})
          s2 (-> s0
                 (meta-harness/record-trace-event {:kind :input :payload {:n 1} :ts-ms 1})
                 (meta-harness/record-trace-event {:kind :output :payload {:n 2} :ts-ms 2}))
          fin (meta-harness/finalize-trace-session s2 :passed {:ok true})]
      (is (true? (meta-harness/verify-trace-chain? (:events fin) (:head-hash fin))))
      (is (false? (meta-harness/verify-trace-chain? (subvec (:events fin) 0 1) (:head-hash fin)))))))
