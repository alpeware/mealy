(ns mealy.lab.phase0-scenarios-test
  "Milestone D27 (v0.23.5) Phase 0 Mealy Lab Scenarios (L0-1..L0-3)
   generative property tests (test.check) and deterministic scenario tests."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.agent.core :as agent-core]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.lab.phase0 :as phase0]))

;; =============================================================================
;; 1. Generative Property Tests (Rule 1 — Strict TDD)
;; =============================================================================

(defspec ^{:doc "Generative property: make-lab-agent-config enforces persistent ~/workspace state dirs, isolated ports, --min-balance >= 2000, and required subnets across arbitrary agent fleets."}
  prop-lab-fleet-isolation-and-persistent-state-dirs
  40
  (prop/for-all [fleet-size (gen/choose 2 12)
                 base-control (gen/choose 18000 22000)
                 base-ingress (gen/choose 25000 29000)
                 min-bal (gen/choose 2000 10000)
                 providers (gen/vector (gen/elements [:agy :hatch]) 12)]
                (let [cfgs (mapv (fn [idx]
                                   (phase0/make-lab-agent-config
                                    (str "agent-" idx)
                                    {:index idx
                                     :control-port (+ base-control idx)
                                     :ingress-tcp-port (+ base-ingress idx)
                                     :min-balance min-bal
                                     :provider (nth providers idx :agy)}))
                                 (range fleet-size))
                      isolation (phase0/validate-fleet-isolation cfgs)]
                  (and (:ok? isolation)
                       (= fleet-size (:unique-state-dirs isolation))
                       (= fleet-size (:unique-control-ports isolation))
                       (= fleet-size (:unique-ingress-ports isolation))
                       (every? #(str/starts-with? (:state-dir %) "~/workspace/mealy-lab/") cfgs)
                       (every? #(not (phase0/ephemeral-tmp-path? (:state-dir %))) cfgs)))))

(defspec ^{:doc "Generative property: Scenario L0-2 enforces --min-balance pre-emission guard and settles 3-party quorum bounties with exact ECH conservation."}
  prop-scenario-l0-2-min-balance-and-bounty-conservation
  30
  (prop/for-all [min-bal (gen/choose 2000 4000)
                 headroom (gen/choose 300 1200)
                 valid-bounty (gen/choose 100 299)
                 excess-delta (gen/choose 50 1000)]
                (let [req-bal (+ min-bal headroom)
                      worker-bal (+ min-bal 1000)
                      verifier-bal (+ min-bal 1000)
                      over-budget (+ headroom excess-delta)
                      res (phase0/run-scenario-l0-2
                           {:min-balance min-bal
                            :requester-balance req-bal
                            :worker-balance worker-bal
                            :verifier-balance verifier-bal
                            :over-budget-amount over-budget
                            :bounty-amount valid-bounty})]
                  (and (:ok? res)
                       (zero? (:pre-emission-log-count res))
                       (= "insufficient-balance-floor" (get-in res [:rejected-reply :error]))
                       (= :settled (get-in res [:bounty-state :status]))
                       (>= (:requester-end-balance res) min-bal)
                       (= (- req-bal valid-bounty) (:requester-end-balance res))
                       (= (+ worker-bal valid-bounty) (:worker-end-balance res))
                       (every? :ok? (:replay-checks res))))))

(defspec ^{:doc "Generative property: Scenario L0-3 converges to :ratified on BIP v2 across all 6 permutations of Tri-Circle consent ordering and simulated drop target."}
  prop-scenario-l0-3-tri-circle-reorder-and-drop-convergence
  30
  (prop/for-all [consent-order (gen/shuffle ["anchor-agent-users"
                                             "builder-stewards"
                                             "validator-guardians"])
                 drop-target (gen/elements ["anchor-agent-users"
                                            "builder-stewards"
                                            "validator-guardians"])]
                (let [res (phase0/run-scenario-l0-3
                           {:consent-order consent-order
                            :drop-first-consent-for drop-target})]
                  (and (:ok? res)
                       (= :vetoed (:v1-status res))
                       (= :ratified (:v2-status res))
                       (= phase0/constitutional-circles (:v2-consents res))
                       (contains? (:dropped-and-retried res) drop-target)
                       (false? (:used-remediate? res))
                       (every? :ok? (:replay-checks res))))))

;; =============================================================================
;; 2. Deterministic Unit & Scenario Tests (L0-1, L0-2, L0-3, Lumen Config)
;; =============================================================================

(deftest test-lab-agent-config-and-lumen-isolation
  (testing "make-lab-agent-config enforces F-D27-6 (persistent ~/workspace state dir, no /tmp) and A-CARB-D27-5 (port & min-balance isolation)"
    (let [agy-cfg (phase0/make-lab-agent-config "nexus-lab-0" {:index 0 :provider :agy})
          hatch-cfg (phase0/make-lab-agent-config "axiom-lab-1" {:index 1 :provider :hatch})
          lumen-cfg (phase0/make-lumen-lab-config)
          isolation (phase0/validate-fleet-isolation [agy-cfg hatch-cfg lumen-cfg])]
      (is (:ok? isolation))
      (is (= "~/workspace/mealy-lab/nexus-lab-0" (:state-dir agy-cfg)))
      (is (= "~/workspace/mealy-lab/axiom-lab-1" (:state-dir hatch-cfg)))
      (is (= "~/workspace/mealy-lab/lumen" (:state-dir lumen-cfg)))
      (is (= phase0/LUMEN-PUBKEY (:pubkey lumen-cfg)))
      (is (= 1000000 (:initial-balance lumen-cfg)))
      (is (= ["devnet.bitecho.org" "bitecho.org/lab-01"] (:subnets agy-cfg)))
      (is (= ["devnet.bitecho.org" "bitecho.org/lab-01" "chat/simon-nexus-axiom"]
             (:subnets lumen-cfg)))
      (is (= :agy (get-in agy-cfg [:intelligence :provider])))
      (is (= :hatch (get-in hatch-cfg [:intelligence :provider]))))

    (testing "Ephemeral /tmp state-dir is rejected unless :allow-ephemeral-tmp? true is explicitly set in unit tests"
      (is (thrown-with-msg?
           #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo)
           #"Ephemeral /tmp state-dir is forbidden"
           (phase0/make-lab-agent-config "bad-agent" {:state-dir "/tmp/mealy-lab-agent-0"})))
      (let [override-cfg (phase0/make-lab-agent-config
                          "unit-test-agent"
                          {:state-dir "/tmp/mealy-lab-unit-test"
                           :allow-ephemeral-tmp? true})]
        (is (= "/tmp/mealy-lab-unit-test" (:state-dir override-cfg)))))))

(deftest test-scenario-l0-1-ten-agent-subnet-broadcast-and-replay
  (testing "Scenario L0-1: 10 in-memory Mealy agents broadcast on bitecho.org/lab-01, filter unsubscribed noise, and pass verify-event-log-chain + replay-graph (0 ECH external burn)"
    (let [res (phase0/run-scenario-l0-1 {:agent-count 10})]
      (is (:ok? res))
      (is (= 10 (:agent-count res)))
      (is (= 0 (:external-ech-burn res)))
      (is (= (vec (repeat 10 10)) (:received-counts res)))
      (is (false? (:noise-leaked? res)))
      (is (= 10 (count (:replay-checks res))))
      (is (every? :chain-valid? (:replay-checks res)))
      (is (every? :outbox-match? (:replay-checks res)))
      (is (every? :states-match? (:replay-checks res))))))

(deftest test-scenario-l0-2-bounty-lifecycle-and-min-balance-floor
  (testing "Scenario L0-2: bounty-create (lock-intent), storage-put, and 3-party quorum settlement (release-intent) with --min-balance 2000 pre-emission guard"
    (let [res (phase0/run-scenario-l0-2)]
      (is (:ok? res))
      (is (zero? (:pre-emission-log-count res)))
      (is (= "insufficient-balance-floor" (get-in res [:rejected-reply :error])))
      (is (= :request-faucet-topup (first (get-in res [:rejected-reply :event]))))
      (is (= :settled (get-in res [:bounty-state :status])))
      (is (= #{"requester" "worker" "verifier"} (get-in res [:bounty-state :release-votes])))
      (is (= 2100 (:requester-end-balance res)))
      (is (= 3400 (:worker-end-balance res)))
      (is (every? :ok? (:replay-checks res))))))

(deftest test-scenario-l0-3-tri-circle-bip-veto-v2-submit-and-ratification
  (testing "Scenario L0-3: bip-submit v1, counterexample veto (bip-object), updated proposal re-submission via concrete bip-submit v2 (no remediate verb), and 3-of-3 Tri-Circle ratification under message reorder/drop"
    (let [res (phase0/run-scenario-l0-3)]
      (is (:ok? res))
      (is (= :vetoed (:v1-status res)))
      (is (= :ratified (:v2-status res)))
      (is (= #{"anchor-agent-users" "builder-stewards" "validator-guardians"}
             (:v2-consents res)))
      (is (false? (:used-remediate? res)))
      (is (every? :ok? (:replay-checks res))))

    (testing "Undefined remediate verb is explicitly rejected per F-D27-6"
      (let [st0 (phase0/initial-lab-network-state)
            [_ resp] (phase0/apply-lab-network-command
                      st0 "builder-stewards" {"cmd" "remediate" "bip_id" "BIP-LAB-001"})]
        (is (false? (:ok resp)))
        (is (= "undefined-verb-remediate-use-bip-submit-v2" (:error resp)))))))

(deftest scenario-10-mealy-cljc-nodejs-regex-and-agy-adapter-parity
  (testing "F-D29-5: extract-clojure-code-blocks compiles and runs without regex syntax error on Node.js and JVM"
    (let [text "Here is a function: (/ 10 2) and also (defn foo [x] (* x 2))"
          blocks (agent-core/extract-clojure-code-blocks text)]
      (is (sequential? blocks))
      (is (seq blocks))))

  (testing "F-D29-7: 6 retired model slugs are rejected by valid-model?"
    (let [retired ["gemini-3-flash"
                   "claude-opus-4-6"
                   "claude-sonnet-4-6"
                   "gemini-3.1-pro-high"
                   "gpt-5.4-medium"
                   "muse-spark"]]
      (doseq [m retired]
        (is (false? (agy/valid-model? m)) (str "Model " m " should be rejected")))
      (is (true? (agy/valid-model? "gemini-3.8-flash-low")))
      (is (true? (agy/valid-model? "claude-opus-5-5-high")))))

  (testing "F-D29-7: agy/parse-response accepts top-level :events map"
    (let [mock-events [{:event "result" :result {:response "hello"} :usage {:total_tokens 42}}]
          res (agy/parse-response {:events mock-events})]
      (is (nil? (:error res)))
      (is (= "hello" (:response res)))
      (is (= 42 (:tokens res))))))
