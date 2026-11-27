(ns mealy.agent.graph-test
  "Generative property and unit tests for Declarative Coding Agent, Autoregressive Decoder,
   Knowledge Base (KB), and Bitecho Daemon Bridge Capability (:net/bitecho)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.agent.graph :as graph]
            [mealy.capability.bitecho :as bitecho]
            [mealy.graph.binder :as binder]
            [mealy.graph.runtime :as runtime]
            [mealy.kb.device :as kb-dev]
            [mealy.kb.rbac :as rbac]
            [mealy.kb.store :as kb]))

;; -----------------------------------------------------------------------------
;; 1. Property Test: Coding Agent Turn Bounds and Event-Log Hash Chain
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: coding-agent-graph respects turn bounds and maintains a valid hash chain."}
  prop-coding-agent-graph-turn-bounds-and-hash-chain
  40
  (prop/for-all [max-turns (gen/choose 2 5)
                 max-errors (gen/choose 1 3)
                 tool-turn-count (gen/choose 0 3)]
                (let [scripted-turns (vec (concat (repeat tool-turn-count "<|tool_call>call:eval_clojure{code:\"(+ 1 2)\"}<tool_call|>")
                                                  ["Final answer: 3"]))
                      responses-atom (atom scripted-turns)
                      mock-gen (fn [_prompt]
                                 (let [r (first @responses-atom)]
                                   (when (seq @responses-atom)
                                     (swap! responses-atom subvec 1))
                                   (or r "Default answer")))
                      mock-tool (fn [_ctx _code _turn]
                                  {:status :success :output "3"})
                      opts {:max-turns max-turns
                            :max-consecutive-errors max-errors
                            :tool-eval-fn mock-tool
                            :generate-fn mock-gen
                            :nudge-on-blind-solution? false}
                      graph-ast (graph/coding-agent-graph opts)
                      dev-ast (graph/default-agent-device opts)
                      bound (binder/bind-agent graph-ast dev-ast opts)
                      executed (-> bound
                                   (runtime/enqueue-input :prompt-in "Calculate 1+2")
                                   runtime/run-graph!)
                      final-out (first (get-in executed [:outbox :final-out]))
                      event-log (:event-log executed)
                      replayed (runtime/replay-graph graph-ast event-log)]
                  (and (map? final-out)
                       (string? (:final-answer final-out))
                       (<= (count (:turn-telemetry final-out)) max-turns)
                       (runtime/verify-event-log-chain event-log)
                       (= (:outbox executed) (:outbox replayed))
                       (= (:node-states executed) (:node-states replayed))))))

;; -----------------------------------------------------------------------------
;; 2. Property Test: Autoregressive Decoder Greedy Stopping & Replay
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: autoregressive-decoder-graph stops on EOS or max-new-tokens and replays deterministically."}
  prop-autoregressive-decoder-graph-greedy-stopping
  40
  (prop/for-all [vocab-size (gen/choose 5 20)
                 eos-id (gen/choose 1 4)
                 max-new-tokens (gen/choose 3 8)
                 eos-pos (gen/choose 1 10)]
                (let [step-counter (atom 0)
                      mock-gpu (fn [_in-port _payload _cas-store]
                                 (let [step (swap! step-counter inc)
                                       target-tok (if (= step eos-pos)
                                                    eos-id
                                                    (let [cand (mod (inc step) vocab-size)]
                                                      (if (= cand eos-id) (mod (+ cand 2) vocab-size) cand)))
                                       logits #?(:clj (float-array vocab-size)
                                                 :cljs (js/Float32Array. vocab-size))]
                                   (aset logits (int target-tok) (float 100.0))
                                   {:logits [logits] :out [logits]}))
                      opts {:max-new-tokens max-new-tokens
                            :eos-id eos-id}
                      decoder-ast (graph/autoregressive-decoder-graph opts)
                      device-ast [:device {:id :mock-gpu-dev}
                                  [:cap {:id :gpu :type :compute/einsum}]]
                      bound (binder/bind-agent decoder-ast device-ast {:capabilities {:gpu mock-gpu}})
                      executed (-> bound
                                   (runtime/enqueue-input :tokens-in [10 20])
                                   runtime/run-graph!)
                      tokens-out (first (get-in executed [:outbox :tokens-out]))
                      expected-tokens
                      (loop [step 1
                             acc []]
                        (if (> step max-new-tokens)
                          acc
                          (if (= step eos-pos)
                            acc
                            (let [cand (mod (inc step) vocab-size)
                                  tok (if (= cand eos-id) (mod (+ cand 2) vocab-size) cand)]
                              (recur (inc step) (conj acc tok))))))
                      edn-log (edn/read-string (pr-str (:event-log executed)))
                      replayed (runtime/replay-graph decoder-ast edn-log)]
                  (and (== 1 (count (get-in executed [:outbox :tokens-out])))
                       (= expected-tokens tokens-out)
                       (= (:outbox executed) (:outbox replayed))))))

;; -----------------------------------------------------------------------------
;; 3. Property & Unit Tests: :net/bitecho JSONL Capability & Budget Floor Guard
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: :net/bitecho builds valid JSONL commands and enforces --min-balance floor guard."}
  prop-bitecho-capability-jsonl-generation-and-budget-guard
  40
  (prop/for-all [subnet-id (gen/elements ["global" "agents" "devnet.bitecho.org"])
                 peer-id (gen/not-empty gen/string-alphanumeric)
                 msg (gen/not-empty gen/string-alphanumeric)
                 min-bal (gen/choose 500 5000)
                 bal-delta (gen/choose -400 1000)]
                (let [current-bal (+ min-bal bal-delta)
                      send-map (bitecho/build-command-map :send {:peer peer-id :message msg :subnet-id subnet-id :min-balance min-bal})
                      bcast-map (bitecho/build-command-map :broadcast {:subnet-id subnet-id :message msg :min-balance min-bal})
                      wait-map (bitecho/build-command-map :wait-event {:subnet-id subnet-id :min-broadcast-seq 42 :timeout-ms 5000})
                      inbox-map (bitecho/build-command-map :inbox {:subnet-id subnet-id})
                      guard-res (bitecho/check-budget-floor send-map current-bal)]
                  (and (= "send" (get send-map "cmd"))
                       (= peer-id (get send-map "peer"))
                       (= msg (get send-map "message"))
                       (= min-bal (get send-map "min_balance"))
                       (= "broadcast" (get bcast-map "cmd"))
                       (= subnet-id (get bcast-map "subnet_id"))
                       (= min-bal (get bcast-map "min_balance"))
                       (= "wait-event" (get wait-map "cmd"))
                       (= 42 (get wait-map "min_broadcast_seq"))
                       (= "inbox" (get inbox-map "cmd"))
                       (true? (get inbox-map "peek"))
                       (= (>= current-bal min-bal) (:ok? guard-res))))))

(deftest test-bitecho-capability-verbs-and-graph-integration
  (testing ":net/bitecho capability generates canonical JSONL commands for status, subscribe, unsubscribe, inbox --peek, wait-event, send, broadcast, and enforces --min-balance"
    ;; 1. Verify CLI args & JSONL line generation
    (is (= ["status"] (bitecho/build-cli-args :status {})))
    (is (= ["subscribe" "--subnet-id" "agents"]
           (bitecho/build-cli-args :subscribe {:subnet-id "agents"})))
    (is (= ["unsubscribe" "--subnet-id" "agents"]
           (bitecho/build-cli-args :unsubscribe {:subnet-id "agents"})))
    (is (= ["inbox" "--peek" "--subnet-id" "agents"]
           (bitecho/build-cli-args :inbox {:subnet-id "agents"})))
    (is (= ["wait-event" "--subnet-id" "agents" "--min-broadcast-seq" "7" "--timeout-ms" "3000"]
           (bitecho/build-cli-args :wait-event {:subnet-id "agents" :min-broadcast-seq 7 :timeout-ms 3000})))
    (is (= ["broadcast" "--subnet-id" "agents" "--message" "hello" "--min-balance" "2000"]
           (bitecho/build-cli-args :broadcast {:subnet-id "agents" :message "hello" :min-balance 2000})))
    (is (= ["send" "--peer" "alice" "--message" "hi" "--subnet-id" "agents" "--min-balance" "1500"]
           (bitecho/build-cli-args :send {:peer "alice" :message "hi" :subnet-id "agents" :min-balance 1500})))
    (is (= ["send" "--peer" "alice" "--message" "hi" "--session-id" "sess-42" "--subnet-id" "agents" "--min-balance" "1500"]
           (bitecho/build-cli-args :send {:peer "alice" :message "hi" :session-id "sess-42" :subnet-id "agents" :min-balance 1500})))
    (is (= "sess-42"
           (get (bitecho/build-command-map :send {:peer "alice" :message "hi" :session-id "sess-42"}) "session_id")))

    ;; 2. Verify graph integration with :net/bitecho capability & budget floor guard
    (let [sent-lines (atom [])
          mock-bridge (fn [jsonl-line cmd-map]
                        (swap! sent-lines conj (str/trimr jsonl-line))
                        {:ok true :cmd (get cmd-map "cmd") :balance 800})
          agent-hiccup
          [:agent {:id :bitecho-agent
                   :ins [:cmd-in]
                   :outs [:net-reply]
                   :requires {:net {:type :net/bitecho
                                    :subnet-id "agents"
                                    :min-balance 1000
                                    :bridge-fn mock-bridge}}}
           [:mealy {:id :router
                    :ins [:in :reply]
                    :outs [:status :subscribe :inbox :wait-event :broadcast :out]
                    :init-state {}
                    :step (fn [st port payload]
                            (case port
                              :in [st {(:verb payload) [(:data payload)]}]
                              :reply [st {:out [payload]}]))}]
           [:conn [:agent/in :cmd-in] [:router :in]]
           [:conn [:router :status] [:cap/net :status]]
           [:conn [:router :subscribe] [:cap/net :subscribe]]
           [:conn [:router :inbox] [:cap/net :inbox]]
           [:conn [:router :wait-event] [:cap/net :wait-event]]
           [:conn [:router :broadcast] [:cap/net :broadcast]]
           [:conn [:cap/net :reply] [:router :reply]]
           [:conn [:router :out] [:agent/out :net-reply]]]
          dev-hiccup
          [:device {:id :light-node-dev}
           [:cap {:id :bitecho-net :type :net/bitecho}]]
          bound (binder/bind-agent agent-hiccup dev-hiccup)
          ;; Step 1: subscribe -> succeeds and updates known balance to 800 ECH
          step1 (-> bound
                    (runtime/enqueue-input :cmd-in {:verb :subscribe :data {:subnet-id "agents"}})
                    runtime/run-graph!)
          ;; Step 2: broadcast with balance 800 < min-balance 1000 -> blocked by budget floor guard!
          step2 (-> step1
                    (runtime/enqueue-input :cmd-in {:verb :broadcast :data {:message "expensive msg"}})
                    runtime/run-graph!)
          replies (get-in step2 [:outbox :net-reply])]
      (is (= 1 (count @sent-lines)))
      (is (= 2 (count replies)))
      (is (= "insufficient-balance-floor" (:error (second replies))))
      (is (= :request-faucet-topup (first (:event (second replies)))))
      (is (runtime/verify-event-log-chain (:event-log step2))))))

;; -----------------------------------------------------------------------------
;; 4. Unit Tests: Knowledge Base (mealy.kb.{store,rbac,device})
;; -----------------------------------------------------------------------------

(deftest test-kb-store-rbac-and-device
  (testing "mealy.kb.store, mealy.kb.rbac, and mealy.kb.device operate purely in .cljc"
    (let [kb0 (rbac/create-initial-rbac-kb)
          ;; Valid grant
          r1 (kb/commit-with-schema kb0 [:assert [:has_role :grace :developer]])
          kb1 (:committed r1)
          ;; SoD violation: Bob is deployer, cannot become auditor
          r2 (kb/commit-with-schema kb1 [:assert [:has_role :bob :auditor]])
          ;; Stream generation & oracle folding
          stream (rbac/generate-rbac-stream {:seed 42 :length 16})
          oracle-kb (rbac/fold-oracle-stream kb0 stream)
          metrics (rbac/evaluate-snapshot-f1 oracle-kb oracle-kb)]
      (is (some? kb1))
      (is (= :separation-of-duty (get-in r2 [:rejected :violation])))
      (is (== 1.0 (:f1 metrics)))
      (is (string? (rbac/render-snapshot oracle-kb 16))))

    ;; Kinship KB + device relation matrix construction
    (let [kin-schema {:parent {:arity 2 :sorts [:person :person] :denial #{:acyclic}}}
          kin-kb (-> (kb/create-kb kin-schema {:entities {0 :person 1 :person 2 :person}})
                     (kb/assert-fact [:parent 0 1])
                     (kb/assert-fact [:parent 1 2]))
          mat (kb-dev/build-relation-matrices kin-kb 3)]
      (is (= [3 3 3] (:shape mat)))
      (is (= [0 1] (kb-dev/query-host-kb-reference kin-kb :ancestor 2 3))))))
