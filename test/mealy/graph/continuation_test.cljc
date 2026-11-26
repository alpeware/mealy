(ns mealy.graph.continuation-test
  "MEALY-BIP-001 M1 (Event-log continuation) generative & unit tests."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.graph.runtime :as runtime]))

(defn- counter-graph
  []
  [:agent {:id :counter-agent
           :ins [:inc-in]
           :outs [:count-out]}
   [:mealy {:id :counter
            :init-state {:total 0 :seen []}
            :ins [:inc]
            :outs [:out]
            :step (fn [st _in-port payload]
                    (let [n (long payload)
                          next-st (-> st
                                      (update :total + n)
                                      (update :seen conj n))]
                      [next-st {:out [(:total next-st)]}]))}]
   [:conn [:agent/in :inc-in] [:counter :inc]]
   [:conn [:counter :out] [:agent/out :count-out]]])

(defspec ^{:doc "M1 generative invariant: multi-turn continue-graph produces individually verifiable segments whose concatenation forms one unbroken GENESIS-HASH chain and replays identically."}
  prop-multi-turn-event-log-continuation
  50
  (prop/for-all [turns (gen/vector (gen/choose 1 100) 2 6)]
                (let [g (counter-graph)
                      init-inst (runtime/compile-graph g)
                      {:keys [segments final-inst]}
                      (reduce
                       (fn [{:keys [inst segments]} val]
                         (let [prepared (if (empty? segments)
                                          inst
                                          (runtime/continue-graph inst))
                               executed (-> prepared
                                            (runtime/enqueue-input :inc-in val)
                                            runtime/run-graph!)]
                           {:inst executed
                            :segments (conj segments (:event-log executed))
                            :final-inst executed}))
                       {:inst init-inst :segments [] :final-inst nil}
                       turns)
                      full-log (vec (mapcat identity segments))
                      ;; Verify each segment against the prior tip
                      all-segments-valid?
                      (loop [segs segments
                             tip {:tx 0 :prev-hash runtime/GENESIS-HASH}]
                        (if (empty? segs)
                          true
                          (let [seg (first segs)]
                            (and (runtime/verify-event-log-chain seg tip)
                                 (recur (rest segs) (runtime/event-log-tip seg))))))
                      ;; Verify full concatenated chain from GENESIS-HASH
                      full-valid? (runtime/verify-event-log-chain full-log)
                      ;; Verify deterministic replay reproduces final node state
                      replayed (runtime/replay-graph g full-log)]
                  (and all-segments-valid?
                       full-valid?
                       (= (:tx final-inst) (count full-log))
                       (= (:prev-hash final-inst) (:event/hash (last full-log)))
                       (= (get-in final-inst [:node-states :counter])
                          (get-in replayed [:node-states :counter]))
                       (= (reduce + turns)
                          (get-in final-inst [:node-states :counter :total]))))))

(defspec ^{:doc "M1 generative invariant: compiling a fresh graph with :chain-tip from turn 1 seamlessly continues the hash chain."}
  prop-fresh-compile-with-chain-tip-continues-chain
  40
  (prop/for-all [v1 (gen/choose 1 50)
                 v2 (gen/choose 1 50)]
                (let [g (counter-graph)
                      run1 (-> (runtime/compile-graph g)
                               (runtime/enqueue-input :inc-in v1)
                               runtime/run-graph!)
                      tip1 (runtime/event-log-tip run1)
                      run2 (-> (runtime/compile-graph g {:chain-tip tip1})
                               (runtime/enqueue-input :inc-in v2)
                               runtime/run-graph!)
                      combined (into (:event-log run1) (:event-log run2))]
                  (and (= (:tx tip1) (count (:event-log run1)))
                       (= (:prev-hash tip1) (:event/hash (last (:event-log run1))))
                       (runtime/verify-event-log-chain (:event-log run2) tip1)
                       (runtime/verify-event-log-chain combined)))))

(deftest event-log-continuation-guardrails-test
  (testing "event-log-tip returns genesis tip for empty log or fresh instance"
    (is (= {:tx 0 :prev-hash runtime/GENESIS-HASH}
           (runtime/event-log-tip [])))
    (is (= {:tx 0 :prev-hash runtime/GENESIS-HASH}
           (runtime/event-log-tip (runtime/compile-graph (counter-graph))))))

  (testing "with-chain-tip rejects non-empty queue and malformed tips loudly"
    (let [inst (-> (runtime/compile-graph (counter-graph))
                   (runtime/enqueue-input :inc-in 1))]
      (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                            #"non-empty queue"
                            (runtime/with-chain-tip inst {:tx 5 :prev-hash runtime/GENESIS-HASH}))))
    (let [fresh (runtime/compile-graph (counter-graph))]
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                   (runtime/with-chain-tip fresh {:tx -1 :prev-hash runtime/GENESIS-HASH})))
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                   (runtime/with-chain-tip fresh {:tx 1 :prev-hash ""})))))

  (testing "tampered continuation segment fails verify-event-log-chain"
    (let [g (counter-graph)
          run1 (-> (runtime/compile-graph g)
                   (runtime/enqueue-input :inc-in 10)
                   runtime/run-graph!)
          tip1 (runtime/event-log-tip run1)
          run2 (-> (runtime/continue-graph run1)
                   (runtime/enqueue-input :inc-in 20)
                   runtime/run-graph!)
          tampered (assoc-in (:event-log run2) [0 :event/payload] 999)]
      (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                   (runtime/verify-event-log-chain tampered tip1))))))
