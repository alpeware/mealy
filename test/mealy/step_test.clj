(ns mealy.step-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.graph.runtime :as runtime]
            [mealy.step :as step]))

(deftest step-begin-and-complete-chain-test
  (testing "Two-phase step-begin + step-complete produces a valid M1 SHA-256 hash chain"
    (let [ev {:msg_id "m-1" :from "axiom" :from_petname "axiom" :subnet_id "hive/poc" :text "Roll call?"}
          p1 (step/step-begin {:event ev
                               :middleware-opts {:self-id "lumen-1"}
                               :now-ms 1795700001000})
          _ (is (= :awaiting-completion (:status p1)))
          _ (is (string? (:prompt p1)))
          _ (is (= 1 (count (:event-log-entries p1))))
          _ (is (= 1 (get-in p1 [:chain-tip :tx])))

          roundtripped-token (step/decode-json (step/encode-json (:pending-turn p1)))
          p2 (step/step-complete {:pending-turn roundtripped-token
                                  :completion "{\"action\":\"dm\",\"to\":\"axiom\",\"text\":\"Gemma/Gemini\"}"})
          _ (is (= :completed (:status p2)))
          _ (is (= [{:action "dm" :to "axiom" :text "Gemma/Gemini"}] (:actions p2)))
          _ (is (= 1 (count (:event-log-entries p2))))
          _ (is (= 2 (get-in p2 [:chain-tip :tx])))

          full-log (vec (concat (:event-log-entries p1) (:event-log-entries p2)))]
      (is (true? (runtime/verify-event-log-chain full-log))))))

(deftest step-begin-middleware-drop-test
  (testing "Self-sent events are dropped with counted :diagnose effect (zero silent drops)"
    (let [ev {:msg_id "m-self" :from "lumen-1" :text "echo"}
          res (step/step-begin {:event ev
                                :middleware-opts {:self-id "lumen-1"}
                                :now-ms 1795700002000})]
      (is (= :dropped (:status res)))
      (is (= :self-filtered (:reason res)))
      (is (= :diagnose (get-in res [:diagnose :effect])))
      (is (= 1 (get-in res [:middleware-state :diagnostics :self-filtered])))
      (is (= step/default-chain-tip (:chain-tip res))))))

(deftest extract-actions-test
  (testing "Extracts JSON object, fenced JSON, JSON array, or falls back to :raw"
    (is (= [{:type "reply" :text "ok"}]
           (step/extract-actions "```json\n{\"type\":\"reply\",\"text\":\"ok\"}\n```")))
    (is (= [{:a 1} {:b 2}]
           (step/extract-actions "[{\"a\":1},{\"b\":2}]")))
    (is (= [{:type :raw :text "plain reply"}]
           (step/extract-actions "plain reply")))
    (is (= [] (step/extract-actions "   ")))))

(deftest cli-roundtrip-test
  (testing "run-cli handles step and complete via EDN/JSON temp files"
    (let [in-file (java.io.File/createTempFile "mealy-step-in" ".json")
          pt-file (java.io.File/createTempFile "mealy-step-pt" ".json")]
      (try
        (spit in-file (step/encode-json {:event {:msg_id "cli-1" :from "axiom" :text "hi"}}))
        (let [[code1 out1] (step/run-cli ["step" "--input" (.getAbsolutePath in-file) "--format" "edn"])
              res1 (edn/read-string out1)]
          (is (= 0 code1))
          (is (= :awaiting-completion (:status res1)))
          (spit pt-file (step/encode-json (:pending-turn res1)))
          (let [[code2 out2] (step/run-cli ["complete"
                                            "--pending-turn" (.getAbsolutePath pt-file)
                                            "--completion" "hello from cli"
                                            "--format" "json"])
                res2 (step/decode-json out2)]
            (is (= 0 code2))
            (is (= "completed" (:status res2)))
            (is (= "hello from cli" (get-in res2 [:response :text])))))
        (finally
          (.delete in-file)
          (.delete pt-file))))))

(deftest prop-multi-turn-hash-chain
  (let [res (tc/quick-check
             30
             (prop/for-all [turns (gen/vector (gen/tuple gen/string-alphanumeric gen/string-ascii) 1 5)]
                           (loop [remaining turns
                                  tip step/default-chain-tip
                                  entries []
                                  idx 0]
                             (if (empty? remaining)
                               (true? (runtime/verify-event-log-chain entries))
                               (let [[msg reply] (first remaining)
                                     p1 (step/step-begin {:event {:msg_id (str "id-" idx) :from "peer" :text msg}
                                                          :chain-tip tip
                                                          :now-ms (+ 1000 idx)})
                                     p2 (step/step-complete {:pending-turn (step/decode-json
                                                                            (step/encode-json (:pending-turn p1)))
                                                             :completion reply})]
                                 (recur (rest remaining)
                                        (:chain-tip p2)
                                        (into entries (concat (:event-log-entries p1) (:event-log-entries p2)))
                                        (inc idx)))))))]
    (is (:result res) (pr-str res))))
