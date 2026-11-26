(ns mealy.intelligence.adapters.agy-remote-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.intelligence.adapters.agy-remote :as agy-remote]
            [mealy.intelligence.port :as port]))

(deftest prepare-and-finish-turn-roundtrip-test
  (testing "Two-phase inverted turn produces serializable :pending-turn and canonical response"
    (let [envelope (agy-remote/prepare-turn
                    {:prompt "Say hello"
                     :system "You are Lumen."
                     :json-schema {:type "object"}
                     :chain-tip {:tx 2 :prev-hash "abc"}}
                    {:created-at-ms 1795700000000})
          token (:pending-turn envelope)]
      (is (= :awaiting-host-completion (:status envelope)))
      (is (= :agy-remote (:adapter envelope)))
      (is (string? (:turn-id envelope)))
      (is (= "Say hello" (:prompt envelope)))
      (is (= "You are Lumen." (:system envelope)))
      (is (= {:type "object"} (:json-schema envelope)))
      (is (= :agy-remote (:adapter token)))
      (is (= {:tx 2 :prev-hash "abc"} (:chain-tip token)))

      (let [resp (agy-remote/finish-turn token "Hello back!")]
        (is (= "Hello back!" (:text resp)))
        (is (= :agy-remote (:adapter resp)))
        (is (= (:turn-id envelope) (:turn-id resp)))))))

(deftest validation-fails-loudly-test
  (testing "Malformed :pending-turn or completion throws ex-info loudly"
    (is (thrown? clojure.lang.ExceptionInfo
                 (agy-remote/finish-turn nil "hi")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (agy-remote/finish-turn {:adapter :hatch :version 1 :turn-id "t1"} "hi")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (agy-remote/finish-turn {:adapter :agy-remote :version 99 :turn-id "t1"} "hi")))
    (is (thrown? clojure.lang.ExceptionInfo
                 (agy-remote/finish-turn {:adapter :agy-remote :version 1 :turn-id "   "} "hi")))
    (let [env (agy-remote/prepare-turn {:prompt "hi"
                                        :opts {:nested-fn (fn [] :x) :ok 1}
                                        :messages [{:role "user" :content "hi" :cb (fn [] :y)}]})
          token (:pending-turn env)]
      (is (= {:ok 1} (get-in token [:request :opts])))
      (is (nil? (get-in token [:request :messages 0 :cb])))
      (is (thrown? clojure.lang.ExceptionInfo
                   (agy-remote/finish-turn token 123)))
      (is (thrown? clojure.lang.ExceptionInfo
                   (agy-remote/finish-turn token {:foo "bar"})))
      (is (= {:error true :reason "rate-limited" :adapter :agy-remote :turn-id (:turn-id token)}
             (agy-remote/finish-turn token {:error true :reason "rate-limited"}))))))

(deftest adapter-protocol-and-port-test
  (testing "AgyRemoteAdapter implements IInvertedIntelligenceAdapter and IIntelligencePort"
    (let [adapter (agy-remote/make-agy-remote-adapter)
          env (agy-remote/begin-turn adapter "ping")]
      (is (= :awaiting-host-completion (:status env)))
      (is (= "pong" (:text (agy-remote/complete-turn adapter (:pending-turn env) "pong")))))

    (testing "generate! without :host-complete-fn throws :awaiting-host-completion"
      (let [adapter (port/start-port! (agy-remote/make-agy-remote-adapter) {})]
        (is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"requires host completion"
                              (port/invoke-port! adapter "ping")))
        (port/stop-port! adapter)))

    (testing "generate! with :host-complete-fn completes via IIntelligencePort"
      (let [adapter (port/start-port!
                     (agy-remote/make-agy-remote-adapter
                      {:host-complete-fn (fn [env] (str "echo:" (:prompt env)))})
                     {})]
        (is (= "echo:ping" (:text (port/invoke-port! adapter "ping"))))
        (port/stop-port! adapter)))))

(deftest prop-agy-remote-roundtrip
  (let [res (tc/quick-check
             50
             (prop/for-all [prompt gen/string-ascii
                            reply gen/string-ascii]
                           (let [env (agy-remote/prepare-turn prompt)
                                 resp (agy-remote/finish-turn (:pending-turn env) reply)]
                             (and (= prompt (:prompt env))
                                  (= reply (:text resp))
                                  (= (:turn-id env) (:turn-id resp))
                                  (= :agy-remote (:adapter resp))))))]
    (is (:result res) (pr-str res))))
