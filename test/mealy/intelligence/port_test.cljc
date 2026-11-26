(ns mealy.intelligence.port-test
  "MEALY-BIP-001 M2 (Intelligence-port contract) generative & unit tests."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.graph.binder :as binder]
            [mealy.graph.runtime :as runtime]
            [mealy.intelligence.port :as port]))

(defspec ^{:doc "M2 generative invariant: normalize-request accepts any prompt string or map and returns a canonical request map."}
  prop-normalize-request-canonical
  50
  (prop/for-all [prompt gen/string-alphanumeric
                 model gen/string-alphanumeric]
                (let [from-str (port/normalize-request prompt)
                      from-map (port/normalize-request {:prompt prompt :model model :opts {:temp 0.2}})]
                  (and (= prompt (:prompt from-str))
                       (map? (:opts from-str))
                       (= prompt (:prompt from-map))
                       (= model (:model from-map))
                       (= {:temp 0.2} (:opts from-map))))))

(defspec ^{:doc "M2 generative invariant: normalize-response validates canonical {:text <string>} responses."}
  prop-normalize-response-canonical
  50
  (prop/for-all [txt gen/string-alphanumeric
                 toks (gen/choose 0 500)]
                (let [res (port/normalize-response {:text txt :new-tokens toks})]
                  (and (= txt (:text res))
                       (= toks (:new-tokens res))))))

(deftest intelligence-port-lifecycle-and-canonical-signature-test
  (testing "IIntelligencePort lifecycle (start-session! -> generate! -> stop-session!) via :intelligence/port capability"
    (let [events (atom [])
          port-impl (reify port/IIntelligencePort
                      (start-session! [this opts]
                        (swap! events conj [:start opts])
                        this)
                      (generate! [_ req]
                        (swap! events conj [:generate (:prompt req)])
                        {:text (str "reply:" (:prompt req))
                         :model (or (:model req) "test-model")
                         :prompt-tokens 5
                         :new-tokens 3})
                      (stop-session! [_]
                        (swap! events conj [:stop])
                        nil))
          graph-ast [:agent {:id :port-agent
                             :ins [:in]
                             :outs [:out]
                             :requires {:llm {:type :intelligence/port}}}
                     [:mealy {:id :coord
                              :init-state {}
                              :ins [:in :reply]
                              :outs [:req :out]
                              :step (fn [st port-k payload]
                                      (case port-k
                                        :in [st {:req [{:prompt payload}]}]
                                        :reply [st {:out [(:text payload)]}]))}]
                     [:conn [:agent/in :in] [:coord :in]]
                     [:conn [:coord :req] [:cap/llm :generate]]
                     [:conn [:cap/llm :reply] [:coord :reply]]
                     [:conn [:coord :out] [:agent/out :out]]]
          dev-ast [:device {:id :test-dev}
                   [:cap {:id :llm-port
                          :type :intelligence/port
                          :port port-impl
                          :model "test-model"}]]
          dev-inst (binder/compile-device dev-ast)
          bound (binder/bind-agent graph-ast dev-inst)
          executed (-> bound
                       (runtime/enqueue-input :in "hello")
                       runtime/run-graph!)]
      (is (= ["reply:hello"] (get-in executed [:outbox :out])))
      (binder/stop-device! dev-inst)
      (is (= :start (ffirst @events)))
      (is (= [:generate "hello"] (second @events)))
      (is (= [:stop] (last @events)))))

  (testing "invoke-port! uses canonical 1-arity (fn [req] ...) and fails loudly on wrong arity or bad response"
    (let [ok-fn (fn [req] {:text (str "ok:" (:prompt req))})]
      (is (= "ok:ping" (:text (port/invoke-port! ok-fn {:prompt "ping"})))))

    ;; Wrong arity (2-arity) must fail loudly — no 3->2->1 probing!
    #?(:clj
       (let [bad-arity-fn (fn [_sess _prompt] {:text "should-not-run"})]
         (is (thrown? clojure.lang.ArityException
                      (port/invoke-port! bad-arity-fn {:prompt "ping"})))))

    ;; Non-map or missing :text response must fail loudly
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                          #"Invalid intelligence response"
                          (port/normalize-response "raw-string")))
    (is (thrown-with-msg? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                          #"Invalid intelligence response"
                          (port/normalize-response {:no-text 123})))))
