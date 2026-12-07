(ns mealy.intelligence.mcp-test
  "Tests for the pure Sans-IO MCP JSON-RPC 2.0 client protocol & bounded OpenRouter tool-call loop."
  (:require #?(:clj [cheshire.core :as json])
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.intelligence.mcp :as mcp]))

(defn- encode-json [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec jsonrpc-framing-and-parse-roundtrip-test
  100
  (prop/for-all [req-id (gen/choose 1 10000)
                 tool-name gen/string-alphanumeric
                 payload-text gen/string-alphanumeric]
                (let [tname (if (seq tool-name) tool-name "bitecho_inbox")
                      init-req (mcp/initialize-request req-id)
                      init-note (mcp/initialized-notification)
                      list-req (mcp/tools-list-request (inc req-id))
                      call-req (mcp/tools-call-request (+ 2 req-id) tname {:peek true})
                      rpc-json (encode-json {:jsonrpc "2.0"
                                             :id (+ 2 req-id)
                                             :result {:content [{:type "text" :text payload-text}]
                                                      :isError false}})
                      parsed (mcp/parse-jsonrpc-response rpc-json)
                      extracted (mcp/extract-tool-result-text (:result parsed))]
                  (and (= "2.0" (:jsonrpc init-req))
                       (= "initialize" (:method init-req))
                       (= "notifications/initialized" (:method init-note))
                       (= "tools/list" (:method list-req))
                       (= "tools/call" (:method call-req))
                       (= tname (get-in call-req [:params :name]))
                       (true? (:ok? parsed))
                       (= payload-text extracted)))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec step-tool-loop-bounded-turns-and-fail-closed-test
  100
  (prop/for-all [max-turns (gen/choose 1 4)
                 toks (gen/choose 10 500)
                 answer gen/string-alphanumeric]
                (let [init-state (mcp/init-tool-loop [{:role "user" :content "send hi"}]
                                                     [{:type "function" :name "bitecho_send" :parameters {}}]
                                                     {:max-turns max-turns})
                      ;; Step 1: tool call
                      s1 (mcp/step-tool-loop init-state
                                             {:response ""
                                              :tokens toks
                                              :tool-calls [{:call-id "c1"
                                                            :name "bitecho_send"
                                                            :arguments "{\"text\":\"hi\"}"}]})
                      s1-after-out (mcp/append-tool-outputs (:state s1)
                                                            [{:call-id "c1"
                                                              :name "bitecho_send"
                                                              :output "{\"ok\":true}"}])
                      ;; Step 2: final answer
                      s2 (mcp/step-tool-loop s1-after-out
                                             {:response answer
                                              :tokens toks})
                      ;; Also verify exhaustion fails closed cleanly
                      exhausted-state (loop [st init-state
                                             n 0]
                                        (let [step (mcp/step-tool-loop
                                                    st
                                                    {:response ""
                                                     :tokens 10
                                                     :tool-calls [{:call-id (str "cx-" n)
                                                                   :name "bitecho_send"
                                                                   :arguments "{}"}]})]
                                          (if (= :call-tools (:status step))
                                            (recur (mcp/append-tool-outputs (:state step)
                                                                            [{:call-id (str "cx-" n)
                                                                              :name "bitecho_send"
                                                                              :output "{}"}])
                                                   (inc n))
                                            step)))]
                  (and (= :call-tools (:status s1))
                       (= {:text "hi"} (get-in s1 [:tool-calls 0 :args]))
                       (= :done (:status s2))
                       (= answer (:response s2))
                       (= (* 2 toks) (get-in s2 [:state :total-tokens]))
                       (= 1 (count (get-in s2 [:state :tool-calls-executed])))
                       (= :error (:status exhausted-state))
                       (true? (:exhausted? exhausted-state))))))

(deftest parse-tool-call-args-invalid-json-test
  (testing "Malformed tool-call arguments preserve error detail cleanly without crashing"
    (let [st (mcp/init-tool-loop [{:role "user" :content "test"}] [] {:max-turns 3})
          step (mcp/step-tool-loop st
                                   {:response ""
                                    :tokens 12
                                    :tool-calls [{:call-id "bad1"
                                                  :name "bitecho_inbox"
                                                  :arguments "{not valid json"}]})]
      (is (= :call-tools (:status step)))
      (is (some? (get-in step [:tool-calls 0 :parse-error]))))))
