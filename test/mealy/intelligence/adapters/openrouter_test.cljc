(ns mealy.intelligence.adapters.openrouter-test
  "Tests for the OpenRouter Responses API Adapter (`https://openrouter.ai/api/v1/responses`)."
  (:require #?(:clj [cheshire.core :as json])
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.intelligence.adapters.openrouter :as openrouter]
            [mealy.intelligence.llm :as llm]))

(defn- encode-json [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-test
  100
  (prop/for-all [api-key gen/string-alphanumeric
                 model-raw gen/string-alphanumeric
                 system-prompt gen/string-alphanumeric
                 user-prompt gen/string-alphanumeric]
                (let [messages [{:role "system" :content system-prompt}
                                {:role "user" :content user-prompt}]
                      model (if (seq model-raw) model-raw openrouter/default-model)
                      req (openrouter/build-request api-key model messages)
                      expected-body (encode-json {:model model
                                                  :input messages})]
                  (and
                   (= (:method req) :post)
                   (= (:url req) openrouter/default-url)
                   (= (get-in req [:headers "Authorization"]) (str "Bearer " api-key))
                   (= (get-in req [:headers "Content-Type"]) "application/json")
                   (= (:body req) expected-body)))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-string-input-and-opts-test
  100
  (prop/for-all [api-key gen/string-alphanumeric
                 prompt gen/string-alphanumeric
                 referer gen/string-alphanumeric
                 title gen/string-alphanumeric]
                (let [req (openrouter/build-request api-key nil prompt
                                                    {:url "https://openrouter.ai/api/v1"
                                                     :referer (when (seq referer) (str "https://" referer ".org"))
                                                     :title (when (seq title) title)})
                      expected-body (encode-json {:model openrouter/default-model
                                                  :input prompt})]
                  (and
                   (= (:method req) :post)
                   (= (:url req) "https://openrouter.ai/api/v1/responses")
                   (= (:body req) expected-body)
                   (if (seq referer)
                     (= (get-in req [:headers "HTTP-Referer"]) (str "https://" referer ".org"))
                     (not (contains? (:headers req) "HTTP-Referer")))
                   (if (seq title)
                     (= (get-in req [:headers "X-Title"]) title)
                     (not (contains? (:headers req) "X-Title")))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec parse-response-ignores-reasoning-and-sums-tokens-test
  100
  (prop/for-all [reasoning-text gen/string-alphanumeric
                 answer-text gen/string-alphanumeric
                 in-toks (gen/choose 0 50000)
                 out-toks (gen/choose 0 50000)]
                (let [total (+ in-toks out-toks)
                      resp {:status 200
                            :body {:id "gen-123"
                                   :object "response"
                                   :model openrouter/default-model
                                   :status "completed"
                                   :output [{:id "rs_1"
                                             :type "reasoning"
                                             :status "completed"
                                             :content [{:type "reasoning_text"
                                                        :text (str "REASONING:" reasoning-text)}]}
                                            {:id "msg_1"
                                             :type "message"
                                             :role "assistant"
                                             :status "completed"
                                             :content [{:type "output_text"
                                                        :text answer-text}]}]
                                   :error nil
                                   :usage {:input_tokens in-toks
                                           :output_tokens out-toks
                                           :total_tokens total}}}
                      parsed (openrouter/parse-response resp)]
                  (and
                   (= (:response parsed) answer-text)
                   (= (:tokens parsed) total)
                   (nil? (:error parsed))))))

(deftest parse-response-test
  (testing "Responses API live payload shape (pre-parsed EDN map)"
    (let [body {:id "gen-1796613494-abc"
                :object "response"
                :model "baidu/ernie-5.5-flash-preview:free"
                :status "completed"
                :output [{:id "rs_tmp"
                          :type "reasoning"
                          :status "completed"
                          :content [{:type "reasoning_text" :text "internal thought"}]}
                         {:id "msg_tmp"
                          :type "message"
                          :role "assistant"
                          :status "completed"
                          :content [{:type "output_text" :text "Hello from Bitecho."}]}]
                :error nil
                :usage {:input_tokens 43 :output_tokens 75 :total_tokens 118 :cost 0}}
          parsed (openrouter/parse-response {:status 200 :body body})]
      (is (= "Hello from Bitecho." (:response parsed)))
      (is (= 118 (:tokens parsed)))
      (is (nil? (:error parsed)))))

  (testing "Responses API JSON string body parsing (CLJ and CLJS)"
    (let [json-body (encode-json {:id "gen-1"
                                  :object "response"
                                  :status "completed"
                                  :output [{:type "message"
                                            :role "assistant"
                                            :content [{:type "output_text" :text "42"}]}]
                                  :usage {:input_tokens 10 :output_tokens 2}})
          parsed (openrouter/parse-response {:status 200 :body json-body})]
      (is (= "42" (:response parsed)))
      (is (= 12 (:tokens parsed)))
      (is (nil? (:error parsed)))))

  (testing "Chat Completions fallback payload parsing"
    (let [body {:choices [{:index 0
                           :message {:role "assistant" :content "Compat reply"}}]
                :usage {:total_tokens 15}}
          list-body {:choices [{:index 0
                                :message {:role "assistant"
                                          :content [{:type "text" :text "Compat "}
                                                    {:type "text" :text "parts"}]}}]
                     :usage {:total_tokens 18}}
          parsed (openrouter/parse-response {:status 200 :body body})
          parsed-list (openrouter/parse-response {:status 200 :body list-body})]
      (is (= "Compat reply" (:response parsed)))
      (is (= 15 (:tokens parsed)))
      (is (= "Compat parts" (:response parsed-list)))
      (is (= 18 (:tokens parsed-list)))))

  (testing "Rate-limit 429 from HTTP status or hato error envelope triggers 60000ms backoff"
    (let [body {:error {:message "Rate limit exceeded: free-models-per-min" :code 429}}
          parsed-status (openrouter/parse-response {:status 429 :body body})
          parsed-hato (openrouter/parse-response {:error true :status 429 :body body})]
      (is (true? (:error parsed-status)))
      (is (= "Rate limit exceeded: free-models-per-min" (:reason parsed-status)))
      (is (= 60000 (:backoff-ms parsed-status)))
      (is (true? (:error parsed-hato)))
      (is (= 60000 (:backoff-ms parsed-hato)))))

  (testing "400 invalid model ID returns structured adapter error"
    (let [body {:error {:message "nonexistent/invalid-model-test is not a valid model ID" :code 400}}
          parsed (openrouter/parse-response {:error true :status 400 :body body})]
      (is (true? (:error parsed)))
      (is (= "nonexistent/invalid-model-test is not a valid model ID" (:reason parsed)))
      (is (= 1000 (:backoff-ms parsed)))))

  (testing "Upstream Provider returned error (HTTP 429) surfaces metadata.raw and 60000ms backoff"
    (let [body {:error {:message "Provider returned error"
                        :code 429
                        :metadata {:raw "google/gemma-4-31b-it:free is temporarily rate-limited upstream."
                                   :provider_name "Google AI Studio"
                                   :provider_error_code "429"}}}
          parsed (openrouter/parse-response {:error true :status 429 :body body})]
      (is (true? (:error parsed)))
      (is (= "google/gemma-4-31b-it:free is temporarily rate-limited upstream." (:reason parsed)))
      (is (= 60000 (:backoff-ms parsed)))))

  (testing "Embedded 2xx response failure or network exception returns adapter error"
    (let [failed-2xx (openrouter/parse-response {:status 200
                                                 :body {:status "failed"
                                                        :error {:message "Upstream provider error"}}})
          net-err (openrouter/parse-response {:error true :reason "Connection reset"})
          nil-err (openrouter/parse-response nil)]
      (is (true? (:error failed-2xx)))
      (is (= "Upstream provider error" (:reason failed-2xx)))
      (is (= 1000 (:backoff-ms failed-2xx)))
      (is (true? (:error net-err)))
      (is (= "Connection reset" (:reason net-err)))
      (is (true? (:error nil-err))))))

#?(:clj
   (deftest namespace-purity-test
     (testing "Namespace exports only pure adapter symbols"
       (is (= #{'default-url 'default-model 'default-timeout-ms 'default-retry-policy
                'build-request 'parse-response 'retryable-failure? 'plan-retry
                'mcp-tools->openrouter-tools 'format-tool-call-output}
              (set (keys (ns-publics 'mealy.intelligence.adapters.openrouter))))))))

(deftest default-model-is-openrouter-free-test
  (testing "Canonical default-model targets active OpenRouter free router"
    (is (= "openrouter/free" openrouter/default-model))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-with-tools-and-tool-outputs-test
  100
  (prop/for-all [tool-name gen/string-alphanumeric
                 call-id gen/string-alphanumeric
                 out-val gen/string-alphanumeric]
                (let [tname (if (seq tool-name) tool-name "bitecho_inbox")
                      cid (if (seq call-id) call-id "call_1")
                      mcp-tools [{"name" tname
                                  "description" "Read inbox"
                                  "inputSchema" {"type" "object"
                                                 "properties" {"peek" {"type" "boolean"}}}}]
                      or-tools (openrouter/mcp-tools->openrouter-tools mcp-tools)
                      tool-out (openrouter/format-tool-call-output cid {:ok true :val out-val})
                      msgs [{:role "user" :content "check inbox"}
                            {:type "function_call" :call_id cid :name tname :arguments "{}"}
                            tool-out]
                      req (openrouter/build-request "sk-test" nil msgs
                                                    {:tools or-tools
                                                     :tool-choice "auto"})]
                  (and (= :post (:method req))
                       (= 1 (count or-tools))
                       (= "function" (get-in or-tools [0 :type]))
                       (= tname (get-in or-tools [0 :name]))
                       (= "function_call_output" (:type tool-out))
                       (= cid (:call_id tool-out))
                       (string? (:output tool-out))
                       (re-find #"\"tools\":" (:body req))
                       (re-find #"\"function_call_output\"" (:body req))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec parse-response-extracts-function-calls-test
  100
  (prop/for-all [call-id gen/string-alphanumeric
                 tool-name gen/string-alphanumeric
                 in-toks (gen/choose 1 1000)
                 out-toks (gen/choose 1 1000)]
                (let [cid (str "call_" call-id)
                      tname (if (seq tool-name) tool-name "bitecho_send")
                      args-json "{\"subnet_id\":\"chat/simon-nexus-axiom\",\"text\":\"hi\"}"
                      resp {:status 200
                            :body {:id "gen-fc"
                                   :object "response"
                                   :status "completed"
                                   :output [{:type "reasoning"
                                             :content [{:type "reasoning_text" :text "calling tool"}]}
                                            {:type "function_call"
                                             :call_id cid
                                             :name tname
                                             :arguments args-json}]
                                   :usage {:input_tokens in-toks
                                           :output_tokens out-toks
                                           :total_tokens (+ in-toks out-toks)}}}
                      parsed (openrouter/parse-response resp)]
                  (and (nil? (:error parsed))
                       (= (+ in-toks out-toks) (:tokens parsed))
                       (= 1 (count (:tool-calls parsed)))
                       (= cid (get-in parsed [:tool-calls 0 :call-id]))
                       (= tname (get-in parsed [:tool-calls 0 :name]))
                       (= args-json (get-in parsed [:tool-calls 0 :arguments]))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-clamps-retry-policy-and-timeout-test
  100
  (prop/for-all [api-key gen/string-alphanumeric
                 raw-retries (gen/choose -5 500)
                 base-ms (gen/choose 10 2000)
                 max-ms (gen/choose 100 15000)]
                (let [req (openrouter/build-request api-key nil "ping"
                                                    {:timeout-ms 15000
                                                     :retry-policy {:max-retries raw-retries
                                                                    :base-backoff-ms base-ms
                                                                    :max-backoff-ms max-ms}})
                      rp (:retry-policy req)
                      safe-non-numeric (openrouter/build-request api-key nil "ping"
                                                                 {:retry-policy {:max-retries "bad"
                                                                                 :base-backoff-ms :bad
                                                                                 :max-backoff-ms "bad"}})]
                  (and (= 15000 (:timeout req))
                       (<= 0 (:max-retries rp) 5)
                       (>= (:max-backoff-ms rp) (:base-backoff-ms rp))
                       (= openrouter/default-retry-policy (:retry-policy safe-non-numeric))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec retryable-failure-classification-test
  100
  (prop/for-all [retry-status (gen/elements [408 429 500 502 503 504])
                 fatal-status (gen/elements [400 401 403 404 422])
                 fatal-reason (gen/elements ["UnknownHostException: bad.invalid"
                                             "SSLHandshakeException: certificate verify failed"
                                             "PKIX path building failed"
                                             "MalformedURLException: no protocol"])]
                (and (true? (openrouter/retryable-failure? {:error true :status retry-status}))
                     (true? (openrouter/retryable-failure? {:status retry-status :body {:error {:message "busy"}}}))
                     (true? (openrouter/retryable-failure? {:error true :timed-out? true :reason "Request timed out"}))
                     (true? (openrouter/retryable-failure? {:error true :reason "Connection reset"}))
                     (false? (openrouter/retryable-failure? {:error true :status fatal-status :body {:error {:message "bad request"}}}))
                     (false? (openrouter/retryable-failure? {:status fatal-status :body {:error {:message "invalid key"}}}))
                     (false? (openrouter/retryable-failure? {:error true :reason fatal-reason})))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec plan-retry-bounded-backoff-and-fail-closed-test
  100
  (prop/for-all [max-retries (gen/choose 0 5)
                 base-ms (gen/choose 10 1000)
                 max-ms (gen/choose 500 10000)
                 retry-after (gen/choose 0 20)]
                (let [policy {:max-retries max-retries
                              :base-backoff-ms base-ms
                              :max-backoff-ms (max base-ms max-ms)}
                      transient-err {:error true
                                     :status 429
                                     :headers {"retry-after" (str retry-after)}
                                     :body {:error {:message "Provider returned error"
                                                    :code 429
                                                    :metadata {:raw "upstream rate-limit"}}}}
                      fatal-err {:error true :status 400 :body {:error {:message "bad model"}}}
                      plans (mapv #(openrouter/plan-retry policy % transient-err)
                                  (range (inc max-retries)))
                      exhausted (last plans)
                      fatal-plan (openrouter/plan-retry policy 0 fatal-err)]
                  (and
                   ;; All attempts < max-retries schedule bounded retries
                   (every? (fn [p]
                             (and (true? (:retry? p))
                                  (<= 0 (:delay-ms p) (:max-backoff-ms policy))))
                           (butlast plans))
                   ;; Attempt == max-retries fails closed
                   (false? (:retry? exhausted))
                   (true? (:exhausted? exhausted))
                   (true? (get-in exhausted [:parsed :error]))
                   (= 60000 (get-in exhausted [:parsed :backoff-ms]))
                   ;; Fatal 4xx fails closed immediately on attempt 0
                   (false? (:retry? fatal-plan))
                   (false? (:exhausted? fatal-plan))
                   (true? (get-in fatal-plan [:parsed :error]))))))

(deftest route-and-parse-openrouter-provider-test
  (testing "route-llm-request emits :http-request for :openrouter and parse-llm-response decodes output"
    (let [state {:memory {:providers {"openrouter-free" {:provider-id "openrouter-free"
                                                         :adapter-type :openrouter
                                                         :api-key "sk-or-test-key"
                                                         :model "baidu/ernie-5.5-flash-preview:free"
                                                         :referer "https://bitecho.org"
                                                         :title "Mealy"
                                                         :budget 100000
                                                         :rpm 20
                                                         :complexity :high
                                                         :status :healthy}}}}
          messages [{:role "user" :content "What is the meaning of life?"}]
          result (llm/route-llm-request state messages :high 50 :llm-response)
          action (first (:actions result))
          routed-state (:state result)
          parsed (llm/parse-llm-response routed-state
                                         {:status 200
                                          :body {:status "completed"
                                                 :output [{:type "message"
                                                           :role "assistant"
                                                           :content [{:type "output_text"
                                                                      :text "42"}]}]
                                                 :usage {:input_tokens 10
                                                         :output_tokens 5
                                                         :total_tokens 15}}})]
      (is (= :http-request (:type action)))
      (is (= :llm-response (:callback-event action)))
      (is (= "https://openrouter.ai/api/v1/responses" (get-in action [:req :url])))
      (is (= "Bearer sk-or-test-key" (get-in action [:req :headers "Authorization"])))
      (is (= "https://bitecho.org" (get-in action [:req :headers "HTTP-Referer"])))
      (is (= "Mealy" (get-in action [:req :headers "X-Title"])))
      (is (= "42" (:response parsed)))
      (is (= 15 (:tokens parsed))))))
