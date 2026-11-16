(ns mealy.intelligence.adapters.hatch-test
  "Tests for the Hatch Provider Adapter.
   The Hatch adapter routes LLM completions through the local Hatch daemon
   inference Unix socket (length-prefixed JSON frames, kind \"complete\"),
   instead of a remote HTTP API."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.intelligence.adapters.hatch :as hatch]
            [mealy.intelligence.llm :as llm]))

(def response-schema
  "The JSON Schema the adapter sends with every completion request.
   Must match hatch/response-schema exactly."
  {:type "object"
   :properties {:response {:type "string"}}
   :required ["response"]
   :additionalProperties false})

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-test
  100
  (prop/for-all [socket-path gen/string-alphanumeric
                 slug gen/string-alphanumeric
                 request-id gen/string-alphanumeric
                 system-prompt gen/string-alphanumeric
                 user-prompt gen/string-alphanumeric]
                (let [messages [{:role "system" :content system-prompt}
                                {:role "user" :content user-prompt}]
                      req (hatch/build-request socket-path slug messages request-id)]
                  (and
                   (= (:socket-path req) socket-path)
                   (= (get-in req [:payload :kind]) "complete")
                   (= (get-in req [:payload :request_id]) (str "space-inference-" request-id))
                   (= (get-in req [:payload :slug]) slug)
                   (= (get-in req [:payload :system]) system-prompt)
                   (= (get-in req [:payload :prompt]) (str "user: " user-prompt))
                   (= (get-in req [:payload :json_schema]) response-schema)))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-omits-system-when-absent
  100
  (prop/for-all [socket-path gen/string-alphanumeric
                 slug gen/string-alphanumeric
                 request-id gen/string-alphanumeric
                 user-prompt gen/string-alphanumeric]
                (let [messages [{:role "user" :content user-prompt}]
                      req (hatch/build-request socket-path slug messages request-id)]
                  (and
                   (not (contains? (:payload req) :system))
                   (= (get-in req [:payload :prompt]) (str "user: " user-prompt))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-generates-request-id
  100
  (prop/for-all [socket-path gen/string-alphanumeric
                 slug gen/string-alphanumeric
                 user-prompt gen/string-alphanumeric]
                (let [messages [{:role "user" :content user-prompt}]
                      req (hatch/build-request socket-path slug messages)
                      request-id (get-in req [:payload :request_id])]
                  (and
                   (string? request-id)
                   (str/starts-with? request-id "space-inference-")))))

(deftest parse-response-test
  (testing "Successful response parsing (pre-parsed EDN body, map content)"
    (let [body {:ok true
                :result {:kind "complete"
                         :content {:response "Hello there!"}
                         :model "muse-spark"
                         :usage {:total_tokens 15}}}
          resp {:status 200 :body body}
          parsed (hatch/parse-response resp)]
      (is (= (:response parsed) "Hello there!"))
      (is (= (:tokens parsed) 15))
      (is (nil? (:error parsed)))))

  (testing "Successful response parsing (string content)"
    (let [body {:ok true
                :result {:kind "complete"
                         :content "Plain text reply."
                         :model "muse-spark"}}
          resp {:status 200 :body body}
          parsed (hatch/parse-response resp)]
      (is (= (:response parsed) "Plain text reply."))
      (is (= (:tokens parsed) 0))
      (is (nil? (:error parsed)))))

  (testing "Successful response parsing (legacy JSON string body)"
    (let [json-body "{\"ok\":true,\"result\":{\"kind\":\"complete\",\"content\":{\"response\":\"Hello there!\"},\"model\":\"muse-spark\",\"usage\":{\"total_tokens\":15}}}"
          resp {:status 200 :body json-body}
          parsed (hatch/parse-response resp)]
      (is (= (:response parsed) "Hello there!"))
      (is (= (:tokens parsed) 15))
      (is (nil? (:error parsed)))))

  (testing "Error envelope parsing (ok false)"
    (let [body {:ok false :error "unknown slug" :error_code "invalid_slug"}
          resp {:status 200 :body body}
          parsed (hatch/parse-response resp)]
      (is (= (:error parsed) true))
      (is (= (:reason parsed) "unknown slug"))
      (is (= (:backoff-ms parsed) 1000))))

  (testing "Error response parsing (non-2xx status)"
    (let [body {:ok false :error "boom"}
          resp {:status 500 :body body}
          parsed (hatch/parse-response resp)]
      (is (= (:error parsed) true))
      (is (= (:reason parsed) "boom"))
      (is (= (:backoff-ms parsed) 1000))))

  (testing "Rate-limited error gets the long backoff"
    (let [body {:ok false :error "slow down" :error_code "rate_limited"}
          resp {:status 200 :body body}
          parsed (hatch/parse-response resp)]
      (is (= (:error parsed) true))
      (is (= (:backoff-ms parsed) 60000))))

  (testing "Namespace is pure"
    (is (= #{'build-request 'parse-response}
           (set (keys (ns-publics 'mealy.intelligence.adapters.hatch)))))))

(deftest route-hatch-provider-test
  (testing "route-llm-request emits an :ipc-request action for a :hatch provider"
    (let [state {:memory {:providers {"hatch" {:provider-id "hatch"
                                               :adapter-type :hatch
                                               :socket-path "/run/hatch/sandbox/space-inference.sock"
                                               :slug "mealy"
                                               :budget 100000
                                               :rpm 60
                                               :complexity :high
                                               :status :healthy}}}}
          messages [{:role "user" :content "hello"}]
          result (llm/route-llm-request state messages :high 10 :llm-response)
          action (first (:actions result))]
      (is (= (:type action) :ipc-request))
      (is (= (:callback-event action) :llm-response))
      (is (= (get-in action [:req :socket-path]) "/run/hatch/sandbox/space-inference.sock"))
      (is (= (get-in action [:req :payload :kind]) "complete"))
      (is (= (get-in action [:req :payload :slug]) "mealy")))))
