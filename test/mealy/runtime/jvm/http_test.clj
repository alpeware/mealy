(ns mealy.runtime.jvm.http-test
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hato.client :as hc]
            [mealy.runtime.jvm.bus :as bus]
            [mealy.runtime.jvm.core :as core]
            [mealy.runtime.jvm.store :as store]))

(defn- temp-dir []
  (let [dir (java.nio.file.Files/createTempDirectory "mealy-http-test" (into-array java.nio.file.attribute.FileAttribute []))]
    (.toFile dir)))

(deftest intercept-http-request-test
  (testing "worker pool intercepts :http-request and auto-parses JSON body"
    (let [dir (temp-dir)
          store-opts {:dir-path (.getAbsolutePath dir)}
          event-store (store/->JVMEventStore store-opts)
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          opts {:workers 1 :cell-in-chan cell-in-chan}]
      (with-redefs [hc/request (fn [req]
                                 (is (= "http://example.com" (:url req)))
                                 ;; Return a completed CompletableFuture with JSON content-type
                                 (java.util.concurrent.CompletableFuture/completedFuture
                                  {:status 200
                                   :headers {"content-type" "application/json; charset=utf-8"}
                                   :body "{\"result\":\"ok\",\"count\":42}"}))]
        (let [_node (core/start-node event-store event-bus :test-node {} (async/chan) out-chan opts)]
          (async/>!! out-chan {:type :http-request
                               :req {:url "http://example.com" :method :get}
                               :callback-event :http-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 1000)])]
            (is (= port cell-in-chan))
            ;; Body should be auto-parsed from JSON string into EDN map
            (is (= [:http-result {:response {:status 200 :body {:result "ok" :count 42}}}] val)))))))

  (testing "worker pool passes non-JSON body through as-is"
    (let [dir (temp-dir)
          store-opts {:dir-path (.getAbsolutePath dir)}
          event-store (store/->JVMEventStore store-opts)
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          opts {:workers 1 :cell-in-chan cell-in-chan}]
      (with-redefs [hc/request (fn [req]
                                 (is (= "http://example.com/text" (:url req)))
                                 (java.util.concurrent.CompletableFuture/completedFuture
                                  {:status 200
                                   :headers {"content-type" "text/plain"}
                                   :body "hello world"}))]
        (let [_node (core/start-node event-store event-bus :test-node-2 {} (async/chan) out-chan opts)]
          (async/>!! out-chan {:type :http-request
                               :req {:url "http://example.com/text" :method :get}
                               :callback-event :text-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 1000)])]
            (is (= port cell-in-chan))
            ;; Non-JSON body should pass through as raw string
            (is (= [:text-result {:response {:status 200 :body "hello world"}}] val)))))))

  (testing "bounded retry succeeds after transient 429 and 503 when :retry-policy is present"
    (let [dir (temp-dir)
          event-store (store/->JVMEventStore {:dir-path (.getAbsolutePath dir)})
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          attempts (atom 0)]
      (with-redefs [hc/request (fn [req]
                                 (is (nil? (:retry-policy req)))
                                 (let [n (swap! attempts inc)]
                                   (case n
                                     1 (java.util.concurrent.CompletableFuture/failedFuture
                                        (ex-info "Rate limited" {:status 429
                                                                 :headers {"content-type" "application/json"}
                                                                 :body "{\"error\":{\"message\":\"rate limited\",\"code\":429}}"}))
                                     2 (java.util.concurrent.CompletableFuture/failedFuture
                                        (ex-info "Upstream unavailable" {:status 503
                                                                         :headers {"content-type" "text/plain"}
                                                                         :body "Service Unavailable"}))
                                     (java.util.concurrent.CompletableFuture/completedFuture
                                      {:status 200
                                       :headers {"content-type" "application/json"}
                                       :body "{\"status\":\"completed\",\"output\":[{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"ok\"}]}]}"}))))]
        (let [_node (core/start-node event-store event-bus :retry-ok-node {} (async/chan) out-chan {:workers 1 :cell-in-chan cell-in-chan})]
          (async/>!! out-chan {:type :http-request
                               :req {:url "https://openrouter.ai/api/v1/responses"
                                     :method :post
                                     :retry-policy {:max-retries 2 :base-backoff-ms 5 :max-backoff-ms 20}}
                               :callback-event :or-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 3000)])]
            (is (= port cell-in-chan))
            (is (= 3 @attempts))
            (is (= :or-result (first val)))
            (is (= 200 (get-in val [1 :response :status]))))))))

  (testing "repeated 429/timeout fails closed after max-retries without unbounded spinning"
    (let [dir (temp-dir)
          event-store (store/->JVMEventStore {:dir-path (.getAbsolutePath dir)})
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          attempts (atom 0)]
      (with-redefs [hc/request (fn [_]
                                 (swap! attempts inc)
                                 (java.util.concurrent.CompletableFuture/failedFuture
                                  (java.net.SocketTimeoutException. "Read timed out")))]
        (let [_node (core/start-node event-store event-bus :retry-exhaust-node {} (async/chan) out-chan {:workers 1 :cell-in-chan cell-in-chan})]
          (async/>!! out-chan {:type :http-request
                               :req {:url "https://openrouter.ai/api/v1/responses"
                                     :method :post
                                     :retry-policy {:max-retries 2 :base-backoff-ms 5 :max-backoff-ms 20}}
                               :callback-event :or-exhaust})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 3000)])]
            (is (= port cell-in-chan))
            (is (= 3 @attempts))
            (is (= :or-exhaust (first val)))
            (is (true? (get-in val [1 :error])))
            (is (true? (get-in val [1 :exhausted?]))))))))

  (testing "fatal 400 error never retries and fails closed on attempt 1"
    (let [dir (temp-dir)
          event-store (store/->JVMEventStore {:dir-path (.getAbsolutePath dir)})
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          attempts (atom 0)]
      (with-redefs [hc/request (fn [_]
                                 (swap! attempts inc)
                                 (java.util.concurrent.CompletableFuture/failedFuture
                                  (ex-info "Bad request" {:status 400
                                                          :headers {"content-type" "application/json"}
                                                          :body "{\"error\":{\"message\":\"bad model\",\"code\":400}}"})))]
        (let [_node (core/start-node event-store event-bus :retry-fatal-node {} (async/chan) out-chan {:workers 1 :cell-in-chan cell-in-chan})]
          (async/>!! out-chan {:type :http-request
                               :req {:url "https://openrouter.ai/api/v1/responses"
                                     :method :post
                                     :retry-policy {:max-retries 2 :base-backoff-ms 5 :max-backoff-ms 20}}
                               :callback-event :or-fatal})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 3000)])]
            (is (= port cell-in-chan))
            (is (= 1 @attempts))
            (is (= :or-fatal (first val)))
            (is (true? (get-in val [1 :error])))
            (is (= 400 (get-in val [1 :status])))))))

    (testing "malformed non-numeric or non-positive :timeout falls back cleanly without ClassCastException (L3)"
      (is (= 30000 (core/sanitize-timeout-ms "not-a-number" 30000)))
      (is (= 30000 (core/sanitize-timeout-ms nil 30000)))
      (is (= 30000 (core/sanitize-timeout-ms -10 30000)))
      (is (= 30000 (core/sanitize-timeout-ms 0 30000)))
      (is (= 42 (core/sanitize-timeout-ms 42.9 30000)))
      (let [dir (temp-dir)
            event-store (store/->JVMEventStore {:dir-path (.getAbsolutePath dir)})
            event-bus (bus/make-bus)
            out-chan (async/chan 10)
            cell-in-chan (async/chan 10)]
        (with-redefs [hc/request (fn [req]
                                   (is (number? (:timeout req)))
                                   (is (pos? (:timeout req)))
                                   (java.util.concurrent.CompletableFuture/completedFuture
                                    {:status 200
                                     :headers {"content-type" "text/plain"}
                                     :body "ok"}))]
          (let [_node (core/start-node event-store event-bus :bad-timeout-node {} (async/chan) out-chan {:workers 1 :cell-in-chan cell-in-chan})]
            (async/>!! out-chan {:type :http-request
                                 :req {:url "https://example.com" :method :get :timeout "30000"}
                                 :callback-event :bad-timeout-ok})
            (let [[val port] (async/alts!! [cell-in-chan (async/timeout 2000)])]
              (is (= port cell-in-chan))
              (is (= [:bad-timeout-ok {:response {:status 200 :body "ok"}}] val)))))))

    (testing "shared execute-http-async helper executes bounded async retries with shared timeout defaults (L2)"
      (let [attempts (atom 0)]
        (with-redefs [hc/request (fn [req]
                                   (swap! attempts inc)
                                   (is (= 30000 (:timeout req)))
                                   (if (= 1 @attempts)
                                     (java.util.concurrent.CompletableFuture/failedFuture
                                      (java.net.SocketTimeoutException. "transient"))
                                     (java.util.concurrent.CompletableFuture/completedFuture
                                      {:status 200
                                       :headers {"content-type" "application/json"}
                                       :body "{\"ok\":true}"})))]
          (let [res (.get (core/execute-http-async
                           {:url "https://openrouter.ai/api/v1/responses"
                            :method :post
                            :retry-policy {:max-retries 1 :base-backoff-ms 5 :max-backoff-ms 20}})
                          3 java.util.concurrent.TimeUnit/SECONDS)]
            (is (= 2 @attempts))
            (is (true? (:ok? res)))
            (is (= {:ok true} (:body res)))))))

    (testing "non-2xx with :throw-exceptions? false fails closed via execute-http-async and :http-request (N-L1)"
      (let [res (.get (with-redefs [hc/request (fn [_]
                                                 (java.util.concurrent.CompletableFuture/completedFuture
                                                  {:status 404
                                                   :headers {"content-type" "application/json"}
                                                   :body "{\"error\":\"not-found\"}"}))]
                        (core/execute-http-async
                         {:url "https://example.com/missing"
                          :method :get
                          :throw-exceptions? false}))
                      3 java.util.concurrent.TimeUnit/SECONDS)]
        (is (false? (:ok? res)))
        (is (false? (:exhausted? res)))
        (is (= {:error true
                :status 404
                :headers {"content-type" "application/json"}
                :body {:error "not-found"}}
               (:failure res))))
      (let [dir (temp-dir)
            event-store (store/->JVMEventStore {:dir-path (.getAbsolutePath dir)})
            event-bus (bus/make-bus)
            out-chan (async/chan 10)
            cell-in-chan (async/chan 10)]
        (with-redefs [hc/request (fn [_]
                                   (java.util.concurrent.CompletableFuture/completedFuture
                                    {:status 404
                                     :headers {"content-type" "application/json"}
                                     :body "{\"error\":\"missing\"}"}))]
          (let [_node (core/start-node event-store event-bus :non2xx-fail-closed-node {} (async/chan) out-chan {:workers 1 :cell-in-chan cell-in-chan})]
            (async/>!! out-chan {:type :http-request
                                 :req {:url "https://example.com/missing"
                                       :method :get
                                       :throw-exceptions? false}
                                 :callback-event :non2xx-res})
            (let [[val port] (async/alts!! [cell-in-chan (async/timeout 2000)])]
              (is (= port cell-in-chan))
              (is (= [:non2xx-res {:error true :status 404 :body {:error "missing"}}] val)))))))

    (testing "400 with :retry-policy fails closed in 1 attempt without retrying (N-L1)"
      (let [attempts (atom 0)
            res (.get (with-redefs [hc/request (fn [_]
                                                 (swap! attempts inc)
                                                 (java.util.concurrent.CompletableFuture/completedFuture
                                                  {:status 400
                                                   :headers {"content-type" "application/json"}
                                                   :body "{\"error\":{\"message\":\"bad\"}}"}))]
                        (core/execute-http-async
                         {:url "https://openrouter.ai/api/v1/responses"
                          :method :post
                          :retry-policy {:max-retries 2 :base-backoff-ms 5 :max-backoff-ms 20}}))
                      3 java.util.concurrent.TimeUnit/SECONDS)]
        (is (= 1 @attempts))
        (is (false? (:ok? res)))
        (is (false? (:exhausted? res)))
        (is (= 400 (get-in res [:failure :status])))))))
