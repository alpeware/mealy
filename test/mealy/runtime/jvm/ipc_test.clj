(ns mealy.runtime.jvm.ipc-test
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.runtime.jvm.bus :as bus]
            [mealy.runtime.jvm.core :as core]
            [mealy.runtime.jvm.ipc :as ipc]
            [mealy.runtime.jvm.store :as store])
  (:import [java.io ByteArrayOutputStream]
           [java.net StandardProtocolFamily UnixDomainSocketAddress]
           [java.nio ByteBuffer]
           [java.nio.channels ServerSocketChannel]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (let [dir (Files/createTempDirectory "mealy-ipc-test" (into-array FileAttribute []))]
    (.toFile dir)))

(def complete-payload
  "A representative Hatch complete-request payload."
  {:kind "complete"
   :request_id "space-inference-test-1"
   :slug "mealy"
   :prompt "user: hello"
   :system "Be concise."
   :json_schema {:type "object"
                 :properties {:response {:type "string"}}
                 :required ["response"]
                 :additionalProperties false}})

(deftest encode-decode-round-trip-test
  (testing "encode-frame then decode-frame returns the original payload"
    (is (= complete-payload (ipc/decode-frame (ipc/encode-frame complete-payload))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec encode-decode-round-trip-generative
  100
  (prop/for-all [m (gen/map gen/keyword
                            (gen/one-of [gen/string-alphanumeric
                                         gen/small-integer
                                         gen/boolean])
                            {:max-elements 8})]
                (= m (ipc/decode-frame (ipc/encode-frame m)))))

(deftest decode-frame-rejects-bad-frames-test
  (testing "truncated frame (fewer than 4 bytes) is rejected"
    (is (thrown? clojure.lang.ExceptionInfo
                 (ipc/decode-frame (byte-array [0 0])))))
  (testing "oversized length prefix is rejected"
    (let [buf (ByteBuffer/allocate 4)]
      (.putInt buf (inc ipc/max-frame-bytes))
      (is (thrown? clojure.lang.ExceptionInfo
                   (ipc/decode-frame (.array buf))))))
  (testing "declared length longer than the bytes present is rejected"
    (let [buf (ByteBuffer/allocate 6)]
      (.putInt buf 100)
      (.put buf (byte-array [1 2]))
      (is (thrown? clojure.lang.ExceptionInfo
                   (ipc/decode-frame (.array buf)))))))

(deftest intercept-ipc-request-test
  (testing "worker pool executes :ipc-request and delivers the decoded envelope"
    (let [dir (temp-dir)
          store-opts {:dir-path (.getAbsolutePath dir)}
          event-store (store/->JVMEventStore store-opts)
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          opts {:workers 1 :cell-in-chan cell-in-chan}
          envelope {:ok true
                    :result {:kind "complete"
                             :content {:response "hi"}
                             :model "test-model"}}]
      (with-redefs [ipc/send-ipc-request! (fn [socket-path payload timeout-ms]
                                            (is (= "/tmp/fake.sock" socket-path))
                                            (is (= complete-payload payload))
                                            (is (= 120000 timeout-ms))
                                            envelope)]
        (let [_node (core/start-node event-store event-bus :test-node {} (async/chan) out-chan opts)]
          (async/>!! out-chan {:type :ipc-request
                               :req {:socket-path "/tmp/fake.sock"
                                     :payload complete-payload}
                               :callback-event :ipc-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 1000)])]
            (is (= port cell-in-chan))
            (is (= [:ipc-result {:response {:status 200 :body envelope}}] val)))))))

  (testing "worker pool delivers :ipc-request failures as error events"
    (let [dir (temp-dir)
          store-opts {:dir-path (.getAbsolutePath dir)}
          event-store (store/->JVMEventStore store-opts)
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          opts {:workers 1 :cell-in-chan cell-in-chan}]
      (with-redefs [ipc/send-ipc-request! (fn [_socket-path _payload _timeout-ms]
                                            (throw (ex-info "boom" {})))]
        (let [_node (core/start-node event-store event-bus :test-node-2 {} (async/chan) out-chan opts)]
          (async/>!! out-chan {:type :ipc-request
                               :req {:socket-path "/tmp/fake.sock"
                                     :payload complete-payload}
                               :callback-event :ipc-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 1000)])]
            (is (= port cell-in-chan))
            (is (= :ipc-result (first val)))
            (is (true? (get-in val [1 :error])))
            (is (= "boom" (get-in val [1 :reason])))))))))

(deftest live-unix-socket-round-trip-test
  (testing "send-ipc-request! round-trips a frame over a real Unix socket"
    (let [dir (temp-dir)
          sock-path (.toString (.resolve (.toPath dir) "test.sock"))
          addr (UnixDomainSocketAddress/of sock-path)
          server (ServerSocketChannel/open StandardProtocolFamily/UNIX)
          _ (.bind server addr)
          captured-req (atom nil)
          envelope {:ok true
                    :result {:kind "complete"
                             :content {:response "hello back"}
                             :model "test-model"}}
          server-fut (future
                       (let [conn (.accept server)
                             ;; Read exactly one frame: the daemon decodes the
                             ;; frame as soon as it arrives and does NOT wait
                             ;; for EOF, so neither does this server.
                             out (ByteArrayOutputStream.)
                             buf (ByteBuffer/allocate 8192)
                             frame-bytes (loop []
                                           (let [n (.read conn buf)]
                                             (cond
                                               ;; EOF: return what we have;
                                               ;; decode-frame will reject
                                               ;; a truncated frame.
                                               (neg? n) (.toByteArray out)
                                               (pos? n) (do (.write out (.array buf) 0 n)
                                                            (.clear buf)
                                                            (let [bs (.toByteArray out)]
                                                              (if (and (>= (alength bs) 4)
                                                                       (>= (- (alength bs) 4)
                                                                           (.getInt (ByteBuffer/wrap bs 0 4))))
                                                                bs
                                                                (recur))))
                                               :else (recur))))]
                         (try
                           (reset! captured-req (ipc/decode-frame frame-bytes))
                           (let [frame (ipc/encode-frame envelope)
                                 wbuf (ByteBuffer/wrap frame)]
                             (while (.hasRemaining wbuf)
                               (.write conn wbuf)))
                           (finally
                             (try (.close conn) (catch Exception _ nil))))))]
      (try
        (let [resp (ipc/send-ipc-request! sock-path complete-payload 5000)]
          (is (= envelope resp))
          (is (= complete-payload @captured-req)))
        (finally
          (try (.close server) (catch Exception _ nil))
          (deref server-fut 2000 nil))))))
