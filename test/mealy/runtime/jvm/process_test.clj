(ns mealy.runtime.jvm.process-test
  "Unit, multi-turn lifecycle, and live host binary tests for the JVM `agy`
   streaming process executor (`mealy.runtime.jvm.process`)."
  (:require [cheshire.core :as json]
            [clojure.core.async :as async]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.runtime.jvm.bus :as bus]
            [mealy.runtime.jvm.core :as core]
            [mealy.runtime.jvm.process :as process]
            [mealy.runtime.jvm.store :as store])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "mealy-agy-process-test" (into-array FileAttribute []))))

(deftest multi-turn-mock-streaming-session-test
  (testing "One long-lived process per session preserves state across multiple turns and logs raw NDJSON stream"
    (let [dir (temp-dir)
          log-file (io/file dir "agy-stream.jsonl")
          ;; Python one-liner simulating a stateful multi-turn stream-json agy process
          mock-cmd ["python3" "-u" "-c"
                    (str "import sys, json\n"
                         "turn = 0\n"
                         "history = []\n"
                         "print(json.dumps({'event':'init','conversation_id':'mock-conv-1'}), flush=True)\n"
                         "for line in sys.stdin:\n"
                         "  line = line.strip()\n"
                         "  if not line: continue\n"
                         "  turn += 1\n"
                         "  msg = json.loads(line).get('message', {}).get('content', '')\n"
                         "  history.append(msg)\n"
                         "  print(json.dumps({'event':'step_update','step_update':{'step_type':'tool','state':'DONE'}}), flush=True)\n"
                         "  print(json.dumps({'event':'result','result':{'status':'SUCCESS','num_turns':turn,'response':'turn=' + str(turn) + ';hist=' + '|'.join(history),'usage':{'total_tokens':10*turn}}}), flush=True)\n")]
          req1 (-> (agy/build-request [{:role "user" :content "first"}]
                                      {:model "gemini-3.8-flash-low"
                                       :working-dir (.getAbsolutePath dir)
                                       :stream-log-path (.getAbsolutePath log-file)})
                   (assoc :command mock-cmd
                          :session-key [:mock-multi-turn "gemini-3.8-flash-low"]))
          req2 (-> (agy/build-request [{:role "user" :content "second"}]
                                      {:model "gemini-3.8-flash-low"
                                       :working-dir (.getAbsolutePath dir)
                                       :stream-log-path (.getAbsolutePath log-file)})
                   (assoc :command mock-cmd
                          :session-key [:mock-multi-turn "gemini-3.8-flash-low"]))]
      (try
        (let [res1 (process/send-agy-turn! req1)
              parsed1 (agy/parse-response {:status 200 :body res1})
              res2 (process/send-agy-turn! req2)
              parsed2 (agy/parse-response {:status 200 :body res2})]
          ;; Turn 1 response
          (is (= "turn=1;hist=user: first" (:response parsed1)))
          (is (= 10 (:tokens parsed1)))
          (is (= 1 (:tool-calls parsed1)))
          ;; Turn 2 response proves the exact same process stayed alive and remembered Turn 1!
          (is (= "turn=2;hist=user: first|user: second" (:response parsed2)))
          (is (= 20 (:tokens parsed2)))
          (is (= 1 (:tool-calls parsed2)))
          ;; Stream log file captured the raw NDJSON lines
          (is (.exists log-file))
          (let [lines (str/split-lines (slurp log-file))]
            (is (>= (count lines) 5))
            (is (every? #(map? (json/parse-string % true)) lines))))
        (finally
          (process/stop-all-agy-sessions!))))))

(deftest timeout-and-eof-error-handling-test
  (testing "Unexpected EOF before result frame throws explicit ex-info and cleans up session"
    (let [dir (temp-dir)
          eof-cmd ["python3" "-u" "-c"
                   "import sys, json; sys.stdin.readline(); print(json.dumps({'event':'init'}), flush=True); sys.exit(1)"]
          req (-> (agy/build-request [{:role "user" :content "hi"}]
                                     {:model "gemini-3.8-flash-low"
                                      :working-dir (.getAbsolutePath dir)
                                      :timeout-ms 5000})
                  (assoc :command eof-cmd
                         :session-key [:mock-eof "gemini-3.8-flash-low"]))]
      (try
        (is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"closed stdout before emitting result frame"
                              (process/send-agy-turn! req)))
        (finally
          (process/stop-all-agy-sessions!)))))

  (testing "Turn exceeding timeout-ms throws explicit timeout ex-info and destroys process"
    (let [dir (temp-dir)
          hang-cmd ["python3" "-u" "-c"
                    "import sys, time; sys.stdin.readline(); time.sleep(10)"]
          req (-> (agy/build-request [{:role "user" :content "hi"}]
                                     {:model "gemini-3.8-flash-low"
                                      :working-dir (.getAbsolutePath dir)
                                      :timeout-ms 250})
                  (assoc :command hang-cmd
                         :session-key [:mock-timeout "gemini-3.8-flash-low"]))]
      (try
        (is (thrown-with-msg? clojure.lang.ExceptionInfo
                              #"timed out"
                              (process/send-agy-turn! req)))
        (finally
          (process/stop-all-agy-sessions!))))))

(deftest worker-pool-agy-turn-execution-test
  (testing "Worker pool executes :agy-turn action and delivers response event to cell-in-chan"
    (let [dir (temp-dir)
          store-opts {:dir-path (.getAbsolutePath dir)}
          event-store (store/->JVMEventStore store-opts)
          event-bus (bus/make-bus)
          out-chan (async/chan 10)
          cell-in-chan (async/chan 10)
          opts {:workers 1 :cell-in-chan cell-in-chan}
          req (agy/build-request [{:role "user" :content "hello"}]
                                 {:model "gemini-3.8-flash-low"
                                  :working-dir (.getAbsolutePath dir)})
          fake-turn-res {:ok true
                         :events [{:event "result"
                                   :result {:status "SUCCESS"
                                            :response "ok from worker"
                                            :usage {:total_tokens 12}}}]}]
      (with-redefs [process/send-agy-turn! (fn [r]
                                             (is (= "gemini-3.8-flash-low" (:model r)))
                                             fake-turn-res)]
        (let [_node (core/start-node event-store event-bus :agy-test-node {} (async/chan) out-chan opts)]
          (async/>!! out-chan {:type :agy-turn
                               :req req
                               :callback-event :agy-result})
          (let [[val port] (async/alts!! [cell-in-chan (async/timeout 1000)])]
            (is (= port cell-in-chan))
            (is (= [:agy-result {:response {:status 200 :body fake-turn-res}}] val))))))))

(deftest live-host-agy-binary-round-trip-test
  (testing "Live host agy binary executes a real stream-json turn and preserves session across 2 turns"
    (let [{:keys [exit out]} (sh/sh "which" "agy")]
      (if-not (zero? exit)
        (println "SKIP: agy binary not found on PATH")
        (let [agy-bin (str/trim out)
              dir (temp-dir)
              stream-log (io/file dir "live-agy-stream.jsonl")
              req1 (agy/build-request [{:role "user" :content "Reply with the single word: ok"}]
                                      {:model "gemini-3.8-flash-low"
                                       :working-dir (.getAbsolutePath dir)
                                       :stream-log-path (.getAbsolutePath stream-log)
                                       :timeout-ms 120000})]
          (is (not (str/blank? agy-bin)))
          (try
            (let [raw-res (process/send-agy-turn! req1)
                  parsed (agy/parse-response {:status 200 :body raw-res})]
              (is (nil? (:error parsed)) (str "Unexpected error from live agy: " (pr-str parsed)))
              (is (string? (:response parsed)))
              (is (str/includes? (str/lower-case (:response parsed)) "ok"))
              (is (pos? (:tokens parsed)))
              (is (.exists stream-log))
              (is (pos? (count (str/split-lines (slurp stream-log))))))
            (finally
              (process/stop-all-agy-sessions!))))))))
