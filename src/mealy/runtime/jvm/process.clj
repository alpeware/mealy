(ns mealy.runtime.jvm.process
  "Long-lived headless `agy --input-format stream-json --output-format stream-json`
   process session manager for the `:agy-turn` action executor.
   Modeled directly on Bitecho's `dev/bitecho/experiments/runner.clj`
   (`start-node-agy-session!`, `run-node-agy-turn!`, `stop-node-agy-session!`).

   Maintains one long-lived `agy` child process per session key (`[working-dir model]`
   or explicit `:session-key`), preserving conversation state across turns while
   streaming raw NDJSON events to a background reader queue and optional `.jsonl`
   audit log."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.sandbox.policy :as policy])
  (:import [java.io BufferedReader BufferedWriter File InputStreamReader OutputStreamWriter]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]
           [java.util.concurrent.locks ReentrantLock]))

(defonce ^:private active-sessions (atom {}))
(def ^:private log-write-lock (Object.))

(defn- append-line-safe!
  [^File f ^String line]
  (locking log-write-lock
    (when-let [parent (.getParentFile f)]
      (.mkdirs parent))
    (spit f (str line "\n") :append true)))

(defn build-agy-command
  "Constructs the command vector to launch a headless streaming `agy` session."
  [model]
  ["agy"
   "--input-format" "stream-json"
   "--output-format" "stream-json"
   "--model" (str (or model agy/default-model))
   "--dangerously-skip-permissions"])

(defn session-key-for
  "Computes the 1:1 session key for `req` (MEALY-BIP-002 M2):
   - Uses explicit `:session-key` if provided (escape hatch preserved).
   - Otherwise `[(:seat-id req) working-dir model]`, guaranteeing strict 1:1 process
     isolation per digital twin seat (and `[nil working-dir model]` for generic callers)."
  [req]
  (or (:session-key req)
      [(:seat-id req)
       (str (or (:working-dir req) "."))
       (str (or (:model req) agy/default-model))]))

(defn- destroy-session-map!
  [sess]
  (when sess
    (try
      (when-let [^BufferedWriter w (:stdin-writer sess)]
        (.close w))
      (catch Exception _ nil))
    (try
      (when-let [^Process p (:process sess)]
        (when (.isAlive p)
          (.destroy p)
          (when-not (.waitFor p 1500 TimeUnit/MILLISECONDS)
            (.destroyForcibly p))))
      (catch Exception _ nil)))
  nil)

(defn stop-agy-session!
  "Cleanly closes stdin and terminates the long-lived `agy` process for `req-or-key`
   (waiting up to 1500 ms before `destroyForcibly`)."
  [req-or-key]
  (let [k (if (and (map? req-or-key)
                   (or (contains? req-or-key :seat-id)
                       (contains? req-or-key :working-dir)
                       (contains? req-or-key :model)
                       (contains? req-or-key :session-key)))
            (session-key-for req-or-key)
            req-or-key)
        sess (get @active-sessions k)]
    (swap! active-sessions dissoc k)
    (destroy-session-map! sess)))

(defn stop-all-agy-sessions!
  "Stops all active long-lived `agy` sessions."
  []
  (let [all @active-sessions]
    (reset! active-sessions {})
    (doseq [[_ sess] all]
      (destroy-session-map! sess))
    nil))

(defn start-agy-session!
  "Starts (or returns the already-alive) long-lived streaming `agy` process for `req`."
  [req]
  (let [s-key (session-key-for req)
        existing (get @active-sessions s-key)]
    (if (and existing (.isAlive ^Process (:process existing)))
      existing
      (do
        (when existing
          (destroy-session-map! existing))
        (let [model (str (or (:model req) agy/default-model))
              working-dir (io/file (str (or (:working-dir req) ".")))
              _ (.mkdirs working-dir)
              inner-cmd (mapv str (or (:command req) (build-agy-command model)))
              cmd-vec (if (and (:use-bwrap? req) (:exp-ctx req) (:node-ctx req))
                        (policy/build-bwrap-command (:exp-ctx req) (:node-ctx req) inner-cmd)
                        inner-cmd)
              pb (ProcessBuilder. ^java.util.List cmd-vec)
              _ (.directory pb working-dir)
              stream-log-file (when-let [p (:stream-log-path req)]
                                (io/file (str p)))
              proc (.start pb)
              stdin-writer (BufferedWriter.
                            (OutputStreamWriter. (.getOutputStream proc) StandardCharsets/UTF_8))
              stdout-reader (BufferedReader.
                             (InputStreamReader. (.getInputStream proc) StandardCharsets/UTF_8))
              queue (LinkedBlockingQueue.)
              reader-thread (Thread.
                             (fn []
                               (try
                                 (loop []
                                   (when-let [line (.readLine stdout-reader)]
                                     (let [trimmed (str/trim line)]
                                       (when-not (str/blank? trimmed)
                                         (when stream-log-file
                                           (append-line-safe! stream-log-file trimmed))
                                         (.put queue {:type :line :line trimmed})))
                                     (recur)))
                                 (catch Exception _ nil)
                                 (finally
                                   (.put queue {:type :eof}))))
                             (str "mealy-agy-stream-" (hash s-key)))]
          (.setDaemon reader-thread true)
          (.start reader-thread)
          (let [sess {:session-key s-key
                      :model model
                      :working-dir (.getAbsolutePath working-dir)
                      :process proc
                      :stdin-writer stdin-writer
                      :stdout-reader stdout-reader
                      :queue queue
                      :reader-thread reader-thread
                      :turn-lock (ReentrantLock.)}]
            (swap! active-sessions assoc s-key sess)
            sess))))))

(defn send-agy-turn!
  "Writes one NDJSON user turn frame to the long-lived `agy` process for `req`
   and collects emitted NDJSON events until the terminal `{\"event\":\"result\",...}`
   frame arrives or `:timeout-ms` (default 120,000 ms) elapses.
   Throws `ex-info` on timeout or unexpected EOF before the result frame."
  [req]
  (let [sess (start-agy-session! req)
        s-key (:session-key sess)
        ^ReentrantLock turn-lock (:turn-lock sess)
        timeout-ms (long (or (:timeout-ms req) agy/default-timeout-ms))
        ndjson-line (or (:ndjson-line req)
                        (str (json/generate-string
                              (or (:frame req)
                                  {"event" "user"
                                   "message" {"content" (str (or (:prompt req) ""))}}))
                             "\n"))]
    (.lock turn-lock)
    (try
      (let [^BufferedWriter writer (:stdin-writer sess)
            ^LinkedBlockingQueue queue (:queue sess)
            deadline (+ (System/currentTimeMillis) timeout-ms)]
        (try
          (.write writer ^String ndjson-line)
          (.flush writer)
          (catch Exception e
            (stop-agy-session! s-key)
            (throw (ex-info (str "Failed to write turn to agy stdin: " (.getMessage e))
                            {:session-key s-key :error true}
                            e))))
        (loop [events []]
          (let [remaining (- deadline (System/currentTimeMillis))]
            (if (<= remaining 0)
              (do
                (stop-agy-session! s-key)
                (throw (ex-info (str "Agy turn timed out after " timeout-ms " ms")
                                {:session-key s-key
                                 :timed-out? true
                                 :timeout-ms timeout-ms
                                 :events events})))
              (let [item (.poll queue remaining TimeUnit/MILLISECONDS)]
                (cond
                  (nil? item)
                  (do
                    (stop-agy-session! s-key)
                    (throw (ex-info (str "Agy turn timed out after " timeout-ms " ms")
                                    {:session-key s-key
                                     :timed-out? true
                                     :timeout-ms timeout-ms
                                     :events events})))

                  (= :eof (:type item))
                  (do
                    (stop-agy-session! s-key)
                    (throw (ex-info "Agy process closed stdout before emitting result frame"
                                    {:session-key s-key
                                     :eof? true
                                     :events events})))

                  :else
                  (let [line (str (:line item))
                        parsed (try
                                 (json/parse-string line true)
                                 (catch Exception _
                                   {:event "raw" :raw line}))
                        next-events (conj events parsed)
                        ev-type (or (:event parsed) (get parsed "event"))]
                    (if (= ev-type "result")
                      {:ok true
                       :session-key s-key
                       :events next-events
                       :result-event parsed}
                      (recur next-events)))))))))
      (finally
        (.unlock turn-lock)))))
