(ns mealy.sandbox.bwrap
  "Thin JVM host adapter for executing sandboxed `bwrap` / `agy --mode headless`
   commands and provisioning disposable git copies for `:implement` mode."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [mealy.sandbox.policy :as policy])
  (:import [java.util.concurrent TimeUnit]))

(defn run-command-vec!
  "Executes `cmd-vec` via `ProcessBuilder` with `:timeout-ms` (default 120000ms)
   and optional `:stdin` string. Returns `{:ok? :exit :stdout :stderr :timed-out?}`."
  ([cmd-vec] (run-command-vec! cmd-vec {}))
  ([cmd-vec {:keys [timeout-ms stdin env dir] :or {timeout-ms 120000}}]
   (let [pb (ProcessBuilder. ^java.util.List (mapv str cmd-vec))]
     (when dir (.directory pb (io/file dir)))
     (when (map? env)
       (let [pb-env (.environment pb)]
         (doseq [[k v] env]
           (.put pb-env (str k) (str v)))))
     (let [proc (.start pb)]
       (when (string? stdin)
         (with-open [os (.getOutputStream proc)]
           (.write os (.getBytes ^String stdin "UTF-8"))
           (.flush os)))
       (let [out-f (future (slurp (.getInputStream proc)))
             err-f (future (slurp (.getErrorStream proc)))
             finished? (.waitFor proc (long timeout-ms) TimeUnit/MILLISECONDS)]
         (if-not finished?
           (do
             (.destroyForcibly proc)
             {:ok? false :exit -1 :stdout "" :stderr "Command timed out" :timed-out? true})
           (let [exit (.exitValue proc)]
             {:ok? (zero? exit)
              :exit exit
              :stdout @out-f
              :stderr @err-f
              :timed-out? false})))))))

(defn bwrap-available?
  "Checks whether the `bwrap` binary is available on the host PATH."
  []
  (try
    (:ok? (run-command-vec! ["bwrap" "--version"] {:timeout-ms 5000}))
    (catch Throwable _ false)))

(defn agy-available?
  "Checks whether the `agy` CLI is available on the host PATH."
  []
  (try
    (:ok? (run-command-vec! ["agy" "--version"] {:timeout-ms 5000}))
    (catch Throwable _ false)))

(defn provision-disposable-copy!
  "Creates an isolated disposable git copy of `source-repo` at `target-dir` checked out to `commit-sha`."
  [source-repo target-dir commit-sha]
  (let [clone-res (run-command-vec! ["git" "clone" "--local" "--no-hardlinks" source-repo target-dir]
                                    {:timeout-ms 60000})]
    (if-not (:ok? clone-res)
      clone-res
      (run-command-vec! ["git" "-C" target-dir "checkout" "--detach" commit-sha]
                        {:timeout-ms 30000}))))

(defn run-sandboxed-command!
  "Runs `inner-cmd-vec` inside `bwrap` built by `mealy.sandbox.policy/build-bwrap-command`.
   Fails loudly if `bwrap` is not installed on the host."
  [exp-ctx node-ctx inner-cmd-vec opts]
  (if-not (bwrap-available?)
    {:ok? false
     :exit -1
     :stdout ""
     :stderr "bwrap binary not found on host PATH"
     :error :bwrap-not-installed}
    (let [argv (policy/build-bwrap-command exp-ctx node-ctx inner-cmd-vec)]
      (run-command-vec! argv opts))))

(defn parse-agy-json-output
  "Pure helper (MEALY-BIP-002 Gate 4). Parses `agy --output-format json` stdout into
   `{:conversation-id :status :response :error :denied-actions :has-denied-actions?}`."
  [raw-stdout]
  (let [trimmed (str/trim (str (or raw-stdout "")))]
    (if (str/blank? trimmed)
      {:conversation-id nil :status nil :response "" :error nil :denied-actions [] :has-denied-actions? false}
      (try
        (let [m (json/parse-string trimmed true)
              res-inner (if (map? (:result m)) (:result m) m)
              raw-denied (or (:denied_actions res-inner) (:denied_actions m))
              denied (if (sequential? raw-denied) (vec raw-denied) [])]
          {:conversation-id (or (:conversation_id res-inner) (:conversation_id m))
           :status (or (:status res-inner) (:status m))
           :response (str (or (:response res-inner) (:text res-inner) (:response m) (:text m) ""))
           :error (or (:error res-inner) (:error m))
           :denied-actions denied
           :has-denied-actions? (boolean (seq denied))})
        (catch Exception _
          {:conversation-id nil :status nil :response trimmed :error nil :denied-actions [] :has-denied-actions? false})))))

(defn invoke-agy-turn!
  "Invokes a single non-interactive `agy --print --output-format json` turn with `prompt`
   (inside `bwrap` when `:use-bwrap? true`, or directly on host when `:use-bwrap? false`).
   Supports optional `:resume-conversation-id` (`-r <id>`) and surfaces `denied_actions`."
  [{:keys [model-selector prompt timeout-ms use-bwrap? exp-ctx node-ctx dir
           resume-conversation-id disable-slash-commands?]
    :or {timeout-ms 90000 use-bwrap? false disable-slash-commands? false}}]
  (let [timeout-sec (max 10 (quot (long timeout-ms) 1000))
        inner-cmd (cond-> ["agy"
                           "--model" (str model-selector)
                           "--output-format" "json"
                           "--print-timeout" (str timeout-sec "s")]
                    disable-slash-commands? (conj "--disable-slash-commands")
                    (and (string? resume-conversation-id)
                         (not (str/blank? resume-conversation-id))) (into ["-r" resume-conversation-id])
                    true (into ["--print" (str prompt)]))
        raw-res (if use-bwrap?
                  (run-sandboxed-command! exp-ctx node-ctx inner-cmd {:timeout-ms (+ (long timeout-ms) 15000) :dir dir})
                  (run-command-vec! inner-cmd {:timeout-ms (+ (long timeout-ms) 15000) :dir dir}))
        parsed (parse-agy-json-output (:stdout raw-res))]
    (assoc raw-res
           :stdout (str/trim (str (if (not (str/blank? (:response parsed)))
                                    (:response parsed)
                                    (:stdout raw-res))))
           :raw-stdout (:stdout raw-res)
           :parsed parsed
           :conversation-id (:conversation-id parsed)
           :denied-actions (:denied-actions parsed)
           :has-denied-actions? (:has-denied-actions? parsed))))
