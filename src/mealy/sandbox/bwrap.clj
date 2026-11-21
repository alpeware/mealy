(ns mealy.sandbox.bwrap
  "Thin JVM host adapter for executing sandboxed `bwrap` / `agy --mode headless`
   commands and provisioning disposable git copies for `:implement` mode."
  (:require [clojure.java.io :as io]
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

(defn invoke-agy-turn!
  "Invokes a single non-interactive `agy --print` turn (`agy 1.5.12`) with `prompt`
   (inside `bwrap` when `:use-bwrap? true`, or directly on host when `:use-bwrap? false`)."
  [{:keys [model-selector prompt timeout-ms use-bwrap? exp-ctx node-ctx dir]
    :or {timeout-ms 90000 use-bwrap? false}}]
  (let [timeout-sec (max 10 (quot (long timeout-ms) 1000))
        inner-cmd ["agy"
                   "--model" (str model-selector)
                   "--disable-slash-commands"
                   "--output-format" "text"
                   "--print-timeout" (str timeout-sec "s")
                   "--print" (str prompt)]]
    (if use-bwrap?
      (run-sandboxed-command! exp-ctx node-ctx inner-cmd {:timeout-ms (+ (long timeout-ms) 15000) :dir dir})
      (let [res (run-command-vec! inner-cmd {:timeout-ms (+ (long timeout-ms) 15000) :dir dir})]
        (assoc res :stdout (str/trim (str (:stdout res))))))))
