(ns mealy.runtime.jvm.mcp
  "JVM boundary shell for stdio MCP subprocesses (such as `bitecho-light-node.cjs --mcp`)
   wired cleanly behind OpenRouter's bounded retry & tool-call loop."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [mealy.intelligence.adapters.openrouter :as openrouter]
            [mealy.intelligence.mcp :as mcp]
            [mealy.runtime.jvm.core :as jvm-core])
  (:import (java.io BufferedReader BufferedWriter File InputStreamReader OutputStreamWriter)
           (java.util.concurrent CompletableFuture TimeUnit TimeoutException)))

(def default-tool-timeout-ms
  "Default per-RPC wall-clock timeout in milliseconds for stdio MCP subprocess calls."
  openrouter/default-timeout-ms)

(defn- fail-pending!
  [pending reason]
  (let [entries @pending]
    (reset! pending {})
    (doseq [[_ ^CompletableFuture fut] entries]
      (.complete fut {:ok? false :reason reason}))))

(defn- start-reader-thread!
  [^BufferedReader reader pending]
  (doto (Thread.
         (fn []
           (try
             (loop []
               (when-let [line (.readLine reader)]
                 (let [trimmed (str/trim line)]
                   (when-not (str/blank? trimmed)
                     (let [parsed (mcp/parse-jsonrpc-response trimmed)
                           rid (:id parsed)]
                       (when (some? rid)
                         (when-let [^CompletableFuture fut (get @pending rid)]
                           (swap! pending dissoc rid)
                           (.complete fut parsed))))))
                 (recur)))
             (catch Exception _ nil)
             (finally
               (fail-pending! pending "MCP server closed stdout unexpectedly")))))
    (.setDaemon true)
    (.start)))

(defn- send-rpc!
  [^BufferedWriter writer write-lock pending req timeout-ms]
  (let [payload (json/generate-string req)]
    (if (contains? req :id)
      (let [req-id (:id req)
            fut (CompletableFuture.)
            safe-timeout (jvm-core/sanitize-timeout-ms timeout-ms default-tool-timeout-ms)]
        (swap! pending assoc req-id fut)
        (try
          (locking write-lock
            (.write writer payload)
            (.newLine writer)
            (.flush writer))
          (catch Throwable t
            (swap! pending dissoc req-id)
            (throw t)))
        (try
          (.get fut safe-timeout TimeUnit/MILLISECONDS)
          (catch TimeoutException _
            (swap! pending dissoc req-id)
            {:ok? false
             :timed-out? true
             :reason (str "MCP request timed out after " safe-timeout " ms")})
          (catch Exception e
            (swap! pending dissoc req-id)
            {:ok? false
             :reason (or (.getMessage e) "MCP request failed")})))
      (do
        (locking write-lock
          (.write writer payload)
          (.newLine writer)
          (.flush writer))
        nil))))

(defn start-mcp-client!
  "Starts an MCP stdio server subprocess (`{:command [...], :env {...}, :dir <path>, :tool-timeout-ms <ms>}`),
   performs the MCP `initialize` handshake and `tools/list` discovery, and returns a client handle
   with `:tools`, `:call-tool!`, and `:stop!`."
  [{:keys [command env dir tool-timeout-ms]}]
  (when-not (seq command)
    (throw (ex-info "MCP :command must be a non-empty vector" {:command command})))
  (let [call-timeout-ms (jvm-core/sanitize-timeout-ms tool-timeout-ms default-tool-timeout-ms)
        pb (ProcessBuilder. ^java.util.List (mapv str command))
        proc-env (.environment pb)]
    (when dir
      (.directory pb (File. (str dir))))
    (doseq [[k v] env]
      (when (some? v)
        (.put proc-env (str k) (str v))))
    (let [proc (.start pb)
          writer (BufferedWriter. (OutputStreamWriter. (.getOutputStream proc) "UTF-8"))
          reader (BufferedReader. (InputStreamReader. (.getInputStream proc) "UTF-8"))
          err-reader (BufferedReader. (InputStreamReader. (.getErrorStream proc) "UTF-8"))
          write-lock (Object.)
          pending (atom {})
          next-id (atom 0)
          stderr-lines (atom [])
          reader-thread (start-reader-thread! reader pending)
          err-thread (doto (Thread.
                            (fn []
                              (try
                                (loop []
                                  (when-let [line (.readLine err-reader)]
                                    (swap! stderr-lines #(vec (take-last 50 (conj % line))))
                                    (recur)))
                                (catch Exception _ nil))))
                       (.setDaemon true)
                       (.start))
          stop! (fn []
                  (fail-pending! pending "MCP client stopped")
                  (try (.close writer) (catch Exception _ nil))
                  (when (.isAlive proc)
                    (.destroy proc)
                    (when-not (.waitFor proc 2 TimeUnit/SECONDS)
                      (.destroyForcibly proc)))
                  (.interrupt reader-thread)
                  (.interrupt err-thread)
                  (try (.close reader) (catch Exception _ nil))
                  (try (.close err-reader) (catch Exception _ nil))
                  nil)]
      (try
        (let [init-res (send-rpc! writer write-lock pending (mcp/initialize-request (swap! next-id inc)) call-timeout-ms)]
          (when-not (:ok? init-res)
            (throw (ex-info (str "MCP initialize failed: " (:reason init-res))
                            {:init-res init-res :stderr @stderr-lines})))
          (send-rpc! writer write-lock pending (mcp/initialized-notification) call-timeout-ms)
          (let [list-res (send-rpc! writer write-lock pending (mcp/tools-list-request (swap! next-id inc)) call-timeout-ms)]
            (when-not (:ok? list-res)
              (throw (ex-info (str "MCP tools/list failed: " (:reason list-res))
                              {:list-res list-res :stderr @stderr-lines})))
            (let [raw-tools (get-in list-res [:result :tools] [])
                  invoke-tool! (fn
                                 ([tool-name args]
                                  (let [resp (send-rpc! writer write-lock pending
                                                        (mcp/tools-call-request (swap! next-id inc) tool-name args)
                                                        call-timeout-ms)]
                                    (if (:ok? resp)
                                      (let [res (:result resp)
                                            text (mcp/extract-tool-result-text res)]
                                        {:ok? (not (true? (:isError res)))
                                         :output text})
                                      {:ok? false
                                       :timed-out? (boolean (:timed-out? resp))
                                       :output (json/generate-string {:error true :reason (:reason resp)})})))
                                 ([tool-name args override-timeout-ms]
                                  (let [resp (send-rpc! writer write-lock pending
                                                        (mcp/tools-call-request (swap! next-id inc) tool-name args)
                                                        (or override-timeout-ms call-timeout-ms))]
                                    (if (:ok? resp)
                                      (let [res (:result resp)
                                            text (mcp/extract-tool-result-text res)]
                                        {:ok? (not (true? (:isError res)))
                                         :output text})
                                      {:ok? false
                                       :timed-out? (boolean (:timed-out? resp))
                                       :output (json/generate-string {:error true :reason (:reason resp)})}))))]
              {:tools (mapv (fn [t]
                              (cond-> {}
                                (:name t) (assoc "name" (:name t))
                                (:description t) (assoc "description" (:description t))
                                (:inputSchema t) (assoc "inputSchema" (:inputSchema t))))
                            raw-tools)
               :server-info (get-in init-res [:result :serverInfo])
               :stderr-lines stderr-lines
               :call-tool! invoke-tool!
               :stop! stop!})))
        (catch Throwable t
          (stop!)
          (throw t))))))

(defn- execute-openrouter-with-retries!
  [req]
  (let [res (.get (jvm-core/execute-http-async (assoc req :throw-exceptions? false)))]
    (if (:ok? res)
      (openrouter/parse-response (select-keys res [:status :headers :body]))
      (let [parsed (openrouter/parse-response (:failure res))]
        (assoc parsed :exhausted? (boolean (:exhausted? res)))))))

(defn run-openrouter-mcp-loop!
  "Drives a bounded multi-turn OpenRouter Responses API + stdio MCP tool-call loop.
   Options: `:api-key`, `:model`, `:messages`, `:mcp-client`, `:instructions`, `:max-turns`,
   `:timeout-ms`, `:tool-timeout-ms`, `:retry-policy`, `:referer`, `:title`, `:tool-choice`."
  [{:keys [api-key model messages mcp-client instructions max-turns
           timeout-ms tool-timeout-ms retry-policy referer title tool-choice]}]
  (let [or-tools (openrouter/mcp-tools->openrouter-tools (:tools mcp-client))
        call-tool! (:call-tool! mcp-client)]
    (loop [loop-state (mcp/init-tool-loop messages or-tools {:max-turns max-turns})]
      (let [req (openrouter/build-request api-key model (:messages loop-state)
                                          {:tools (:tools loop-state)
                                           :tool-choice tool-choice
                                           :instructions instructions
                                           :timeout-ms timeout-ms
                                           :retry-policy retry-policy
                                           :referer referer
                                           :title title})
            parsed (execute-openrouter-with-retries! req)
            step (mcp/step-tool-loop loop-state parsed)]
        (case (:status step)
          :done
          {:ok? true
           :response (:response step)
           :total-tokens (get-in step [:state :total-tokens])
           :turns (get-in step [:state :turn])
           :tool-calls-executed (get-in step [:state :tool-calls-executed])}

          :call-tools
          (let [outputs (mapv (fn [tc]
                                (if-let [perr (:parse-error tc)]
                                  {:call-id (:call-id tc)
                                   :name (:name tc)
                                   :args (:args tc)
                                   :error true
                                   :output (json/generate-string {:error true :reason perr})}
                                  (let [res (if tool-timeout-ms
                                              (call-tool! (:name tc) (:args tc) tool-timeout-ms)
                                              (call-tool! (:name tc) (:args tc)))]
                                    {:call-id (:call-id tc)
                                     :name (:name tc)
                                     :args (:args tc)
                                     :error (not (:ok? res))
                                     :output (:output res)})))
                              (:tool-calls step))]
            (recur (mcp/append-tool-outputs (:state step) outputs)))

          :error
          {:ok? false
           :exhausted? (boolean (:exhausted? step))
           :reason (:reason step)
           :total-tokens (get-in step [:state :total-tokens])
           :turns (get-in step [:state :turn])
           :tool-calls-executed (get-in step [:state :tool-calls-executed])})))))
