(ns mealy.runtime.jvm.mcp
  "JVM boundary shell for stdio MCP subprocesses (such as `bitecho-light-node.cjs --mcp`)
   wired cleanly behind OpenRouter's bounded retry & tool-call loop."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [hato.client :as hc]
            [mealy.intelligence.adapters.openrouter :as openrouter]
            [mealy.intelligence.mcp :as mcp])
  (:import (java.io BufferedReader BufferedWriter File InputStreamReader OutputStreamWriter)
           (java.net SocketTimeoutException)
           (java.net.http HttpTimeoutException)
           (java.util.concurrent ExecutionException TimeUnit TimeoutException)))

(defn- read-matching-jsonrpc-line
  "Reads lines from `reader` until a JSON-RPC response matching `expected-id` arrives (ignoring notifications)."
  [^BufferedReader reader expected-id]
  (loop []
    (when-let [line (.readLine reader)]
      (let [trimmed (str/trim line)]
        (if (str/blank? trimmed)
          (recur)
          (let [parsed (mcp/parse-jsonrpc-response trimmed)]
            (if (or (= (:id parsed) expected-id)
                    (and (false? (:ok? parsed)) (nil? (:id parsed)) (nil? expected-id)))
              parsed
              (recur))))))))

(defn- send-rpc!
  [^BufferedWriter writer ^BufferedReader reader lock req]
  (locking lock
    (let [payload (json/generate-string req)]
      (.write writer payload)
      (.newLine writer)
      (.flush writer)
      (when (contains? req :id)
        (or (read-matching-jsonrpc-line reader (:id req))
            {:ok? false :reason "MCP server closed stdout unexpectedly"})))))

(defn start-mcp-client!
  "Starts an MCP stdio server subprocess (`{:command [...], :env {...}, :dir <path>}`),
   performs the MCP `initialize` handshake and `tools/list` discovery, and returns a client handle
   with `:tools`, `:call-tool!`, and `:stop!`."
  [{:keys [command env dir]}]
  (when-not (seq command)
    (throw (ex-info "MCP :command must be a non-empty vector" {:command command})))
  (let [pb (ProcessBuilder. ^java.util.List (mapv str command))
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
          lock (Object.)
          next-id (atom 0)
          stderr-lines (atom [])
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
                  (try (.close writer) (catch Exception _ nil))
                  (try (.close reader) (catch Exception _ nil))
                  (try (.close err-reader) (catch Exception _ nil))
                  (when (.isAlive proc)
                    (.destroy proc)
                    (when-not (.waitFor proc 2 TimeUnit/SECONDS)
                      (.destroyForcibly proc)))
                  (.interrupt err-thread)
                  nil)]
      (try
        (let [init-res (send-rpc! writer reader lock (mcp/initialize-request (swap! next-id inc)))]
          (when-not (:ok? init-res)
            (throw (ex-info (str "MCP initialize failed: " (:reason init-res))
                            {:init-res init-res :stderr @stderr-lines})))
          (send-rpc! writer reader lock (mcp/initialized-notification))
          (let [list-res (send-rpc! writer reader lock (mcp/tools-list-request (swap! next-id inc)))]
            (when-not (:ok? list-res)
              (throw (ex-info (str "MCP tools/list failed: " (:reason list-res))
                              {:list-res list-res :stderr @stderr-lines})))
            (let [raw-tools (get-in list-res [:result :tools] [])]
              {:tools (mapv (fn [t]
                              (cond-> {}
                                (:name t) (assoc "name" (:name t))
                                (:description t) (assoc "description" (:description t))
                                (:inputSchema t) (assoc "inputSchema" (:inputSchema t))))
                            raw-tools)
               :server-info (get-in init-res [:result :serverInfo])
               :stderr-lines stderr-lines
               :call-tool! (fn [tool-name args]
                             (let [resp (send-rpc! writer reader lock
                                                   (mcp/tools-call-request (swap! next-id inc) tool-name args))]
                               (if (:ok? resp)
                                 (let [res (:result resp)
                                       text (mcp/extract-tool-result-text res)]
                                   {:ok? (not (true? (:isError res)))
                                    :output text})
                                 {:ok? false
                                  :output (json/generate-string {:error true :reason (:reason resp)})})))
               :stop! stop!})))
        (catch Throwable t
          (stop!)
          (throw t))))))

(defn- maybe-parse-json-body [resp]
  (let [headers (:headers resp)
        ct (or (get headers "content-type") (get headers "Content-Type") "")
        body (:body resp)]
    (if (and (string? body) (re-find #"application/json" ct))
      (try (json/parse-string body true) (catch Exception _ body))
      body)))

(defn- execute-openrouter-with-retries!
  [req]
  (let [retry-policy (:retry-policy req)
        timeout-ms (long (or (:timeout req) openrouter/default-timeout-ms))
        clean-req (-> req
                      (dissoc :retry-policy)
                      (assoc :throw-exceptions? false
                             :async? true))]
    (loop [attempt 0]
      (let [outcome (try
                      (let [fut (.orTimeout (hc/request clean-req) timeout-ms TimeUnit/MILLISECONDS)
                            resp (.get fut)
                            status (:status resp)
                            body (maybe-parse-json-body resp)
                            env {:status status :headers (:headers resp) :body body}]
                        (if (or (< status 200) (>= status 300)
                                (openrouter/retryable-failure? env))
                          {:failure (assoc env :error true)}
                          {:success env}))
                      (catch Exception e
                        (let [cause (if (instance? ExecutionException e)
                                      (or (.getCause e) e)
                                      e)
                              cause (if (instance? java.util.concurrent.CompletionException cause)
                                      (or (.getCause cause) cause)
                                      cause)
                              timed-out? (or (instance? TimeoutException cause)
                                             (instance? SocketTimeoutException cause)
                                             (instance? HttpTimeoutException cause))]
                          {:failure {:error true
                                     :reason (or (.getMessage cause)
                                                 (when timed-out? "OpenRouter request timed out")
                                                 (.getName (class cause)))
                                     :timed-out? timed-out?}})))]
        (if-let [ok-env (:success outcome)]
          (openrouter/parse-response ok-env)
          (let [plan (openrouter/plan-retry retry-policy attempt (:failure outcome))]
            (if (:retry? plan)
              (do
                (Thread/sleep (long (:delay-ms plan)))
                (recur (:next-attempt plan)))
              (assoc (:parsed plan) :exhausted? (boolean (:exhausted? plan))))))))))

(defn run-openrouter-mcp-loop!
  "Drives a bounded multi-turn OpenRouter Responses API + stdio MCP tool-call loop.
   Options: `:api-key`, `:model`, `:messages`, `:mcp-client`, `:instructions`, `:max-turns`,
   `:timeout-ms`, `:retry-policy`, `:referer`, `:title`, `:tool-choice`."
  [{:keys [api-key model messages mcp-client instructions max-turns
           timeout-ms retry-policy referer title tool-choice]}]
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
                                  (let [res (call-tool! (:name tc) (:args tc))]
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
