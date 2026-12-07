(ns mealy.runtime.jvm.mcp-test
  "JVM boundary tests for stdio MCP client + bounded OpenRouter tool-call loop."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [hato.client :as hc]
            [mealy.runtime.jvm.mcp :as runtime-mcp]))

(def ^:private mock-mcp-node-script
  (str
   "const rl = require('readline').createInterface({input: process.stdin, terminal: false});"
   "rl.on('line', (line) => {"
   "  if (!line.trim()) return;"
   "  const req = JSON.parse(line);"
   "  if (req.method === 'initialize') {"
   "    process.stdout.write(JSON.stringify({jsonrpc:'2.0',id:req.id,result:{protocolVersion:'2024-11-05',serverInfo:{name:'mock-bitecho-mcp',version:'0.1.0'}}}) + '\\n');"
   "  } else if (req.method === 'tools/list') {"
   "    process.stdout.write(JSON.stringify({jsonrpc:'2.0',id:req.id,result:{tools:[{name:'bitecho_send',description:'Send msg',inputSchema:{type:'object',properties:{text:{type:'string'}}}},{name:'bitecho_inbox',description:'Read inbox',inputSchema:{type:'object',properties:{peek:{type:'boolean'}}}}]}}) + '\\n');"
   "  } else if (req.method === 'tools/call') {"
   "    const name = req.params && req.params.name;"
   "    const args = (req.params && req.params.arguments) || {};"
   "    const payload = name === 'bitecho_send' ? {ok:true,seq:1,zero_burn:true,text:args.text} : {ok:true,broadcasts:[{seq:1,text:'hello-from-mcp'}]};"
   "    process.stdout.write(JSON.stringify({jsonrpc:'2.0',id:req.id,result:{content:[{type:'text',text:JSON.stringify(payload)}],isError:false}}) + '\\n');"
   "  }"
   "});"))

(deftest stdio-mcp-client-and-openrouter-loop-test
  (testing "Stdio MCP client discovers tools and drives multi-turn OpenRouter function calls to final reply"
    (let [client (runtime-mcp/start-mcp-client!
                  {:command ["node" "-e" mock-mcp-node-script]})]
      (try
        (is (= ["bitecho_send" "bitecho_inbox"] (mapv #(get % "name") (:tools client))))
        (let [turn (atom 0)]
          (with-redefs [hc/request
                        (fn [req]
                          (let [body-map (json/parse-string (:body req) true)
                                n (swap! turn inc)
                                resp (case n
                                       1 (do
                                           (is (= 2 (count (:tools body-map))))
                                           {:status 200
                                            :headers {"content-type" "application/json"}
                                            :body (json/generate-string
                                                   {:status "completed"
                                                    :output [{:type "function_call"
                                                              :call_id "call_send_1"
                                                              :name "bitecho_send"
                                                              :arguments "{\"text\":\"hello-from-mcp\"}"}]
                                                    :usage {:input_tokens 20 :output_tokens 10 :total_tokens 30}})})
                                       2 (do
                                           (is (some #(= "function_call_output" (:type %)) (:input body-map)))
                                           {:status 200
                                            :headers {"content-type" "application/json"}
                                            :body (json/generate-string
                                                   {:status "completed"
                                                    :output [{:type "function_call"
                                                              :call_id "call_inbox_2"
                                                              :name "bitecho_inbox"
                                                              :arguments "{\"peek\":true}"}]
                                                    :usage {:input_tokens 25 :output_tokens 10 :total_tokens 35}})})
                                       3 {:status 200
                                          :headers {"content-type" "application/json"}
                                          :body (json/generate-string
                                                 {:status "completed"
                                                  :output [{:type "message"
                                                            :role "assistant"
                                                            :content [{:type "output_text"
                                                                       :text "Sent hello-from-mcp and verified inbox."}]}]
                                                  :usage {:input_tokens 30 :output_tokens 12 :total_tokens 42}})})]
                            (if (:async? req)
                              (java.util.concurrent.CompletableFuture/completedFuture resp)
                              resp)))]
            (let [res (runtime-mcp/run-openrouter-mcp-loop!
                       {:api-key "sk-test-mcp"
                        :model "openrouter/free"
                        :messages [{:role "user" :content "Send hello-from-mcp and read inbox"}]
                        :mcp-client client
                        :max-turns 4})]
              (is (true? (:ok? res)))
              (is (= "Sent hello-from-mcp and verified inbox." (:response res)))
              (is (= 107 (:total-tokens res)))
              (is (= ["bitecho_send" "bitecho_inbox"]
                     (mapv :name (:tool-calls-executed res)))))))
        (finally
          ((:stop! client))))))

  (testing "Loop fails closed when max-turns is exhausted by repeated tool calls"
    (let [client (runtime-mcp/start-mcp-client!
                  {:command ["node" "-e" mock-mcp-node-script]})]
      (try
        (with-redefs [hc/request
                      (fn [req]
                        (let [resp {:status 200
                                    :headers {"content-type" "application/json"}
                                    :body (json/generate-string
                                           {:status "completed"
                                            :output [{:type "function_call"
                                                      :call_id "call_loop"
                                                      :name "bitecho_inbox"
                                                      :arguments "{\"peek\":true}"}]
                                            :usage {:total_tokens 10}})}]
                          (if (:async? req)
                            (java.util.concurrent.CompletableFuture/completedFuture resp)
                            resp)))]
          (let [res (runtime-mcp/run-openrouter-mcp-loop!
                     {:api-key "sk-test-mcp"
                      :mcp-client client
                      :messages [{:role "user" :content "loop forever"}]
                      :max-turns 2})]
            (is (false? (:ok? res)))
            (is (true? (:exhausted? res)))))
        (finally
          ((:stop! client))))))

  (testing "Stalled OpenRouter response body hits hard timeout-ms, retries bounded, and fails closed"
    (let [client (runtime-mcp/start-mcp-client!
                  {:command ["node" "-e" mock-mcp-node-script]})
          attempts (atom 0)]
      (try
        (with-redefs [hc/request
                      (fn [req]
                        (swap! attempts inc)
                        (is (true? (:async? req)))
                        ;; Uncompleted CompletableFuture simulates stalled gzip stream
                        (java.util.concurrent.CompletableFuture.))]
          (let [res (runtime-mcp/run-openrouter-mcp-loop!
                     {:api-key "sk-test-mcp"
                      :mcp-client client
                      :messages [{:role "user" :content "hello"}]
                      :timeout-ms 30
                      :retry-policy {:max-retries 1 :base-backoff-ms 5 :max-backoff-ms 20}})]
            (is (= 2 @attempts))
            (is (false? (:ok? res)))))
        (finally
          ((:stop! client))))))

  (testing "Hung MCP initialize fails closed within :tool-timeout-ms instead of hanging forever (L1)"
    (let [hung-init-script "setTimeout(()=>{}, 60000);"
          t0 (System/currentTimeMillis)]
      (is (thrown-with-msg?
           clojure.lang.ExceptionInfo
           #"MCP initialize failed"
           (runtime-mcp/start-mcp-client!
            {:command ["node" "-e" hung-init-script]
             :tool-timeout-ms 80})))
      (is (< (- (System/currentTimeMillis) t0) 3000))))

  (testing "Hung MCP tools/call times out cleanly within :tool-timeout-ms so loop stays bounded (L1/L3)"
    (let [hung-tool-script
          (str
           "const rl = require('readline').createInterface({input: process.stdin, terminal: false});"
           "rl.on('line', (line) => {"
           "  if (!line.trim()) return;"
           "  const req = JSON.parse(line);"
           "  if (req.method === 'initialize') {"
           "    process.stdout.write(JSON.stringify({jsonrpc:'2.0',id:req.id,result:{protocolVersion:'2024-11-05',serverInfo:{name:'hung-tool',version:'0.1.0'}}}) + '\\n');"
           "  } else if (req.method === 'tools/list') {"
           "    process.stdout.write(JSON.stringify({jsonrpc:'2.0',id:req.id,result:{tools:[{name:'bitecho_send',description:'Send',inputSchema:{type:'object',properties:{text:{type:'string'}}}}]}}) + '\\n');"
           "  }"
           "});")
          client (runtime-mcp/start-mcp-client!
                  {:command ["node" "-e" hung-tool-script]
                   :tool-timeout-ms 1500})]
      (try
        (let [turn (atom 0)
              t0 (System/currentTimeMillis)]
          (with-redefs [hc/request
                        (fn [_req]
                          (let [n (swap! turn inc)
                                resp (if (= 1 n)
                                       {:status 200
                                        :headers {"content-type" "application/json"}
                                        :body (json/generate-string
                                               {:status "completed"
                                                :output [{:type "function_call"
                                                          :call_id "call_hung_1"
                                                          :name "bitecho_send"
                                                          :arguments "{\"text\":\"hi\"}"}]
                                                :usage {:total_tokens 10}})}
                                       {:status 200
                                        :headers {"content-type" "application/json"}
                                        :body (json/generate-string
                                               {:status "completed"
                                                :output [{:type "message"
                                                          :role "assistant"
                                                          :content [{:type "output_text"
                                                                     :text "Recovered after tool timeout."}]}]
                                                :usage {:total_tokens 15}})})]
                            (java.util.concurrent.CompletableFuture/completedFuture resp)))]
            (let [res (runtime-mcp/run-openrouter-mcp-loop!
                       {:api-key "sk-test-mcp"
                        :mcp-client client
                        :messages [{:role "user" :content "send"}]
                        :timeout-ms "bad-timeout"
                        :tool-timeout-ms 80
                        :max-turns 4})]
              (is (true? (:ok? res)))
              (is (= "Recovered after tool timeout." (:response res)))
              (is (true? (get-in res [:tool-calls-executed 0 :error])))
              (is (re-find #"timed out" (get-in res [:tool-calls-executed 0 :output])))
              (is (< (- (System/currentTimeMillis) t0) 3000)))))
        (finally
          ((:stop! client)))))))
