(ns mealy.intelligence.adapters.agy-test
  "Tests for the Headless Streaming Agy Provider Adapter.
   Verifies pure NDJSON request frame construction, model validation against
   supported-agy-models, and stream-json event folding (tool-call counting,
   subagent counting, result-frame detection, rate-limit backoff, and
   timeout/EOF error paths)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.agent.core :as agent-core]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.intelligence.llm :as llm]
            [mealy.meta.harness :as meta-harness]))

(def gen-supported-model
  "Generator selecting from agy/supported-agy-models."
  (gen/elements (vec agy/supported-agy-models)))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-generative-test
  100
  (prop/for-all [model gen-supported-model
                 working-dir (gen/not-empty gen/string-alphanumeric)
                 system-prompt (gen/not-empty gen/string-alphanumeric)
                 user-prompt (gen/not-empty gen/string-alphanumeric)]
                (let [messages [{:role "system" :content system-prompt}
                                {:role "user" :content user-prompt}]
                      req (agy/build-request messages {:model model
                                                       :working-dir working-dir})]
                  (and (= (:model req) model)
                       (= (:working-dir req) working-dir)
                       (= (:system req) system-prompt)
                       (= (get-in req [:frame "event"]) "user")
                       (string? (get-in req [:frame "message" "content"]))
                       (str/includes? (get-in req [:frame "message" "content"]) system-prompt)
                       (str/includes? (get-in req [:frame "message" "content"]) user-prompt)
                       (string? (:ndjson-line req))
                       (str/ends-with? (:ndjson-line req) "\n")))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec build-request-omits-system-when-absent
  100
  (prop/for-all [model gen-supported-model
                 working-dir (gen/not-empty gen/string-alphanumeric)
                 user-prompt (gen/not-empty gen/string-alphanumeric)]
                (let [messages [{:role "user" :content user-prompt}]
                      req (agy/build-request messages {:model model
                                                       :working-dir working-dir})]
                  (and (not (contains? req :system))
                       (= (get-in req [:frame "message" "content"])
                          (str "user: " user-prompt))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec fold-stream-events-counts-tools-and-subagents
  100
  (prop/for-all [tool-count (gen/choose 0 8)
                 subagent-count (gen/choose 0 5)
                 reply-text (gen/not-empty gen/string-alphanumeric)
                 total-tokens (gen/choose 1 50000)]
                (let [init-ev {:event "init"
                               :conversation_id "conv-1"
                               :init {:model "gemini-3.8-flash-low"}}
                      tool-evs (repeat tool-count
                                       {:event "step_update"
                                        :step_update {:step_type "tool"
                                                      :state "DONE"}})
                      sub-evs (repeat subagent-count
                                      {:event "step_update"
                                       :step_update {:step_type "subagent"
                                                     :subagent_info {:id "sub-1"}}})
                      result-ev {:event "result"
                                 :result {:status "SUCCESS"
                                          :response reply-text
                                          :usage {:total_tokens total-tokens}}}
                      events (vec (concat [init-ev] tool-evs sub-evs [result-ev]))
                      folded (agy/fold-stream-events events)
                      parsed (agy/parse-response {:status 200 :body {:events events}})]
                  (and (nil? (:error folded))
                       (= (:response folded) reply-text)
                       (= (:tokens folded) total-tokens)
                       (= (:tool-calls folded) tool-count)
                       (= (:subagents folded) subagent-count)
                       (= folded parsed)))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec fold-stream-events-separates-input-and-output-tokens
  50
  (prop/for-all [in-toks (gen/choose 1 20000)
                 out-toks (gen/choose 1 8000)
                 reply-text (gen/not-empty gen/string-alphanumeric)]
                (let [result-ev {:event "result"
                                 :result {:status "SUCCESS"
                                          :response reply-text
                                          :usage {:input_tokens in-toks
                                                  :output_tokens out-toks
                                                  :total_tokens (+ in-toks out-toks)}}}
                      folded (agy/fold-stream-events [result-ev])
                      cum-only (agy/fold-stream-events
                                [{:event "result"
                                  :result {:status "SUCCESS"
                                           :response reply-text
                                           :usage {:total_tokens 9999}}}])]
                  (and (= in-toks (:input-tokens folded))
                       (= out-toks (:output-tokens folded))
                       (= (+ in-toks out-toks) (:tokens folded))
                       (nil? (:input-tokens cum-only))
                       (nil? (:output-tokens cum-only))
                       (= 9999 (:tokens cum-only))))))

(deftest parse-response-and-error-paths-test
  (testing "Successful NDJSON string stream parsing"
    (let [ndjson (str "{\"event\":\"init\",\"conversation_id\":\"c1\"}\n"
                      "{\"event\":\"step_update\",\"step_update\":{\"step_type\":\"tool\",\"state\":\"DONE\"}}\n"
                      "{\"event\":\"step_update\",\"step_update\":{\"step_type\":\"agent\",\"subagent_info\":{\"name\":\"helper\"}}}\n"
                      "{\"event\":\"result\",\"result\":{\"status\":\"SUCCESS\",\"response\":\"CONSENT: Looks good.\",\"usage\":{\"total_tokens\":420}}}\n")
          parsed (agy/parse-response {:status 200 :body ndjson})]
      (is (nil? (:error parsed)))
      (is (= "CONSENT: Looks good." (:response parsed)))
      (is (= 420 (:tokens parsed)))
      (is (= 1 (:tool-calls parsed)))
      (is (= 1 (:subagents parsed)))))

  (testing "Unexpected EOF without a result frame is an explicit error (never silent)"
    (let [events [{:event "init" :conversation_id "c1"}
                  {:event "step_update" :step_update {:step_type "user_input" :state "DONE"}}]
          parsed (agy/parse-response {:status 200 :body {:events events}})]
      (is (true? (:error parsed)))
      (is (str/includes? (:reason parsed) "result"))
      (is (= 1000 (:backoff-ms parsed)))))

  (testing "Timeout error path returns explicit error"
    (let [parsed (agy/parse-response {:status 504 :body {:timed-out? true :reason "agy turn timed out"}})]
      (is (true? (:error parsed)))
      (is (str/includes? (:reason parsed) "timed out"))
      (is (= 1000 (:backoff-ms parsed)))))

  (testing "Rate-limited error gets 60000 ms backoff"
    (let [events [{:event "result"
                   :result {:status "ERROR"
                            :error "429 rate_limited: quota exceeded"
                            :error_code "rate_limited"}}]
          parsed (agy/parse-response {:status 200 :body {:events events}})]
      (is (true? (:error parsed)))
      (is (= 60000 (:backoff-ms parsed)))))

  (testing "Unsupported model is rejected by build-request"
    (is (thrown? clojure.lang.ExceptionInfo
                 (agy/build-request [{:role "user" :content "hi"}]
                                    {:model "non-existent-model-xyz"
                                     :working-dir "/tmp"})))))

(deftest route-agy-provider-test
  (testing "route-llm-request emits an :agy-turn action for an :agy provider"
    (let [state {:memory {:providers {"agy-local" {:provider-id "agy-local"
                                                   :adapter-type :agy
                                                   :model "gemini-3.8-flash-low"
                                                   :working-dir "/tmp"
                                                   :budget 100000
                                                   :rpm 60
                                                   :complexity :high
                                                   :status :healthy}}}}
          messages [{:role "user" :content "hello agy"}]
          result (llm/route-llm-request state messages :high 10 :llm-response)
          action (first (:actions result))]
      (is (= :agy-turn (:type action)))
      (is (= :llm-response (:callback-event action)))
      (is (= "gemini-3.8-flash-low" (get-in action [:req :model])))
      (is (= "/tmp" (get-in action [:req :working-dir])))
      (is (= "user" (get-in action [:req :frame "event"])))
      (is (= "user: hello agy" (get-in action [:req :frame "message" "content"]))))))

(deftest telemetry-nil-tokens-no-npe-test
  (testing "Axiom Flag 1: print-and-save-telemetry! handles nil :prompt-tokens/:new-tokens without NPE"
    (let [turns (atom [{:model-ms 100.0 :tool-ms 0.0 :prompt-tokens 50 :new-tokens 12 :token-accounting :real}
                       {:model-ms 80.0 :tool-ms nil :prompt-tokens nil :new-tokens nil :token-accounting :unavailable}])
          summary (agent-core/print-and-save-telemetry! turns 0 true nil)]
      (is (= 2 (:total-turns summary)))
      (is (= 50 (:total-prompt-tokens summary)))
      (is (= 12 (:total-new-tokens summary))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec fold-stream-events-extracts-thinking-and-cache-tokens
  50
  (prop/for-all [in-toks (gen/choose 10 20000)
                 out-toks (gen/choose 10 8000)
                 think-toks (gen/choose 1 6000)
                 cache-toks (gen/choose 0 50000)
                 think-key (gen/elements [:thinking_tokens :reasoning_tokens :reasoningTokens])
                 cache-key (gen/elements [:cache_read_tokens :cache_read_input_tokens :cached_tokens])
                 reply-text (gen/not-empty gen/string-alphanumeric)]
                (let [step-ev {:event "step_update"
                               :step_update {:step_index 1
                                             :step_type "agent_response"
                                             :state "DONE"
                                             :usage {:input_tokens 50
                                                     :output_tokens 20
                                                     think-key think-toks
                                                     cache-key cache-toks}}}
                      result-auth {:event "result"
                                   :result {:status "SUCCESS"
                                            :response reply-text
                                            :num_turns 2
                                            :duration_seconds 4.25
                                            :usage {:input_tokens in-toks
                                                    :output_tokens out-toks
                                                    think-key think-toks
                                                    cache-key cache-toks
                                                    :total_tokens (+ in-toks out-toks)}}}
                      result-fallback {:event "result"
                                       :result {:status "SUCCESS"
                                                :response reply-text
                                                :usage {:input_tokens in-toks
                                                        :output_tokens out-toks
                                                        :total_tokens (+ in-toks out-toks)}}}
                      folded-auth (agy/fold-stream-events [step-ev result-auth])
                      folded-fb (agy/fold-stream-events [step-ev result-fallback])]
                  (and (= think-toks (:thinking-tokens folded-auth))
                       (= cache-toks (:cache-read-tokens folded-auth))
                       (= 2 (:num-turns folded-auth))
                       (= 4250 (:duration-ms folded-auth))
                       (= think-toks (:thinking-tokens folded-fb))
                       (= cache-toks (:cache-read-tokens folded-fb))))))

#_{:clj-kondo/ignore [:missing-docstring]}
(defspec fold-stream-events-dedups-step-index-and-emits-scrubbed-trace-events
  50
  (prop/for-all [tool-count (gen/choose 1 6)
                 think-toks (gen/choose 1 2000)
                 secret-suffix (gen/not-empty gen/string-alphanumeric)
                 reply-text (gen/not-empty gen/string-alphanumeric)]
                (let [secret-key (str "sk-or-v1-secret" secret-suffix "12345678")
                      invite-code (str "INV-TRKC-" secret-suffix)
                      tool-frames (mapcat
                                   (fn [idx]
                                     [{:event "step_update"
                                       :step_update {:step_index idx
                                                     :step_type "tool"
                                                     :state "ACTIVE"
                                                     :tool_name "run_command"
                                                     :tool_info {:name "run_command"
                                                                 :parameters {:CommandLine (str "echo " secret-key " --invite-code " invite-code)}}}}
                                      {:event "step_update"
                                       :step_update {:step_index idx
                                                     :step_type "tool"
                                                     :state "DONE"
                                                     :tool_name "run_command"
                                                     :duration_seconds 0.25
                                                     :tool_info {:name "run_command"
                                                                 :parameters {:CommandLine (str "sha256sum dist/app.cjs # " secret-key " --invite-code " invite-code)}}}}])
                                   (range 1 (inc tool-count)))
                      result-ev {:event "result"
                                 :result {:status "SUCCESS"
                                          :response reply-text
                                          :num_turns 2
                                          :usage {:input_tokens 500
                                                  :output_tokens 120
                                                  :thinking_tokens think-toks
                                                  :cache_read_tokens 300
                                                  :total_tokens 620}}}
                      folded (agy/fold-stream-events (conj (vec tool-frames) result-ev))
                      evs (:trace-events folded)
                      evs-str (pr-str evs)
                      sess0 (meta-harness/init-trace-session
                             {:agent-id "twin-agy"
                              :capabilities #{{:id :capability/traces :scope :subnet-only :subnet-id "bitecho.org/dev"}}}
                             {:scenario-id "agy-stream-check" :harness :agy :model "gemini-4-neon-low"})
                      sess-final (reduce meta-harness/record-trace-event sess0 evs)]
                  (and (= tool-count (:tool-calls folded))
                       (= tool-count (count (filter #(= :tool-call (:kind %)) evs)))
                       (= tool-count (count (filter #(= :tool-result (:kind %)) evs)))
                       (= 1 (count (filter #(= :thinking (:kind %)) evs)))
                       (= 1 (count (filter #(= :output (:kind %)) evs)))
                       (= (count evs) (count (:events sess-final)))
                       (not (str/includes? evs-str secret-key))
                       (not (str/includes? evs-str invite-code))
                       (str/includes? evs-str "sha256sum dist/app.cjs")
                       (meta-harness/verify-trace-chain? (:events sess-final) (:prev-hash sess-final))))))

(deftest harness-command-spec-agy-uses-stream-json-test
  (testing "mealy.meta.harness/harness-command-spec uses stream-json and -p= for :agy"
    (let [spec (meta-harness/harness-command-spec :agy {:prompt "hello" :model "gemini-4-neon-low" :workspace-path "/tmp"})]
      (is (true? (:ok? spec)))
      (is (some #{"stream-json"} (:argv spec)))
      (is (some #{"-p=hello"} (:argv spec))))))
