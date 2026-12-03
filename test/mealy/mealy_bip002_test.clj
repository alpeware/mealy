(ns mealy.mealy-bip002-test
  "Strict TDD (`clojure.test.check` + unit/process tests) for MEALY-BIP-002 Workstream 1:
   - Gate 1: 1:1 `[seat-id working-dir model]` streaming sessions + `stop-agy-session!` propagation
   - Gate 2: Pure `:turn-index` / `:initialized?` Turn 2+ delta-only framing in `agy/build-request`
   - Gate 4: `denied_actions` parsing in `agy/parse-response` and `bwrap/parse-agy-json-output`
   - Gate 5: Single canonical `supported-agy-models` (all 3 `gemini-4-neon-*` tiers, zero `argon`)
   - Gate 6: `bwrap` `~/.gemini` RW + profile masks + `antigravity-cli` overlay after `--ro-bind / /`"
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.runtime.jvm.process :as process]
            [mealy.sandbox.bwrap :as bwrap]
            [mealy.sandbox.policy :as policy])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (.toFile (Files/createTempDirectory "mealy-bip002-test" (into-array FileAttribute []))))

;; ---------------------------------------------------------------------------
;; Gate 5: Single Canonical supported-agy-models
;; ---------------------------------------------------------------------------

(deftest gate5-canonical-supported-agy-models-test
  (testing "policy/supported-agy-models and agy/supported-agy-models are identical, include all 3 neon tiers, exclude argon"
    (is (= policy/supported-agy-models agy/supported-agy-models))
    (doseq [m ["gemini-4-neon-low" "gemini-4-neon-medium" "gemini-4-neon-high"]]
      (is (contains? policy/supported-agy-models m) (str "missing " m))
      (is (true? (agy/valid-model? m)) (str "agy/valid-model? false for " m)))
    (doseq [retired ["gemini-4-argon-low" "gemini-4-argon-medium" "gemini-4-argon-high" "gemini-pro-orchestrator-argon"]]
      (is (not (contains? policy/supported-agy-models retired)) (str "retired model still present: " retired)))))

;; ---------------------------------------------------------------------------
;; Gate 2: Delta-Only Turn 2+ Framing Property
;; ---------------------------------------------------------------------------

(defspec ^{:doc "Gate 2: Turn 0 includes system + history; Turn 1+ (or :initialized? true) omits system and sends only latest delta."}
  prop-gate2-delta-only-turn2-framing
  40
  (prop/for-all [sys-text (gen/not-empty gen/string-alphanumeric)
                 turn1-text (gen/not-empty gen/string-alphanumeric)
                 turn2-text (gen/not-empty gen/string-alphanumeric)
                 turn-idx (gen/choose 1 20)]
                (let [sys-marker (str "SYS-" sys-text)
                      t1-marker (str "T1-" turn1-text)
                      t2-marker (str "T2-" turn2-text)
                      msgs [{:role "system" :content sys-marker}
                            {:role "user" :content t1-marker}
                            {:role "assistant" :content "ACK-T1"}
                            {:role "user" :content t2-marker}]
                      req0 (agy/build-request msgs {:model "gemini-4-neon-high"
                                                    :seat-id :axiom
                                                    :turn-index 0})
                      req-n (agy/build-request msgs {:model "gemini-4-neon-high"
                                                     :seat-id :axiom
                                                     :turn-index turn-idx})
                      req-init (agy/build-request msgs {:model "gemini-4-neon-high"
                                                        :seat-id :axiom
                                                        :initialized? true})]
                  (and (= :axiom (:seat-id req0))
                       (= :axiom (:seat-id req-n))
                       ;; Turn 0 includes system + history
                       (str/includes? (:prompt req0) sys-marker)
                       (str/includes? (:prompt req0) t1-marker)
                       ;; Turn 1+ omits system and prior turn history, keeping only latest user delta
                       (not (str/includes? (:prompt req-n) sys-marker))
                       (not (str/includes? (:prompt req-n) t1-marker))
                       (not (str/includes? (:prompt req-n) "ACK-T1"))
                       (str/includes? (:prompt req-n) t2-marker)
                       ;; :initialized? true matches :turn-index 1+
                       (= (:prompt req-n) (:prompt req-init))))))

;; ---------------------------------------------------------------------------
;; Gate 4: denied_actions Parsing (Streaming + One-Shot JSON)
;; ---------------------------------------------------------------------------

(deftest gate4-denied-actions-parsing-test
  (testing "agy/parse-response surfaces denied_actions from stream result frames"
    (let [events [{:event "step_update" :step_update {:step_type "tool" :state "DONE"}}
                  {:event "result"
                   :result {:status "SUCCESS"
                            :response "done"
                            :denied_actions [{:tool "run_command" :reason "auto-denied"}]
                            :usage {:input_tokens 120 :output_tokens 45}}}]
          parsed (agy/parse-response {:status 200 :body {:events events}})]
      (is (= "done" (:response parsed)))
      (is (= 1 (:tool-calls parsed)))
      (is (= [{:tool "run_command" :reason "auto-denied"}] (:denied-actions parsed)))
      (is (true? (:has-denied-actions? parsed)))))

  (testing "bwrap/parse-agy-json-output parses conversation_id, response, status, error, and denied_actions"
    (let [raw-json "{\"conversation_id\":\"conv-123\",\"status\":\"SUCCESS\",\"response\":\"hello\",\"denied_actions\":[{\"tool\":\"write_file\"}]}"
          parsed (bwrap/parse-agy-json-output raw-json)]
      (is (= "conv-123" (:conversation-id parsed)))
      (is (= "SUCCESS" (:status parsed)))
      (is (= "hello" (:response parsed)))
      (is (= [{:tool "write_file"}] (:denied-actions parsed)))
      (is (true? (:has-denied-actions? parsed))))))

;; ---------------------------------------------------------------------------
;; Gate 6: bwrap ~/.gemini RW + Profile Masks + antigravity-cli Overlay Order
;; ---------------------------------------------------------------------------

(defspec ^{:doc "Gate 6: bwrap argv binds ~/.gemini RW after --ro-bind / /, masks IDE/browser profiles, and overlays node-gemini-dir onto ~/.gemini/antigravity-cli."}
  prop-gate6-bwrap-gemini-mount-order
  30
  (prop/for-all [seat (gen/elements [:axiom :nexus :vector :lumen :simon])]
                (let [user-home "/home/testuser"
                      gemini-root (str user-home "/.gemini")
                      node-gem (str "/tmp/exp/nodes/" (name seat) "/gemini")
                      argv (policy/build-bwrap-command
                            {:mode :review
                             :user-home user-home
                             :nodes-root-dir "/tmp/exp/nodes"
                             :host-repo-dirs ["/home/testuser/src/alpeware/hive"]}
                            {:node-id seat
                             :model-type "gemini-4-neon-high"
                             :node-dir (str "/tmp/exp/nodes/" (name seat))
                             :workspace-dir (str "/tmp/exp/nodes/" (name seat) "/ws")
                             :gemini-dir node-gem}
                            ["agy" "--input-format" "stream-json" "--output-format" "stream-json"])
                      idx-of (fn [sub]
                               (first (keep-indexed
                                       (fn [i win] (when (= (vec win) sub) i))
                                       (partition (count sub) 1 argv))))
                      i-root (idx-of ["--ro-bind" "/" "/"])
                      i-gem-rw (idx-of ["--bind" gemini-root gemini-root])
                      i-mask-ide (idx-of ["--tmpfs" (str gemini-root "/antigravity")])
                      i-mask-browser (idx-of ["--tmpfs" (str gemini-root "/antigravity-browser-profile")])
                      i-cli-overlay (idx-of ["--bind" node-gem (str gemini-root "/antigravity-cli")])]
                  (and (some? i-root)
                       (some? i-gem-rw)
                       (some? i-mask-ide)
                       (some? i-mask-browser)
                       (some? i-cli-overlay)
                       (< i-root i-gem-rw)
                       (< i-gem-rw i-mask-ide)
                       (< i-gem-rw i-mask-browser)
                       (< i-gem-rw i-cli-overlay)
                       ;; Must NOT mount oauth-token --ro-bind
                       (not-any? #(= "--ro-bind" (first %))
                                 (filter #(str/includes? (str (second %)) "oauth")
                                         (partition 2 1 argv)))))))

;; ---------------------------------------------------------------------------
;; Gate 1: 1:1 Process-Per-Twin & stop-agy-session! Propagation
;; ---------------------------------------------------------------------------

(deftest gate1-one-to-one-seat-process-isolation-and-stop-test
  (testing "Two twin seats sharing the exact same working-dir and model get distinct 1:1 processes and stop cleanly by :seat-id"
    (let [dir (temp-dir)
          mock-cmd ["python3" "-u" "-c"
                    (str "import os, sys, json\n"
                         "pid = os.getpid()\n"
                         "for line in sys.stdin:\n"
                         "  line = line.strip()\n"
                         "  if not line: continue\n"
                         "  msg = json.loads(line).get('message', {}).get('content', '')\n"
                         "  print(json.dumps({'event':'result','result':{'status':'SUCCESS','response':f'pid={pid};msg={msg}'}}), flush=True)\n")]
          wdir (.getAbsolutePath dir)
          model "gemini-4-neon-high"
          req-a (-> (agy/build-request "hello-a" {:seat-id :axiom :working-dir wdir :model model :turn-index 0})
                    (assoc :command mock-cmd))
          req-b (-> (agy/build-request "hello-b" {:seat-id :vector :working-dir wdir :model model :turn-index 0})
                    (assoc :command mock-cmd))]
      (try
        (let [res-a (process/send-agy-turn! req-a)
              res-b (process/send-agy-turn! req-b)
              pa (:response (agy/parse-response {:status 200 :body res-a}))
              pb (:response (agy/parse-response {:status 200 :body res-b}))
              pid-a (second (re-find #"pid=(\d+)" pa))
              pid-b (second (re-find #"pid=(\d+)" pb))]
          (is (some? pid-a))
          (is (some? pid-b))
          ;; Distinct OS processes even with identical working-dir + model!
          (is (not= pid-a pid-b))
          (is (= [:axiom wdir model] (:session-key res-a)))
          (is (= [:vector wdir model] (:session-key res-b)))
          ;; Stopping seat :axiom by map with :seat-id does not stop seat :vector
          (process/stop-agy-session! {:seat-id :axiom :working-dir wdir :model model})
          (let [res-b2 (process/send-agy-turn!
                        (-> (agy/build-request "second-b" {:seat-id :vector :working-dir wdir :model model :turn-index 1})
                            (assoc :command mock-cmd)))
                pb2 (:response (agy/parse-response {:status 200 :body res-b2}))]
            (is (= pid-b (second (re-find #"pid=(\d+)" pb2))))))
        (finally
          (process/stop-all-agy-sessions!))))))
