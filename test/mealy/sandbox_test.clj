(ns mealy.sandbox-test
  "Strict TDD generative (`clojure.test.check`) tests for `mealy.sandbox.policy`
   (`:review` read-only & `:implement` disposable-copy `bwrap` invariants) and
   model-based command-sequence tests for `mealy.sandbox.session` (Rule 1, 4, 5)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.sandbox.policy :as policy]
            [mealy.sandbox.session :as session]))

(def ^:private gen-seat-kw
  (gen/elements [:simon :axiom :nexus :vector :lumen]))

(def ^:private gen-model
  (gen/elements (vec policy/supported-agy-models)))

(defspec ^{:doc "Property: :review bwrap argv enforces --ro-bind / /, masks sensitive dirs, and never mounts host repos writable."}
  prop-readonly-bwrap-policy
  40
  (prop/for-all [seat gen-seat-kw
                 model gen-model]
                (let [exp-ctx {:mode :review
                               :user-home "/home/testuser"
                               :nodes-root-dir "/tmp/exp/nodes"
                               :host-repo-dirs ["/home/testuser/src/alpeware/bitecho"
                                                "/home/testuser/src/alpeware/hive"]
                               :bootstrap "https://bitecho.org/devnet/bootstrap.txt"}
                      node-ctx {:node-id seat
                                :model-type model
                                :node-dir (str "/tmp/exp/nodes/" (name seat))
                                :workspace-dir (str "/tmp/exp/nodes/" (name seat) "/ws")
                                :gemini-dir (str "/tmp/exp/nodes/" (name seat) "/gemini")
                                :resolv-conf-path "/tmp/exp/resolv.conf"
                                :nsswitch-conf-path "/tmp/exp/nsswitch.conf"
                                :hosts-path "/tmp/exp/hosts"}
                      argv (policy/build-bwrap-command exp-ctx node-ctx ["agy" "--mode" "headless" "-m" model])
                      pairs (partition 2 1 argv)]
                  (and (= "bwrap" (first argv))
                       (some #(= ["--ro-bind" "/"] (vec %)) pairs)
                       (some #(= "--unshare-pid" %) argv)
                       (some #(= "--die-with-parent" %) argv)
                       (some #(= ["--tmpfs" "/home/testuser/.ssh"] (vec %)) pairs)
                       (some #(= ["--tmpfs" "/home/testuser/.cache"] (vec %)) pairs)
                       ;; Real host repos must NEVER be bound writable (--bind)
                       (not-any? #(= ["--bind" "/home/testuser/src/alpeware/bitecho"] (vec %)) pairs)
                       (not-any? #(= ["--bind" "/home/testuser/src/alpeware/hive"] (vec %)) pairs)))))

(defspec ^{:doc "Property: :implement bwrap argv binds only disposable copy writable and masks real host repos with --tmpfs."}
  prop-implement-disposable-copy-policy
  30
  (prop/for-all [seat gen-seat-kw]
                (let [copy-dir (str "/tmp/exp/copies/" (name seat))
                      exp-ctx {:mode :implement
                               :user-home "/home/testuser"
                               :nodes-root-dir "/tmp/exp/nodes"
                               :host-repo-dirs ["/home/testuser/src/alpeware/bitecho"
                                                "/home/testuser/src/alpeware/hive"]}
                      node-ctx {:node-id seat
                                :node-dir (str "/tmp/exp/nodes/" (name seat))
                                :workspace-dir (str "/tmp/exp/nodes/" (name seat) "/ws")
                                :disposable-copy-dir copy-dir
                                :gemini-dir (str "/tmp/exp/nodes/" (name seat) "/gemini")
                                :resolv-conf-path "/tmp/exp/resolv.conf"
                                :nsswitch-conf-path "/tmp/exp/nsswitch.conf"
                                :hosts-path "/tmp/exp/hosts"}
                      argv (policy/build-bwrap-command exp-ctx node-ctx ["agy" "--mode" "headless"])
                      pairs (partition 2 1 argv)]
                  (and (some #(= ["--bind" copy-dir] (vec %)) pairs)
                       (some #(= ["--tmpfs" "/home/testuser/src/alpeware/bitecho"] (vec %)) pairs)
                       (some #(= ["--tmpfs" "/home/testuser/src/alpeware/hive"] (vec %)) pairs)
                       (not-any? #(= ["--bind" "/home/testuser/src/alpeware/bitecho"] (vec %)) pairs)))))

(def ^:private gen-session-cmd
  (gen/one-of
   [(gen/return {:event :start})
    (gen/return {:event :started :gen-offset 0})
    (gen/return {:event :turn-request :prompt "Review BIP"})
    (gen/fmap (fn [offset] {:event :turn-response :gen-offset offset :text "CONSENT"})
              (gen/elements [-2 -1 0]))
    (gen/fmap (fn [offset] {:event :timeout :gen-offset offset})
              (gen/elements [-1 0]))
    (gen/return {:event :close})]))

(defspec ^{:doc "Property: Model-based command-sequence test on mealy.sandbox.session/transition (Rule 4/5: single generation authority, zero silent stale drops)."}
  prop-sandbox-session-lifecycle-model
  40
  (prop/for-all [cmds (gen/vector gen-session-cmd 1 25)]
                (let [init-s (session/init-session :vector "gemini-4-carbon-high")]
                  (loop [s init-s
                         remaining cmds
                         ok? true]
                    (if (or (not ok?) (empty? remaining))
                      ok?
                      (let [cmd (first remaining)
                            cur-gen (:generation s)
                            ev (if (contains? cmd :gen-offset)
                                 (assoc (dissoc cmd :gen-offset)
                                        :generation (max 0 (+ cur-gen (:gen-offset cmd))))
                                 cmd)
                            stale? (and (contains? ev :generation)
                                        (< (:generation ev) cur-gen))
                            [s' effects] (session/transition s ev)
                            diag-effects (filter #(= :diagnose (first %)) effects)
                            inv-ok? (and (>= (:generation s') cur-gen)
                                         (if stale?
                                           (and (pos? (count diag-effects))
                                                (> (:dropped s') (:dropped s)))
                                           true))]
                        (recur s' (rest remaining) (and ok? inv-ok?))))))))

(deftest test-dns-allowlist-and-config-validation
  (testing "Domain normalization, allowlist matching, and experiment validation"
    (is (true? (policy/domain-allowed? "api.anthropic.com." ["anthropic.com"])))
    (is (false? (policy/domain-allowed? "evil.example.com" ["anthropic.com" "googleapis.com"])))
    (is (:ok? (policy/validate-experiment-config
               {:experiment-id "run-1"
                :nodes [{:node-id :vector
                         :parent-id :genesis-custody
                         :start-balance 1000
                         :model-type "gemini-4-carbon-high"
                         :initial-prompt "You are Vector."
                         :dns-allow-list ["googleapis.com"]}]})))))
