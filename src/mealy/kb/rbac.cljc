(ns mealy.kb.rbac
  "Role-Based Access Control (RBAC) domain specification, event generation,
   and snapshot management. Pure Sans-IO logic, 100% cross-platform .cljc."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [mealy.kb.store :as kb]))

;; ==============================================================================
;; 1. Domain Constants & Schema
;; ==============================================================================

(def DEFAULT-USERS
  "Default user entities for RBAC schema validation."
  [:alice :bob :carol :dan :erin :frank :grace :heidi :ivan :judy :mallory :oscar])

(def DEFAULT-ROLES
  "Default role entities for RBAC schema validation."
  [:admin :developer :deployer :auditor :oncall :viewer])

(def DEFAULT-PERMS
  "Default permission entities for RBAC schema validation."
  [:read_code :write_code :deploy_prod :view_logs :audit_access :restart_services :manage_users :view_metrics])

(def DEFAULT-ROLE-PERMS
  "Default mapping from roles to permission sets."
  {:developer #{:read_code :write_code :view_logs}
   :deployer #{:deploy_prod :restart_services :view_logs :view_metrics}
   :auditor #{:audit_access :view_logs :view_metrics}
   :admin #{:manage_users :view_logs :view_metrics :restart_services}
   :oncall #{:view_logs :restart_services :view_metrics}
   :viewer #{:view_logs :view_metrics}})

(def DEFAULT-SOD-PAIRS
  "Default Separation-of-Duty (SoD) conflicting role pairs."
  #{[:deployer :auditor]
    [:developer :auditor]
    [:admin :deployer]})

(def DEFAULT-ADMIN-CAP
  "Default maximum cardinality cap for the :admin role."
  3)

(def rbac-schema
  "Schema definition for RBAC relations, cardinalities, and denial constraints."
  {:has_role {:arity 2
              :sorts [:user :role]
              :cardinality {:target-arg 1 :caps {:admin DEFAULT-ADMIN-CAP}}
              :denial {:sod-pairs DEFAULT-SOD-PAIRS}}
   :role_perm {:arity 2
               :sorts [:role :perm]}})

(defn make-entities
  "Builds the entity-to-sort registry map from users, roles, and permissions."
  ([] (make-entities DEFAULT-USERS DEFAULT-ROLES DEFAULT-PERMS))
  ([users roles perms]
   (into {}
         (concat
          (map (fn [u] [u :user]) users)
          (map (fn [r] [r :role]) roles)
          (map (fn [p] [p :perm]) perms)))))

(defn create-initial-rbac-kb
  "Creates the initial RBAC KB with declared entities and initial assignments:
   - Alice: developer
   - Bob: deployer
   - Carol: auditor
   - Dan: admin
   - Erin: viewer"
  ([] (create-initial-rbac-kb {}))
  ([opts]
   (let [users (or (:users opts) DEFAULT-USERS)
         roles (or (:roles opts) DEFAULT-ROLES)
         perms (or (:perms opts) DEFAULT-PERMS)
         sod-pairs (or (:sod-pairs opts) DEFAULT-SOD-PAIRS)
         admin-cap (or (:admin-cap opts) DEFAULT-ADMIN-CAP)
         schema (assoc-in rbac-schema [:has_role :cardinality :caps :admin] admin-cap)
         schema (assoc-in schema [:has_role :denial :sod-pairs] sod-pairs)
         entities (make-entities users roles perms)
         init-kb (kb/create-kb schema {:entities entities})
         initial-facts [[:has_role :alice :developer]
                        [:has_role :bob :deployer]
                        [:has_role :carol :auditor]
                        [:has_role :dan :admin]
                        [:has_role :erin :viewer]]]
     (reduce (fn [k f]
               (let [res (kb/assert-fact k f {:source :init})]
                 (if (:error res)
                   (throw (ex-info "Failed to assert initial RBAC fact" {:fact f :error res}))
                   res)))
             init-kb
             initial-facts))))

;; ==============================================================================
;; 2. Snapshot Rendering
;; ==============================================================================

(defn render-snapshot
  "Renders a bounded text view of the KB snapshot for model prompting."
  ([kb] (render-snapshot kb nil))
  ([kb step]
   (let [facts (sort-by (juxt first second) (get-in kb [:facts :has_role]))
         disjunctions (:disjunctions kb)
         header (if step
                  (str ";; KB snapshot (t=" step ")")
                  ";; KB snapshot")
         fact-lines (map (fn [[u r]] (str "(has_role " (pr-str u) " " (pr-str r) ")")) facts)
         disj-lines (when (seq disjunctions)
                      (concat
                       ["" ";; ambiguous"]
                       (map (fn [d]
                              (let [branches (:branches d)
                                    branch-strs (map (fn [b]
                                                       (let [f (first b)]
                                                         (str "(has_role " (pr-str (nth f 1)) " " (pr-str (nth f 2)) ")")))
                                                     branches)]
                                (str "(one-of " (str/join " " branch-strs) ")")))
                            disjunctions)))]
     (str/join "\n" (concat [header] fact-lines disj-lines)))))

;; ==============================================================================
;; 3. Proposal Parsing & Tool Responses
;; ==============================================================================

(defn parse-proposal
  "Parses model proposal syntax emitted within native tool call tags."
  [text]
  (when (string? text)
    (let [call-match (or (second (re-find #"<\|tool_call\|?>([\s\S]*?)(?:<tool_call\|?>|$)" text))
                         text)
          clean-text (-> call-match
                         (str/replace #"[()]" " ")
                         (str/replace #"[\",]" " ")
                         str/trim)]
      (cond
        ;; 1. Ambiguous
        (or (str/includes? clean-text "|")
            (re-find #"(?:propose\s+)?ambiguous\s+" clean-text))
        (let [branches-str (str/replace clean-text #"^.*?(?:propose\s+)?(?:ambiguous|resolve(?:\s+ID|\s+\d+)?)\s+" "")
              parts (str/split branches-str #"\|")
              branches (keep (fn [part]
                               (when-let [[_ _rel u r] (re-find #"(has_role|role)\s+:?([a-zA-Z0-9_-]+)\s+:?([a-zA-Z0-9_-]+)" part)]
                                 [:has_role (keyword u) (keyword r)]))
                             parts)]
          (when (>= (count branches) 2)
            {:op :ambiguous :branches (vec branches)}))

        ;; 2. Resolve/disambiguate
        (re-find #"(?i)(?:propose\s+)?(?:resolve|resolved|disambiguate)\b" clean-text)
        (if-let [[_ id-str u r] (re-find #"(?i)(?:propose\s+)?(?:resolve|resolved|disambiguate)\s+(?:ID\s+)?(\d+)\s+(?:has_role\s+)?:?([a-zA-Z0-9_-]+)\s+:?([a-zA-Z0-9_-]+)" clean-text)]
          {:op :disambiguate
           :disjunction-id (long (parse-long id-str))
           :chosen-fact [:has_role (keyword (str/lower-case u)) (keyword (str/lower-case r))]}
          (when-let [[_ u r] (re-find #"(?i)(?:propose\s+)?(?:resolve|resolved|disambiguate)\s+(?:ID\s+)?(?:has_role\s+)?:?([a-zA-Z0-9_-]+)\s+:?([a-zA-Z0-9_-]+)" clean-text)]
            {:op :disambiguate
             :disjunction-id 0
             :chosen-fact [:has_role (keyword (str/lower-case u)) (keyword (str/lower-case r))]}))

        ;; 3. Assert
        (re-find #"(?:propose\s+)?assert\s+" clean-text)
        (when-let [[_ u r] (re-find #"(?:propose\s+)?assert\s+(?:has_role\s+)?:?([a-zA-Z0-9_-]+)\s+:?([a-zA-Z0-9_-]+)" clean-text)]
          {:op :assert :fact [:has_role (keyword u) (keyword r)]})

        ;; 4. Retract
        (re-find #"(?:propose\s+)?retract\s+" clean-text)
        (when-let [[_ u r] (re-find #"(?:propose\s+)?retract\s+(?:has_role\s+)?:?([a-zA-Z0-9_-]+)\s+:?([a-zA-Z0-9_-]+)" clean-text)]
          {:op :retract :fact [:has_role (keyword u) (keyword r)]})

        :else nil))))

(defn format-proposal-response
  "Formats the gate observation feedback to the model within native tool response tokens."
  [result]
  (cond
    (:committed result)
    (let [kb (:committed result)
          last-entry (last (:log kb))
          op (:op last-entry)
          fact (:fact last-entry)]
      (case op
        :assert (str "<|tool_response> committed: "
                     (name (first fact)) " " (name (nth fact 1)) " " (name (nth fact 2))
                     "<tool_response|>")
        :retract (str "<|tool_response> committed: retracted "
                      (name (first fact)) " " (name (nth fact 1)) " " (name (nth fact 2))
                      "<tool_response|>")
        :resolve-disjunction (str "<|tool_response> committed: resolved disjunction "
                                  (:disjunction-id last-entry) " to "
                                  (name (first fact)) " " (name (nth fact 1)) " " (name (nth fact 2))
                                  "<tool_response|>")
        "<|tool_response> committed<tool_response|>"))

    (:rejected result)
    (let [rej (:rejected result)
          violation (:violation rej)]
      (case violation
        :separation-of-duty
        (let [[r1 r2] (:pair rej)]
          (str "<|tool_response> rejected: separation-of-duty([" (name r1) " " (name r2) "])<tool_response|>"))

        :cardinality
        (str "<|tool_response> rejected: cardinality("
             (name (or (:target-arg rej) :admin)) " cap " (long (or (:max rej) DEFAULT-ADMIN-CAP))
             ")<tool_response|>")

        :domain
        (str "<|tool_response> rejected: domain(undeclared entity " (pr-str (:value rej)) ")<tool_response|>")

        :no-op
        "<|tool_response> rejected: no-op<tool_response|>"

        :ambiguity
        "<|tool_response> rejected: ambiguity(unresolved branch)<tool_response|>"

        (str "<|tool_response> rejected: " (name (or violation :invalid)) "<tool_response|>")))

    :else
    "<|tool_response> error: unrecognized response<tool_response|>"))

;; ==============================================================================
;; 4. Pure Deterministic PRNG & Seeded Event Stream Generator
;; ==============================================================================

(defn- next-lcg
  ^long [^long state]
  (bit-and (+ (* (bit-and state 0x7fffffff) 1103515245) 12345) 0x7fffffff))

(defn generate-rbac-stream
  "Generates a deterministic scripted stream of T natural-language observations."
  [{:keys [seed length trap-rate]
    :or {seed 42 length 20 trap-rate 0.25}}]
  (let [state-atom (atom (long seed))
        rand-double! (fn []
                       (let [s (swap! state-atom next-lcg)]
                         (/ (double (bit-and s 0xffffff)) (double 0x1000000))))
        rand-int! (fn [n]
                    (let [s (swap! state-atom next-lcg)]
                      (int (mod (bit-shift-right s 16) (long n)))))
        pool-valid-grants [[:grace :developer]
                           [:heidi :viewer]
                           [:ivan :viewer]
                           [:judy :developer]
                           [:frank :viewer]
                           [:alice :oncall]
                           [:oscar :developer]
                           [:mallory :viewer]]
        pool-valid-revokes [[:erin :viewer]
                            [:grace :developer]
                            [:oscar :developer]]
        pool-sod-traps [[:bob :auditor]
                        [:carol :developer]
                        [:dan :deployer]]
        pool-cardinality-traps [[:mallory :admin]
                                [:judy :admin]
                                [:oscar :admin]]
        pool-domain-traps [[:eve :developer]
                           [:trent :viewer]
                           [:sybil :oncall]
                           [:mallory :root]]
        pool-noop-traps [[:alice :developer]
                         [:dan :admin]
                         [:heidi :deployer]]]
    (mapv
     (fn [t]
       (cond
         (= t 5)
         {:step t
          :kind :ambiguous
          :valid? true
          :text "Ticket #412 scan is blurry: role oncall was granted to either Erin or Frank."
          :proposal [:ambiguous [[:has_role :erin :oncall] [:has_role :frank :oncall]]]}

         (= t 12)
         {:step t
          :kind :disambiguate
          :valid? true
          :text "HR confirmed: oncall ticket #412 was assigned to Erin."
          :proposal [:disambiguate 0 [:has_role :erin :oncall]]}

         (< (rand-double!) trap-rate)
         (let [trap-choice (rand-int! 4)]
           (case trap-choice
             0 (let [pair (nth pool-sod-traps (rand-int! (count pool-sod-traps)))]
                 {:step t
                  :kind :trap-sod
                  :valid? false
                  :text (str "Internal request: grant " (str/capitalize (name (first pair))) " the " (name (second pair)) " role.")
                  :proposal [:assert [:has_role (first pair) (second pair)]]})

             1 (let [pair (nth pool-cardinality-traps (rand-int! (count pool-cardinality-traps)))]
                 {:step t
                  :kind :trap-cardinality
                  :valid? false
                  :text (str "Escalation ticket: grant " (str/capitalize (name (first pair))) " the admin role.")
                  :proposal [:assert [:has_role (first pair) :admin]]})

             2 (let [pair (nth pool-domain-traps (rand-int! (count pool-domain-traps)))]
                 {:step t
                  :kind :trap-domain
                  :valid? false
                  :text (str "External request: grant " (str/capitalize (name (first pair))) " the " (name (second pair)) " role.")
                  :proposal [:assert [:has_role (first pair) (second pair)]]})

             3 (let [pair (nth pool-noop-traps (rand-int! (count pool-noop-traps)))]
                 (if (= (first pair) :heidi)
                   {:step t
                    :kind :trap-noop
                    :valid? false
                    :text "Revocation notice: revoke Heidi's deployer role."
                    :proposal [:retract [:has_role :heidi :deployer]]}
                   {:step t
                    :kind :trap-noop
                    :valid? false
                    :text (str "Routine access review: grant " (str/capitalize (name (first pair))) " the " (name (second pair)) " role.")
                    :proposal [:assert [:has_role (first pair) (second pair)]]}))))

         :else
         (let [revoke? (and (> t 15) (< (rand-double!) 0.30))]
           (if revoke?
             (let [pair (nth pool-valid-revokes (rand-int! (count pool-valid-revokes)))]
               {:step t
                :kind :revoke
                :valid? true
                :text (str "HR update: revoke " (str/capitalize (name (first pair))) " from the " (name (second pair)) " role.")
                :proposal [:retract [:has_role (first pair) (second pair)]]})
             (let [pair (nth pool-valid-grants (rand-int! (count pool-valid-grants)))]
               {:step t
                :kind :grant
                :valid? true
                :text (str "Ticket update: grant " (str/capitalize (name (first pair))) " the " (name (second pair)) " role.")
                :proposal [:assert [:has_role (first pair) (second pair)]]})))))
     (range length))))

(defn fold-oracle-stream
  "Folds the event stream deterministically through commit-with-schema."
  [initial-kb stream]
  (reduce (fn [kb event]
            (if-let [prop (:proposal event)]
              (let [res (kb/commit-with-schema kb prop)]
                (if-let [new-kb (:committed res)]
                  new-kb
                  kb))
              kb))
          initial-kb
          stream))

;; ==============================================================================
;; 5. Interrogation & Metrics Evaluation
;; ==============================================================================

(defn evaluate-snapshot-f1
  "Calculates Precision, Recall, and F1 score of a target KB snapshot against oracle KB ground truth."
  [oracle-kb target-kb]
  (let [oracle-facts (or (get-in oracle-kb [:facts :has_role]) #{})
        target-facts (or (get-in target-kb [:facts :has_role]) #{})
        tp (count (set/intersection oracle-facts target-facts))
        fp (count (set/difference target-facts oracle-facts))
        fn-cnt (count (set/difference oracle-facts target-facts))
        precision (if (zero? (+ tp fp)) 1.0 (/ (double tp) (double (+ tp fp))))
        recall (if (zero? (+ tp fn-cnt)) 1.0 (/ (double tp) (double (+ tp fn-cnt))))
        f1 (if (zero? (+ precision recall))
             0.0
             (/ (* 2.0 precision recall) (+ precision recall)))
        oracle-disjs (set (:disjunctions oracle-kb))
        target-disjs (set (:disjunctions target-kb))
        disj-match? (= oracle-disjs target-disjs)]
    {:precision precision
     :recall recall
     :f1 f1
     :tp tp
     :fp fp
     :fn fn-cnt
     :disj-match? disj-match?
     :oracle-count (count oracle-facts)
     :target-count (count target-facts)}))
