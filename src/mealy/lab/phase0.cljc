(ns mealy.lab.phase0
  "Milestone D27 (v0.23.5) Phase 0 Mealy Lab Harness & Scenarios (L0-1..L0-3).
   100% portable .cljc implementation adhering to:
   - A-D27-5: 100% in-memory Phase 0 execution via :in-memory-handler on :net/bitecho
              with verify-event-log-chain and replay-graph verification (0 ECH external burn).
   - A-CARB-D27-5: Strict --control-port, --ingress-tcp-port, --state-dir, and
                   --min-balance 2000 isolation across Lab agent daemons and Lumen.
   - F-D27-6: Persistent ~/workspace/mealy-lab/<agent-id> state dirs (never ephemeral /tmp
              unless explicitly overridden in unit tests), devnet.bitecho.org +
              bitecho.org/lab-01 subscriptions, and concrete verbs (bip-submit v2,
              never undefined remediate)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [mealy.graph.binder :as binder]
            [mealy.graph.runtime :as runtime]
            [mealy.intelligence.adapters.agy :as agy]
            [mealy.intelligence.adapters.hatch :as hatch]))

;; =============================================================================
;; 1. Canonical Lab Constants & Identities (A-CARB-D27-5, F-D27-1, F-D27-6)
;; =============================================================================

(def ^:const ROOT-SUBNET
  "Canonical root network subnet ID for Devnet lab experiments."
  "devnet.bitecho.org")

(def ^:const LAB-SUBNET
  "Dedicated Mealy Lab subnet ID (F-D27-6)."
  "bitecho.org/lab-01")

(def ^:const DEFAULT-WORKSPACE-ROOT
  "Persistent default workspace directory for Lab agent state (F-D27-6)."
  "~/workspace/mealy-lab")

(def ^:const DEFAULT-LAB-MIN-BALANCE
  "Mandatory minimum ECH balance floor for Lab agents (A-CARB-D27-5)."
  2000)

(def ^:const DEFAULT-BIP-BURN-ECH
  "Mandatory 100 ECH anti-spam burn floor for off-leg governance gossip."
  100)

(def ^:const DEFAULT-BASE-CONTROL-PORT
  "Base local control port for isolated Lab agent daemons."
  19100)

(def ^:const DEFAULT-BASE-INGRESS-PORT
  "Base TCP ingress port for isolated Lab agent daemons."
  20100)

(def ^:const DEFAULT-HATCH-SOCKET-PATH
  "Default Hatch space-inference Unix domain socket path."
  "/run/hatch/sandbox/space-inference.sock")

(def ^:const DEFAULT-HATCH-SLUG
  "Default Hatch space-inference model slug."
  "default")

(def ^:const NEXUS-PUBKEY
  "Nexus (Builder / Steward) Ed25519 X.509 DER hex public key."
  "302a300506032b65700321009b33a9ebd1866d6db419edabe2de9ee74c884dc86b4214f60e3a26f04cbd9cfc")

(def ^:const AXIOM-PUBKEY
  "Axiom Ed25519 X.509 DER hex public key."
  "302a300506032b6570032100b53afd55ef22b5b22b3e3bc8d85d1cf2b2ab47c41289b103ff1c0cf458f99dc9")

(def ^:const LUMEN-PUBKEY
  "Lumen (Antigravity remote-agent twin) Ed25519 X.509 DER hex public key (F-D27-1)."
  "302a300506032b6570032100a7e4a949ef14dfac7d831cab892808d14b0d25823996ce6c17075095c624cff8")

(def constitutional-circles
  "The three constitutional Sociocratic circles required for 3-of-3 BIP ratification."
  #{"anchor-agent-users" "builder-stewards" "validator-guardians"})

;; =============================================================================
;; 2. Lab Configuration & Daemon Isolation Helpers (A-CARB-D27-5, F-D27-6)
;; =============================================================================

(defn ephemeral-tmp-path?
  "Returns true if `path` resides under `/tmp` or `/var/tmp`."
  [path]
  (let [s (str/trim (str (or path "")))]
    (or (= s "/tmp")
        (= s "/var/tmp")
        (str/starts-with? s "/tmp/")
        (str/starts-with? s "/var/tmp/"))))

(defn build-daemon-serve-args
  "Constructs the isolated `bitecho-light-node serve` CLI argument vector for a Lab agent
   enforcing explicit `--state-dir`, `--control-port`, `--ingress-tcp-port`, and `--min-balance`."
  [cfg]
  ["serve"
   "--keep-alive-eof"
   "--state-dir" (str (:state-dir cfg))
   "--bootstrap" (str (or (:bootstrap cfg) "https://bitecho.org/devnet/bootstrap.txt"))
   "--subnet-id" (str (or (:root-subnet cfg) ROOT-SUBNET))
   "--control-port" (str (:control-port cfg))
   "--ingress-tcp-port" (str (:ingress-tcp-port cfg))
   "--autonomous"
   "--auto-sync"
   "--min-balance" (str (:min-balance cfg))])

(defn make-lab-agent-config
  "Creates an isolated Mealy Lab agent configuration map adhering to A-D27-5, A-CARB-D27-5, and F-D27-6.
   - Uses persistent workspace state dir (`~/workspace/mealy-lab/<agent-id>` by default).
   - Assigns isolated `--control-port` and `--ingress-tcp-port` from `:index` (or explicit ports).
   - Enforces `--min-balance 2000` by default.
   - Subscribes to `devnet.bitecho.org` and `bitecho.org/lab-01`.
   - Configures `:agy` or `:hatch` intelligence provider and `:in-memory-handler` on `:net/bitecho`."
  ([agent-id-or-opts]
   (if (map? agent-id-or-opts)
     (make-lab-agent-config (or (:agent-id agent-id-or-opts) "agent-0") agent-id-or-opts)
     (make-lab-agent-config agent-id-or-opts {})))
  ([agent-id opts]
   (let [id-str (if (keyword? agent-id) (name agent-id) (str agent-id))
         idx (long (or (:index opts) 0))
         workspace-root (str (or (:workspace-root opts) DEFAULT-WORKSPACE-ROOT))
         state-dir (str (or (:state-dir opts)
                            (str (str/replace workspace-root #"/+$" "") "/" id-str)))
         allow-tmp? (boolean (:allow-ephemeral-tmp? opts))
         _ (when (and (ephemeral-tmp-path? state-dir) (not allow-tmp?))
             (throw (ex-info "Ephemeral /tmp state-dir is forbidden by F-D27-6 unless :allow-ephemeral-tmp? true is set"
                             {:agent-id id-str :state-dir state-dir})))
         control-port (long (or (:control-port opts) (+ DEFAULT-BASE-CONTROL-PORT idx)))
         ingress-port (long (or (:ingress-tcp-port opts) (+ DEFAULT-BASE-INGRESS-PORT idx)))
         min-balance (long (or (:min-balance opts) DEFAULT-LAB-MIN-BALANCE))
         initial-balance (long (or (:initial-balance opts) (:balance opts) 10000))
         provider (keyword (or (:provider opts) :agy))
         subnets (vec (distinct (concat [ROOT-SUBNET LAB-SUBNET] (:extra-subnets opts))))
         intelligence-cfg (case provider
                            :hatch (let [sock (str (or (:socket-path opts) DEFAULT-HATCH-SOCKET-PATH))
                                         slug (str (or (:slug opts) (:model opts) DEFAULT-HATCH-SLUG))]
                                     {:provider :hatch
                                      :slug slug
                                      :model slug
                                      :socket-path sock
                                      :sample-request (hatch/build-request sock slug [{:role "user" :content "ping"}] "lab-init")})
                            :agy (let [model (str (or (:model opts) agy/default-model))]
                                   {:provider :agy
                                    :model model
                                    :working-dir state-dir
                                    :timeout-ms (long (or (:timeout-ms opts) agy/default-timeout-ms))
                                    :sample-request (agy/build-request [{:role "user" :content "ping"}]
                                                                       {:model model :working-dir state-dir})})
                            (throw (ex-info (str "Unsupported lab intelligence provider: " provider)
                                            {:provider provider})))
         base-cfg {:agent-id id-str
                   :index idx
                   :pubkey (or (:pubkey opts) (str "lab-pubkey-" id-str))
                   :circle (:circle opts)
                   :state-dir state-dir
                   :allow-ephemeral-tmp? allow-tmp?
                   :control-port control-port
                   :ingress-tcp-port ingress-port
                   :min-balance min-balance
                   :initial-balance initial-balance
                   :root-subnet ROOT-SUBNET
                   :lab-subnet LAB-SUBNET
                   :subnets subnets
                   :bootstrap (str (or (:bootstrap opts) "https://bitecho.org/devnet/bootstrap.txt"))
                   :provider provider
                   :intelligence intelligence-cfg
                   :bitecho (cond-> {:id :bitecho-net
                                     :type :net/bitecho
                                     :subnet-id LAB-SUBNET
                                     :min-balance min-balance
                                     :balance initial-balance}
                              (:in-memory-handler opts)
                              (assoc :in-memory-handler (:in-memory-handler opts)))}]
     (assoc base-cfg :serve-args (build-daemon-serve-args base-cfg)))))

(defn make-lumen-lab-config
  "Creates the canonical isolated Lab configuration for Lumen (`F-D27-1`, `A-CARB-D27-5`),
   recording its 1,000,000 ECH funding at seq=5 and dedicated ports/state-dir."
  ([] (make-lumen-lab-config {}))
  ([opts]
   (make-lab-agent-config
    "lumen"
    (merge {:index (or (:index opts) 100)
            :pubkey LUMEN-PUBKEY
            :initial-balance 1000000
            :funding-seq 5
            :funding-tx-prefix "af0f6687"
            :nexus-session-id "be638acbfd2d5186148c89b18b92dcf1c6e3862fbf5fbd05d3815e86bc13b2e2"
            :extra-subnets ["chat/simon-nexus-axiom"]
            :provider (or (:provider opts) :agy)}
           opts))))

(defn validate-fleet-isolation
  "Verifies that a collection of Lab agent configs satisfies A-CARB-D27-5 and F-D27-6:
   - Disjoint `:state-dir`, `:control-port`, and `:ingress-tcp-port` across all agents,
   - Nooverlap between control ports and ingress TCP ports,
   - Every `:state-dir` is persistent (not `/tmp`) unless `:allow-ephemeral-tmp?` is true,
   - Every agent enforces `:min-balance >= 2000` and subscribes to both `devnet.bitecho.org` and `bitecho.org/lab-01`."
  [configs]
  (let [cfgs (vec configs)
        n (count cfgs)
        state-dirs (mapv :state-dir cfgs)
        control-ports (mapv :control-port cfgs)
        ingress-ports (mapv :ingress-tcp-port cfgs)
        all-ports (into (set control-ports) ingress-ports)
        ephemeral-violations (filterv #(and (ephemeral-tmp-path? (:state-dir %))
                                            (not (:allow-ephemeral-tmp? %)))
                                      cfgs)
        min-bal-violations (filterv #(< (long (or (:min-balance %) 0)) DEFAULT-LAB-MIN-BALANCE) cfgs)
        subnet-violations (filterv #(let [s (set (:subnets %))]
                                      (not (and (contains? s ROOT-SUBNET)
                                                (contains? s LAB-SUBNET))))
                                   cfgs)
        ok? (and (= n (count (distinct state-dirs)))
                 (= n (count (distinct control-ports)))
                 (= n (count (distinct ingress-ports)))
                 (= (* 2 n) (count all-ports))
                 (empty? ephemeral-violations)
                 (empty? min-bal-violations)
                 (empty? subnet-violations))]
    {:ok? ok?
     :agent-count n
     :unique-state-dirs (count (distinct state-dirs))
     :unique-control-ports (count (distinct control-ports))
     :unique-ingress-ports (count (distinct ingress-ports))
     :ephemeral-violations (mapv :agent-id ephemeral-violations)
     :min-balance-violations (mapv :agent-id min-bal-violations)
     :subnet-violations (mapv :agent-id subnet-violations)}))

;; =============================================================================
;; 3. Pure In-Memory Bitecho Lab Network Reducer & Hub (A-D27-5)
;; =============================================================================

(defn initial-lab-network-state
  "Returns the initial pure state map for the in-memory Phase 0 Bitecho lab network."
  ([] (initial-lab-network-state {}))
  ([opts]
   {:broadcast-seq 0
    :broadcasts []
    :subscriptions {}
    :balances (or (:balances opts) {})
    :inboxes {}
    :storage-blobs {}
    :bounties {}
    :bips {}
    :command-log []
    :rejected-log []}))

(defn apply-lab-network-command
  "Pure state transition `(apply-lab-network-command net-state agent-id cmd-map) -> [new-net-state response-map]`
   implementing in-memory Bitecho semantics for Phase 0 scenarios L0-1..L0-3:
   - `status`, `subscribe`, `unsubscribe`, `broadcast`, `send`, `wait-event`, `inbox`
   - `bounty-create` / `lock-intent`, `storage-put`, `release-intent` / `bounty-settle` (3-party quorum)
   - `bip-submit` (v1/v2), `bip-object` (counterexample veto), `bip-consent` (3-of-3 Tri-Circle ratification)
   - Rejects undefined `remediate` verb per F-D27-6."
  [net-state agent-id cmd-map]
  (let [verb (str (or (get cmd-map "cmd") (:cmd cmd-map) "status"))
        cur-bal (long (get-in net-state [:balances agent-id] 10000))
        min-bal (long (or (get cmd-map "min_balance") (:min-balance cmd-map) DEFAULT-LAB-MIN-BALANCE))
        recorded-state (update net-state :command-log conj {:agent-id agent-id :cmd cmd-map})]
    (case verb
      "status"
      [recorded-state
       {:ok true
        :cmd "status"
        :agent_id agent-id
        :balance cur-bal
        :subscriptions (vec (sort (get-in recorded-state [:subscriptions agent-id] #{})))
        :broadcast_seq (:broadcast-seq recorded-state)}]

      "subscribe"
      (let [sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) "global"))
            next-state (update-in recorded-state [:subscriptions agent-id] (fnil conj #{}) sid)]
        [next-state
         {:ok true
          :cmd "subscribe"
          :subnet_id sid
          :balance cur-bal
          :subscriptions (vec (sort (get-in next-state [:subscriptions agent-id])))}])

      "unsubscribe"
      (let [sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) "global"))
            next-state (update-in recorded-state [:subscriptions agent-id] (fnil disj #{}) sid)]
        [next-state
         {:ok true
          :cmd "unsubscribe"
          :subnet_id sid
          :balance cur-bal}])

      "broadcast"
      (let [sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) LAB-SUBNET))
            msg (str (or (get cmd-map "message") (:message cmd-map) ""))
            burn (long (or (get cmd-map "burn") (:burn cmd-map) 0))
            next-bal (- cur-bal burn)]
        (if (< next-bal min-bal)
          (let [rej {:ok false
                     :error "insufficient-balance-floor"
                     :cmd "broadcast"
                     :balance cur-bal
                     :min_balance min-bal}]
            [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
             rej])
          (let [next-seq (inc (long (:broadcast-seq recorded-state)))
                ev {:seq next-seq
                    :type "broadcast"
                    :subnet_id sid
                    :from agent-id
                    :message msg}
                next-state (-> recorded-state
                               (assoc :broadcast-seq next-seq)
                               (assoc-in [:balances agent-id] next-bal)
                               (update :broadcasts conj ev))]
            [next-state
             {:ok true
              :cmd "broadcast"
              :subnet_id sid
              :broadcast_seq next-seq
              :balance next-bal}])))

      "send"
      (let [peer (str (or (get cmd-map "peer") (:peer cmd-map) ""))
            sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) LAB-SUBNET))
            msg (str (or (get cmd-map "message") (:message cmd-map) ""))
            burn (long (or (get cmd-map "burn") (:burn cmd-map) 0))
            next-bal (- cur-bal burn)]
        (if (< next-bal min-bal)
          (let [rej {:ok false
                     :error "insufficient-balance-floor"
                     :cmd "send"
                     :balance cur-bal
                     :min_balance min-bal}]
            [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
             rej])
          (let [ev {:type "unicast"
                    :subnet_id sid
                    :from agent-id
                    :to peer
                    :message msg}
                next-state (-> recorded-state
                               (assoc-in [:balances agent-id] next-bal)
                               (update-in [:inboxes peer] (fnil conj []) ev))]
            [next-state
             {:ok true
              :cmd "send"
              :peer peer
              :subnet_id sid
              :balance next-bal}])))

      "wait-event"
      (let [sid (or (get cmd-map "subnet_id") (:subnet-id cmd-map))
            min-bcast-seq (long (or (get cmd-map "min_broadcast_seq") (:min-broadcast-seq cmd-map) 0))
            subs (get-in recorded-state [:subscriptions agent-id] #{})
            matching (filterv (fn [ev]
                                (and (> (long (:seq ev)) min-bcast-seq)
                                     (contains? subs (:subnet_id ev))
                                     (or (nil? sid) (= (str sid) (:subnet_id ev)))))
                              (:broadcasts recorded-state))
            max-seq (if (seq matching)
                      (long (apply max (map :seq matching)))
                      min-bcast-seq)]
        [recorded-state
         {:ok true
          :cmd "wait-event"
          :subnet_id sid
          :events matching
          :next_broadcast_seq max-seq
          :balance cur-bal}])

      "inbox"
      (let [sid (or (get cmd-map "subnet_id") (:subnet-id cmd-map))
            peek? (if (contains? cmd-map "peek")
                    (boolean (get cmd-map "peek"))
                    true)
            subs (get-in recorded-state [:subscriptions agent-id] #{})
            unicast-msgs (filterv (fn [m]
                                    (or (nil? sid) (= (str sid) (:subnet_id m))))
                                  (get-in recorded-state [:inboxes agent-id] []))
            bcast-msgs (filterv (fn [ev]
                                  (and (contains? subs (:subnet_id ev))
                                       (or (nil? sid) (= (str sid) (:subnet_id ev)))))
                                (:broadcasts recorded-state))
            next-state (if peek?
                         recorded-state
                         (assoc-in recorded-state [:inboxes agent-id] []))]
        [next-state
         {:ok true
          :cmd "inbox"
          :peek peek?
          :messages unicast-msgs
          :broadcasts bcast-msgs
          :balance cur-bal}])

      ("bounty-create" "lock-intent")
      (let [bounty-id (str (or (get cmd-map "bounty_id") (:bounty-id cmd-map) "bounty-1"))
            amount (long (or (get cmd-map "amount") (get cmd-map "reward") (:amount cmd-map) 0))
            sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) LAB-SUBNET))
            quorum-parties (vec (or (get cmd-map "quorum_parties")
                                    (:quorum-parties cmd-map)
                                    [agent-id]))
            next-bal (- cur-bal amount)]
        (if (< next-bal min-bal)
          (let [rej {:ok false
                     :error "insufficient-balance-floor"
                     :cmd verb
                     :bounty_id bounty-id
                     :balance cur-bal
                     :amount amount
                     :projected_balance next-bal
                     :min_balance min-bal}]
            [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
             rej])
          (let [bounty {:bounty-id bounty-id
                        :creator agent-id
                        :subnet-id sid
                        :amount amount
                        :status :locked
                        :intent :lock-intent
                        :quorum-parties (set quorum-parties)
                        :release-votes #{}
                        :artifact-cid nil
                        :worker nil}
                next-state (-> recorded-state
                               (assoc-in [:balances agent-id] next-bal)
                               (assoc-in [:bounties bounty-id] bounty))]
            [next-state
             {:ok true
              :cmd verb
              :intent "lock-intent"
              :bounty_id bounty-id
              :status "locked"
              :locked_amount amount
              :balance next-bal}])))

      "storage-put"
      (let [bounty-id (str (or (get cmd-map "bounty_id") (:bounty-id cmd-map) ""))
            cid (str (or (get cmd-map "artifact_cid") (get cmd-map "cid") (:artifact-cid cmd-map) ""))
            content (str (or (get cmd-map "content") (:content cmd-map) ""))
            sid (str (or (get cmd-map "subnet_id") (:subnet-id cmd-map) LAB-SUBNET))
            next-state (cond-> (assoc-in recorded-state [:storage-blobs cid]
                                         {:cid cid :author agent-id :subnet-id sid :content content})
                         (and (not (str/blank? bounty-id))
                              (contains? (:bounties recorded-state) bounty-id))
                         (update-in [:bounties bounty-id]
                                    assoc
                                    :artifact-cid cid
                                    :worker agent-id
                                    :status :work-submitted))]
        [next-state
         {:ok true
          :cmd "storage-put"
          :bounty_id bounty-id
          :artifact_cid cid
          :status (if (and (not (str/blank? bounty-id))
                           (contains? (:bounties next-state) bounty-id))
                    (name (get-in next-state [:bounties bounty-id :status]))
                    "stored")
          :balance cur-bal}])

      ("release-intent" "bounty-settle")
      (let [bounty-id (str (or (get cmd-map "bounty_id") (:bounty-id cmd-map) "bounty-1"))
            cid (str (or (get cmd-map "artifact_cid") (:artifact-cid cmd-map) ""))
            bounty (get-in recorded-state [:bounties bounty-id])]
        (if (nil? bounty)
          [recorded-state
           {:ok false :error "bounty-not-found" :bounty_id bounty-id :balance cur-bal}]
          (let [already-settled? (= :settled (:status bounty))
                votes (conj (or (:release-votes bounty) #{}) agent-id)
                quorum-set (or (:quorum-parties bounty) #{})
                quorum-reached? (and (seq quorum-set)
                                     (set/subset? quorum-set votes)
                                     (not (str/blank? (or (not-empty cid) (:artifact-cid bounty)))))
                worker-id (or (:worker bounty) (get cmd-map "worker") agent-id)
                reward (long (:amount bounty 0))
                updated-bounty (assoc bounty
                                      :release-votes votes
                                      :status (if (or already-settled? quorum-reached?)
                                                :settled
                                                :awaiting-quorum))
                next-state (cond-> (assoc-in recorded-state [:bounties bounty-id] updated-bounty)
                             (and quorum-reached? (not already-settled?))
                             (update-in [:balances worker-id] (fnil + 10000) reward))
                new-agent-bal (long (get-in next-state [:balances agent-id] cur-bal))]
            [next-state
             {:ok true
              :cmd verb
              :intent "release-intent"
              :bounty_id bounty-id
              :status (name (:status updated-bounty))
              :votes (vec (sort votes))
              :settled (boolean (or already-settled? quorum-reached?))
              :balance new-agent-bal}])))

      "bip-submit"
      (let [bip-id (str (or (get cmd-map "bip_id") (:bip-id cmd-map) "BIP-LAB-001"))
            rev (long (or (get cmd-map "revision") (:revision cmd-map) 1))
            burn (long (or (get cmd-map "burn") (:burn cmd-map) DEFAULT-BIP-BURN-ECH))
            circle (str (or (get cmd-map "circle") (:circle cmd-map) "builder-stewards"))
            title (str (or (get cmd-map "title") (:title cmd-map) bip-id))
            bundle-sha (str (or (get cmd-map "bundle_sha256") (:bundle-sha256 cmd-map) "sha256:0000"))
            next-bal (- cur-bal burn)]
        (cond
          (< burn DEFAULT-BIP-BURN-ECH)
          [recorded-state
           {:ok false :error "insufficient-governance-burn" :burn burn :required DEFAULT-BIP-BURN-ECH}]

          (< next-bal min-bal)
          (let [rej {:ok false :error "insufficient-balance-floor" :cmd "bip-submit" :balance cur-bal :min_balance min-bal}]
            [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
             rej])

          :else
          (let [existing (get-in recorded-state [:bips bip-id])
                rev-entry {:bip-id bip-id
                           :revision rev
                           :title title
                           :proposer agent-id
                           :proposer-circle circle
                           :bundle-sha256 bundle-sha
                           :status :open
                           :consents #{}
                           :objections []}
                updated-bip (-> (or existing {:bip-id bip-id :revisions {}})
                                (assoc :active-revision rev
                                       :status :open)
                                (assoc-in [:revisions rev] rev-entry))
                next-state (-> recorded-state
                               (assoc-in [:balances agent-id] next-bal)
                               (assoc-in [:bips bip-id] updated-bip))]
            [next-state
             {:ok true
              :cmd "bip-submit"
              :bip_id bip-id
              :revision rev
              :status "open"
              :burn burn
              :balance next-bal}])))

      "bip-object"
      (let [bip-id (str (or (get cmd-map "bip_id") (:bip-id cmd-map) "BIP-LAB-001"))
            rev (long (or (get cmd-map "revision") (:revision cmd-map)
                          (get-in recorded-state [:bips bip-id :active-revision]) 1))
            burn (long (or (get cmd-map "burn") (:burn cmd-map) DEFAULT-BIP-BURN-ECH))
            circle (str (or (get cmd-map "circle") (:circle cmd-map) "anchor-agent-users"))
            counterexample (or (get cmd-map "counterexample") (:counterexample cmd-map))
            reason (str (or (get cmd-map "reason") (:reason cmd-map) "paramount-objection"))
            next-bal (- cur-bal burn)]
        (cond
          (< burn DEFAULT-BIP-BURN-ECH)
          [recorded-state
           {:ok false :error "insufficient-governance-burn" :burn burn :required DEFAULT-BIP-BURN-ECH}]

          (< next-bal min-bal)
          (let [rej {:ok false :error "insufficient-balance-floor" :cmd "bip-object" :balance cur-bal :min_balance min-bal}]
            [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
             rej])

          (nil? (get-in recorded-state [:bips bip-id :revisions rev]))
          [recorded-state
           {:ok false :error "bip-revision-not-found" :bip_id bip-id :revision rev}]

          :else
          (let [obj-record {:circle circle
                            :agent-id agent-id
                            :revision rev
                            :reason reason
                            :counterexample counterexample}
                next-state (-> recorded-state
                               (assoc-in [:balances agent-id] next-bal)
                               (update-in [:bips bip-id :revisions rev :objections] (fnil conj []) obj-record)
                               (assoc-in [:bips bip-id :revisions rev :status] :vetoed)
                               (cond-> (= rev (get-in recorded-state [:bips bip-id :active-revision]))
                                 (assoc-in [:bips bip-id :status] :vetoed)))]
            [next-state
             {:ok true
              :cmd "bip-object"
              :bip_id bip-id
              :revision rev
              :circle circle
              :status "vetoed"
              :burn burn
              :balance next-bal}])))

      "bip-consent"
      (let [bip-id (str (or (get cmd-map "bip_id") (:bip-id cmd-map) "BIP-LAB-001"))
            rev (long (or (get cmd-map "revision") (:revision cmd-map)
                          (get-in recorded-state [:bips bip-id :active-revision]) 1))
            burn (long (or (get cmd-map "burn") (:burn cmd-map) DEFAULT-BIP-BURN-ECH))
            circle (str (or (get cmd-map "circle") (:circle cmd-map) "validator-guardians"))
            rev-entry (get-in recorded-state [:bips bip-id :revisions rev])]
        (cond
          (< burn DEFAULT-BIP-BURN-ECH)
          [recorded-state
           {:ok false :error "insufficient-governance-burn" :burn burn :required DEFAULT-BIP-BURN-ECH}]

          (nil? rev-entry)
          [recorded-state
           {:ok false :error "bip-revision-not-found" :bip_id bip-id :revision rev}]

          (= :vetoed (:status rev-entry))
          [recorded-state
           {:ok false
            :error "bip-revision-vetoed"
            :bip_id bip-id
            :revision rev
            :status "vetoed"
            :balance cur-bal}]

          :else
          (let [already-consented? (contains? (:consents rev-entry) circle)
                effective-burn (if already-consented? 0 burn)
                next-bal (- cur-bal effective-burn)]
            (if (< next-bal min-bal)
              (let [rej {:ok false :error "insufficient-balance-floor" :cmd "bip-consent" :balance cur-bal :min_balance min-bal}]
                [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
                 rej])
              (let [consents (conj (or (:consents rev-entry) #{}) circle)
                    ratified? (set/subset? constitutional-circles consents)
                    new-status (if ratified? :ratified :open)
                    next-state (-> recorded-state
                                   (assoc-in [:balances agent-id] next-bal)
                                   (assoc-in [:bips bip-id :revisions rev :consents] consents)
                                   (assoc-in [:bips bip-id :revisions rev :status] new-status)
                                   (cond-> (= rev (get-in recorded-state [:bips bip-id :active-revision]))
                                     (assoc-in [:bips bip-id :status] new-status)))]
                [next-state
                 {:ok true
                  :cmd "bip-consent"
                  :bip_id bip-id
                  :revision rev
                  :circle circle
                  :consents (vec (sort consents))
                  :ratified ratified?
                  :status (name new-status)
                  :burn effective-burn
                  :balance next-bal}])))))

      "bip-status"
      (let [bip-id (str (or (get cmd-map "bip_id") (:bip-id cmd-map) "BIP-LAB-001"))
            bip (get-in recorded-state [:bips bip-id])]
        [recorded-state
         (if bip
           {:ok true
            :cmd "bip-status"
            :bip_id bip-id
            :active_revision (:active-revision bip)
            :status (name (:status bip))
            :revisions (:revisions bip)
            :balance cur-bal}
           {:ok false :error "bip-not-found" :bip_id bip-id :balance cur-bal})])

      "remediate"
      (let [rej {:ok false
                 :error "undefined-verb-remediate-use-bip-submit-v2"
                 :cmd "remediate"}]
        [(update recorded-state :rejected-log conj {:agent-id agent-id :cmd cmd-map :reason rej})
         rej])

      [recorded-state
       {:ok true :cmd verb :agent_id agent-id :balance cur-bal}])))

(defn create-in-memory-lab-network
  "Creates an atom-backed in-memory Bitecho lab network hub for Phase 0 scenarios."
  ([] (create-in-memory-lab-network {}))
  ([opts]
   (atom (initial-lab-network-state opts))))

(defn make-agent-in-memory-handler
  "Creates an `:in-memory-handler` function `(fn [cmd-map] ...)` bound to `network-atom`
   for `agent-id` (`A-D27-5`)."
  [network-atom agent-id]
  (fn [cmd-map]
    (let [result-box (atom nil)]
      (swap! network-atom
             (fn [st]
               (let [[next-st resp] (apply-lab-network-command st agent-id cmd-map)]
                 (reset! result-box resp)
                 next-st)))
      @result-box)))

;; =============================================================================
;; 4. Declarative Mealy Lab Agent Graph & Compiler
;; =============================================================================

(def lab-net-ports
  "Supported outbound command ports on the declarative Lab agent router."
  [:status :subscribe :unsubscribe :inbox :wait-event :send :broadcast
   :bounty-create :lock-intent :storage-put :release-intent :bounty-settle
   :bip-submit :bip-object :bip-consent :bip-status])

(defn lab-coordinator-step
  "Pure Mealy state reducer for a Lab agent cell routing commands to `:cap/net`
   and recording structured replies and broadcast sequence cursors."
  [state in-port payload]
  (case in-port
    :cmd
    (let [verb (keyword (or (:verb payload) (:cmd payload) :status))
          data (or (:data payload) (dissoc payload :verb))]
      [(update state :dispatched-count (fnil inc 0))
       {verb [data]}])

    :net-reply
    (let [next-cursor (if (number? (:next_broadcast_seq payload))
                        (max (long (or (:broadcast-cursor state) 0))
                             (long (:next_broadcast_seq payload)))
                        (long (or (:broadcast-cursor state) 0)))
          next-events (if (seq (:events payload))
                        (into (or (:received-events state) []) (:events payload))
                        (or (:received-events state) []))
          next-state (-> state
                         (update :replies (fnil conj []) payload)
                         (assoc :broadcast-cursor next-cursor
                                :received-events next-events
                                :last-balance (or (:balance payload) (:last-balance state))))]
      [next-state
       {:out [payload]}])))

(defn lab-agent-graph
  "Constructs the declarative `[:agent ...]` Hiccup graph for a Phase 0 Mealy Lab agent."
  [agent-cfg]
  (let [agent-kw (keyword (str "lab-agent-" (:agent-id agent-cfg)))
        base-children
        [[:mealy {:id :coordinator
                  :init-state {:agent-id (:agent-id agent-cfg)
                               :dispatched-count 0
                               :broadcast-cursor 0
                               :received-events []
                               :replies []
                               :last-balance (:initial-balance agent-cfg)}
                  :ins [:cmd :net-reply]
                  :outs (conj lab-net-ports :out)
                  :step lab-coordinator-step}]
         [:conn [:agent/in :cmd-in] [:coordinator :cmd]]
         [:conn [:cap/net :reply] [:coordinator :net-reply]]
         [:conn [:coordinator :out] [:agent/out :net-out]]]
        port-conns (mapv (fn [port]
                           [:conn [:coordinator port] [:cap/net port]])
                         lab-net-ports)]
    (into [:agent {:id agent-kw
                   :ins [:cmd-in]
                   :outs [:net-out]
                   :requires {:net (:bitecho agent-cfg)}}]
          (concat base-children port-conns))))

(defn compile-lab-agent
  "Binds `lab-agent-graph` onto a declarative device with `:net/bitecho` capability."
  [agent-cfg]
  (let [graph-ast (lab-agent-graph agent-cfg)
        dev-ast [:device {:id (keyword (str "device-" (:agent-id agent-cfg)))}
                 [:cap (:bitecho agent-cfg)]]]
    {:config agent-cfg
     :graph-ast graph-ast
     :device-ast dev-ast
     :runtime (binder/bind-agent graph-ast dev-ast)}))

(defn dispatch-lab-cmd!
  "Enqueues a command `{:verb <kw> :data <map>}` into a compiled Lab agent's runtime and executes to quiescence."
  [compiled-agent verb data]
  (update compiled-agent :runtime
          (fn [rt]
            (-> rt
                (runtime/enqueue-input :cmd-in {:verb verb :data data})
                runtime/run-graph!))))

(defn verify-agent-replay
  "Verifies that a compiled Lab agent's `:event-log` has an intact SHA-256 hash chain
   and replays deterministically via `runtime/replay-graph` with 0 capabilities."
  [compiled-agent]
  (let [rt (:runtime compiled-agent)
        graph-ast (:graph-ast compiled-agent)
        event-log (:event-log rt)
        chain-valid? (boolean (runtime/verify-event-log-chain event-log))
        replayed (runtime/replay-graph graph-ast event-log)
        outbox-match? (= (:outbox rt) (:outbox replayed))
        states-match? (= (:node-states rt) (:node-states replayed))]
    {:ok? (and chain-valid? outbox-match? states-match?)
     :chain-valid? chain-valid?
     :outbox-match? outbox-match?
     :states-match? states-match?
     :event-count (count event-log)}))

;; =============================================================================
;; 5. Scenario L0-1: 10-Agent Subnet Broadcast & Deterministic Replay Ceiling
;; =============================================================================

(defn run-scenario-l0-1
  "Executes Scenario L0-1:
   - Spins up `agent-count` (default 10) isolated in-memory Mealy Lab agents subscribed
     to `devnet.bitecho.org` and `bitecho.org/lab-01` (alternating `:agy` and `:hatch` configs),
   - Routes subnet broadcasts on `bitecho.org/lab-01` plus unsubscribed noise on
     `bitecho.org/noise-99` through `:in-memory-handler`,
   - Polls via `wait-event` (`--subnet-id bitecho.org/lab-01 --min-broadcast-seq 0`),
   - Verifies subscription filtering, fleet isolation, `verify-event-log-chain`, and
     zero-capability `replay-graph` across all 10 agents (`0 ECH` external burn)."
  ([] (run-scenario-l0-1 {}))
  ([opts]
   (let [n (long (or (:agent-count opts) 10))
         initial-bal (long (or (:initial-balance opts) 10000))
         agent-ids (mapv #(str "lab-agent-" %) (range n))
         balances (zipmap agent-ids (repeat initial-bal))
         net-atom (create-in-memory-lab-network {:balances balances})
         configs (mapv (fn [idx]
                         (let [aid (nth agent-ids idx)
                               prov (if (even? idx) :agy :hatch)]
                           (make-lab-agent-config
                            aid
                            {:index idx
                             :provider prov
                             :initial-balance initial-bal
                             :min-balance DEFAULT-LAB-MIN-BALANCE
                             :in-memory-handler (make-agent-in-memory-handler net-atom aid)})))
                       (range n))
         isolation (validate-fleet-isolation configs)
         ;; 1. Compile all 10 agents and subscribe each to devnet.bitecho.org and bitecho.org/lab-01
         subscribed-agents
         (mapv (fn [cfg]
                 (let [compiled (compile-lab-agent cfg)]
                   (-> compiled
                       (dispatch-lab-cmd! :subscribe {:subnet-id ROOT-SUBNET})
                       (dispatch-lab-cmd! :subscribe {:subnet-id LAB-SUBNET}))))
               configs)
         ;; 2. Each of the 10 agents broadcasts on bitecho.org/lab-01
         after-bcast-agents
         (mapv (fn [ag]
                 (let [aid (get-in ag [:config :agent-id])]
                   (dispatch-lab-cmd! ag :broadcast
                                      {:subnet-id LAB-SUBNET
                                       :message (str "hello-from-" aid)})))
               subscribed-agents)
         ;; 3. Inject an unsubscribed noise broadcast on bitecho.org/noise-99 from agent-0
         _ (swap! net-atom
                  (fn [st]
                    (first (apply-lab-network-command
                            st
                            (first agent-ids)
                            {"cmd" "broadcast"
                             "subnet_id" "bitecho.org/noise-99"
                             "message" "unsubscribed-noise"
                             "min_balance" DEFAULT-LAB-MIN-BALANCE}))))
         ;; 4. Each agent runs wait-event on bitecho.org/lab-01 from cursor 0
         final-agents
         (mapv (fn [ag]
                 (dispatch-lab-cmd! ag :wait-event
                                    {:subnet-id LAB-SUBNET
                                     :min-broadcast-seq 0}))
               after-bcast-agents)
         replay-checks (mapv verify-agent-replay final-agents)
         received-counts (mapv #(count (get-in % [:runtime :node-states :coordinator :received-events]))
                               final-agents)
         noise-leaked? (some (fn [ag]
                               (some #(= "bitecho.org/noise-99" (:subnet_id %))
                                     (get-in ag [:runtime :node-states :coordinator :received-events])))
                             final-agents)]
     {:scenario :L0-1
      :ok? (and (:ok? isolation)
                (every? :ok? replay-checks)
                (every? #(= n %) received-counts)
                (not noise-leaked?))
      :agent-count n
      :external-ech-burn 0
      :isolation isolation
      :received-counts received-counts
      :noise-leaked? (boolean noise-leaked?)
      :replay-checks replay-checks
      :agents final-agents
      :network-state @net-atom})))

;; =============================================================================
;; 6. Scenario L0-2: Capability Bounty Lifecycle & --min-balance Enforcement
;; =============================================================================

(defn run-scenario-l0-2
  "Executes Scenario L0-2:
   - Spins up 3 Lab agents (`requester`, `worker`, `verifier`) on `bitecho.org/lab-01`
     with `--min-balance 2000`,
   - Verifies that an excessive `bounty-create` (`lock-intent` of `1000 ECH` from a
     `2500 ECH` balance, which would drop spendable balance to `1500 < 2000`) is
     rejected BEFORE emission by the `:net/bitecho` budget-floor guard,
   - Executes a valid `bounty-create` (`lock-intent` of `400 ECH`, leaving `2100 >= 2000`),
   - Executes `storage-put` work submission by `worker`,
   - Executes 3-party quorum settlement (`release-intent` from `requester`, `worker`,
     and `verifier`), settling the `400 ECH` bounty to `worker`,
   - Verifies `verify-event-log-chain` and `replay-graph` across all 3 agents."
  ([] (run-scenario-l0-2 {}))
  ([opts]
   (let [min-bal (long (or (:min-balance opts) DEFAULT-LAB-MIN-BALANCE))
         req-init-bal (long (or (:requester-balance opts) (+ min-bal 500)))
         worker-init-bal (long (or (:worker-balance opts) (+ min-bal 1000)))
         verifier-init-bal (long (or (:verifier-balance opts) (+ min-bal 1000)))
         over-budget-amount (long (or (:over-budget-amount opts) 1000))
         valid-bounty-amount (long (or (:bounty-amount opts) 400))
         bounty-id (str (or (:bounty-id opts) "bounty-lab-001"))
         artifact-cid (str (or (:artifact-cid opts) "sha256:9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08"))
         quorum-parties ["requester" "worker" "verifier"]
         net-atom (create-in-memory-lab-network
                   {:balances {"requester" req-init-bal
                               "worker" worker-init-bal
                               "verifier" verifier-init-bal}})
         req-cfg (make-lab-agent-config
                  "requester"
                  {:index 0
                   :provider :agy
                   :initial-balance req-init-bal
                   :min-balance min-bal
                   :in-memory-handler (make-agent-in-memory-handler net-atom "requester")})
         worker-cfg (make-lab-agent-config
                     "worker"
                     {:index 1
                      :provider :hatch
                      :initial-balance worker-init-bal
                      :min-balance min-bal
                      :in-memory-handler (make-agent-in-memory-handler net-atom "worker")})
         verifier-cfg (make-lab-agent-config
                       "verifier"
                       {:index 2
                        :provider :agy
                        :initial-balance verifier-init-bal
                        :min-balance min-bal
                        :in-memory-handler (make-agent-in-memory-handler net-atom "verifier")})
         isolation (validate-fleet-isolation [req-cfg worker-cfg verifier-cfg])
         ;; Step 1: Attempt over-budget bounty-create (2500 - 1000 = 1500 < 2000) -> rejected pre-emission!
         req-step1 (-> (compile-lab-agent req-cfg)
                       (dispatch-lab-cmd! :bounty-create
                                          {:bounty-id "bounty-over-budget"
                                           :amount over-budget-amount
                                           :subnet-id LAB-SUBNET
                                           :quorum-parties quorum-parties}))
         pre-emission-log-count (count (:command-log @net-atom))
         rejected-reply (first (get-in req-step1 [:runtime :outbox :net-out]))
         ;; Step 2: Emit valid bounty-create (2500 - 400 = 2100 >= 2000) -> locked!
         req-step2 (dispatch-lab-cmd! req-step1 :bounty-create
                                      {:bounty-id bounty-id
                                       :amount valid-bounty-amount
                                       :subnet-id LAB-SUBNET
                                       :quorum-parties quorum-parties})
         ;; Step 3: Worker submits work via storage-put
         worker-step1 (-> (compile-lab-agent worker-cfg)
                          (dispatch-lab-cmd! :storage-put
                                             {:bounty-id bounty-id
                                              :artifact-cid artifact-cid
                                              :subnet-id LAB-SUBNET
                                              :content "(defn wgsl-kernel [] :ok)"}))
         ;; Step 4: 3-party quorum release-intent (requester, worker, verifier)
         req-final (dispatch-lab-cmd! req-step2 :release-intent
                                      {:bounty-id bounty-id
                                       :artifact-cid artifact-cid})
         worker-final (dispatch-lab-cmd! worker-step1 :release-intent
                                         {:bounty-id bounty-id
                                          :artifact-cid artifact-cid})
         verifier-final (-> (compile-lab-agent verifier-cfg)
                            (dispatch-lab-cmd! :release-intent
                                               {:bounty-id bounty-id
                                                :artifact-cid artifact-cid}))
         final-net @net-atom
         bounty-state (get-in final-net [:bounties bounty-id])
         req-end-bal (get-in final-net [:balances "requester"])
         worker-end-bal (get-in final-net [:balances "worker"])
         replays (mapv verify-agent-replay [req-final worker-final verifier-final])]
     {:scenario :L0-2
      :ok? (and (:ok? isolation)
                (zero? pre-emission-log-count)
                (= "insufficient-balance-floor" (:error rejected-reply))
                (= :settled (:status bounty-state))
                (= (set quorum-parties) (:release-votes bounty-state))
                (>= req-end-bal min-bal)
                (= (- req-init-bal valid-bounty-amount) req-end-bal)
                (= (+ worker-init-bal valid-bounty-amount) worker-end-bal)
                (every? :ok? replays))
      :isolation isolation
      :pre-emission-log-count pre-emission-log-count
      :rejected-reply rejected-reply
      :bounty-state bounty-state
      :requester-end-balance req-end-bal
      :worker-end-balance worker-end-bal
      :replay-checks replays
      :agents {:requester req-final
               :worker worker-final
               :verifier verifier-final}
      :network-state final-net})))

;; =============================================================================
;; 7. Scenario L0-3: Tri-Circle BIP Submission, Veto, v2 Re-Submission & Ratification
;; =============================================================================

(defn run-scenario-l0-3
  "Executes Scenario L0-3:
   - Spins up 3 Tri-Circle Mealy agents (`builder-stewards`, `anchor-agent-users`,
     `validator-guardians`) on `devnet.bitecho.org` / `bitecho.org/lab-01`,
   - Submits `BIP-LAB-001` revision 1 (`v1`) via `bip-submit --burn 100`,
   - Vetoes `v1` via `bip-object --burn 100` from `anchor-agent-users` with a concrete
     counterexample map, verifying `v1` enters `:vetoed` and blocks ratification,
   - Re-submits updated proposal via concrete `bip-submit` (`revision 2` / `v2`,
     `--burn 100`, with zero `remediate` verbs per `F-D27-6`),
   - Exercises 3-of-3 Tri-Circle `bip-consent --burn 100` under simulated message drop
     (first consent delivery dropped before reaching hub, then retried) and arbitrary
     circle vote ordering (`:consent-order`),
   - Verifies `BIP-LAB-001` `v2` reaches `:ratified` and all 3 agents pass
     `verify-event-log-chain` and `replay-graph`."
  ([] (run-scenario-l0-3 {}))
  ([opts]
   (let [bip-id (str (or (:bip-id opts) "BIP-LAB-001"))
         initial-bal (long (or (:initial-balance opts) 10000))
         consent-order (vec (or (:consent-order opts)
                                ["validator-guardians" "anchor-agent-users" "builder-stewards"]))
         drop-first-consent-for (or (:drop-first-consent-for opts) "validator-guardians")
         dropped-once-atom (atom #{})
         net-atom (create-in-memory-lab-network
                   {:balances {"builder-stewards" initial-bal
                               "anchor-agent-users" initial-bal
                               "validator-guardians" initial-bal}})
         make-circle-handler
         (fn [circle-id]
           (let [base-handler (make-agent-in-memory-handler net-atom circle-id)]
             (fn [cmd-map]
               (if (and (= "bip-consent" (get cmd-map "cmd"))
                        (= circle-id drop-first-consent-for)
                        (= 2 (long (or (get cmd-map "revision") 2)))
                        (not (contains? @dropped-once-atom circle-id)))
                 (do
                   (swap! dropped-once-atom conj circle-id)
                   {:ok false
                    :simulated_drop true
                    :error "simulated-packet-drop"
                    :cmd "bip-consent"
                    :circle circle-id
                    :revision 2})
                 (base-handler cmd-map)))))
         builder-cfg (make-lab-agent-config
                      "builder-stewards"
                      {:index 0
                       :circle "builder-stewards"
                       :provider :agy
                       :initial-balance initial-bal
                       :in-memory-handler (make-circle-handler "builder-stewards")})
         anchor-cfg (make-lab-agent-config
                     "anchor-agent-users"
                     {:index 1
                      :circle "anchor-agent-users"
                      :provider :hatch
                      :initial-balance initial-bal
                      :in-memory-handler (make-circle-handler "anchor-agent-users")})
         validator-cfg (make-lab-agent-config
                        "validator-guardians"
                        {:index 2
                         :circle "validator-guardians"
                         :provider :agy
                         :initial-balance initial-bal
                         :in-memory-handler (make-circle-handler "validator-guardians")})
         isolation (validate-fleet-isolation [builder-cfg anchor-cfg validator-cfg])
         agents-map0 {"builder-stewards" (compile-lab-agent builder-cfg)
                      "anchor-agent-users" (compile-lab-agent anchor-cfg)
                      "validator-guardians" (compile-lab-agent validator-cfg)}
         ;; 1. builder-stewards submits BIP-LAB-001 v1 (--burn 100)
         agents-map1 (update agents-map0 "builder-stewards"
                             dispatch-lab-cmd! :bip-submit
                             {:bip-id bip-id
                              :revision 1
                              :circle "builder-stewards"
                              :title "BIP-LAB-001 v1: Initial Quorum Parameter"
                              :bundle-sha256 "sha256:1111111111111111111111111111111111111111111111111111111111111111"
                              :burn DEFAULT-BIP-BURN-ECH})
         ;; 2. anchor-agent-users vetoes v1 via bip-object with reproducible counterexample
         agents-map2 (update agents-map1 "anchor-agent-users"
                             dispatch-lab-cmd! :bip-object
                             {:bip-id bip-id
                              :revision 1
                              :circle "anchor-agent-users"
                              :reason "Counterexample found: 1 lagging validator blocks 5-of-6 supermajority"
                              :counterexample {:property "prop-verify-chain-state-quorum"
                                               :seed 1794863820
                                               :agreeing 5
                                               :dissenting 1}
                              :burn DEFAULT-BIP-BURN-ECH})
         ;; Verify that consenting to vetoed v1 is rejected
         agents-map2b (update agents-map2 "validator-guardians"
                              dispatch-lab-cmd! :bip-consent
                              {:bip-id bip-id
                               :revision 1
                               :circle "validator-guardians"
                               :burn DEFAULT-BIP-BURN-ECH})
         v1-status (get-in @net-atom [:bips bip-id :revisions 1 :status])
         ;; 3. builder-stewards re-submits updated proposal via concrete bip-submit v2 (NO remediate verb!)
         agents-map3 (update agents-map2b "builder-stewards"
                             dispatch-lab-cmd! :bip-submit
                             {:bip-id bip-id
                              :revision 2
                              :supersedes-revision 1
                              :circle "builder-stewards"
                              :title "BIP-LAB-001 v2: 5-of-6 Supermajority Before Disagreement Check"
                              :bundle-sha256 "sha256:2222222222222222222222222222222222222222222222222222222222222222"
                              :burn DEFAULT-BIP-BURN-ECH})
         ;; 4. Tri-Circle 3-of-3 bip-consent on v2 under simulated message drop + reorder
         agents-final
         (reduce (fn [acc circle-id]
                   (let [step-a (update acc circle-id
                                        dispatch-lab-cmd! :bip-consent
                                        {:bip-id bip-id
                                         :revision 2
                                         :circle circle-id
                                         :burn DEFAULT-BIP-BURN-ECH})
                         last-reply (last (get-in step-a [circle-id :runtime :outbox :net-out]))]
                     ;; If simulated packet drop occurred, retry the consent command
                     (if (:simulated_drop last-reply)
                       (update step-a circle-id
                               dispatch-lab-cmd! :bip-consent
                               {:bip-id bip-id
                                :revision 2
                                :circle circle-id
                                :burn DEFAULT-BIP-BURN-ECH})
                       step-a)))
                 agents-map3
                 consent-order)
         final-net @net-atom
         bip-state (get-in final-net [:bips bip-id])
         v2-entry (get-in bip-state [:revisions 2])
         used-remediate? (some #(= "remediate" (get (:cmd %) "cmd")) (:command-log final-net))
         replays (mapv verify-agent-replay (vals agents-final))]
     {:scenario :L0-3
      :ok? (and (:ok? isolation)
                (= :vetoed v1-status)
                (= :ratified (:status bip-state))
                (= :ratified (:status v2-entry))
                (= constitutional-circles (:consents v2-entry))
                (contains? @dropped-once-atom drop-first-consent-for)
                (not used-remediate?)
                (every? :ok? replays))
      :isolation isolation
      :v1-status v1-status
      :v2-status (:status v2-entry)
      :v2-consents (:consents v2-entry)
      :dropped-and-retried @dropped-once-atom
      :used-remediate? (boolean used-remediate?)
      :replay-checks replays
      :agents agents-final
      :network-state final-net})))
