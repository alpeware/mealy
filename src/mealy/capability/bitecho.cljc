(ns mealy.capability.bitecho
  "Bitecho Light-Node JSONL Daemon Bridge Capability (:net/bitecho).
   Supports status, subscribe, unsubscribe, inbox --peek, wait-event
   (with --subnet-id / --min-broadcast-seq), send, and broadcast
   with --min-balance budget floor guard (A-D26-4)."
  (:require #?(:clj [cheshire.core :as json])
            [clojure.string :as str]
            [mealy.graph.cas :as cas]))

;; =============================================================================
;; 1. Cross-Platform JSON Encoding / Decoding
;; =============================================================================

(defn encode-json
  "Serializes a map to a single-line JSON string (without trailing newline)."
  [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

(defn decode-json
  "Parses a JSON string into a Clojure map with keyword keys."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    #?(:clj (json/parse-string s true)
       :cljs (js->clj (.parse js/JSON s) :keywordize-keys true))))

;; =============================================================================
;; 2. Pure Command Builders (JSONL Daemon Bridge & CLI Args)
;; =============================================================================

(def ^:const DEFAULT-MIN-BALANCE-ECH
  "Default budget floor guard in ECH to preserve session-ack reserves."
  1000)

(def outbound-burn-verbs
  "Set of Bitecho verbs that burn or lock ECH on outbound transmission and require budget floor protection."
  #{:send :broadcast :bounty-create :lock-intent :storage-put :release-intent :bounty-settle
    :bip-submit :bip-consent :bip-object
    "send" "broadcast" "bounty-create" "lock-intent" "storage-put" "release-intent" "bounty-settle"
    "bip-submit" "bip-consent" "bip-object"})

(defn normalize-verb
  "Normalizes an incoming port or command verb keyword/string to canonical Bitecho verb string."
  [in-port payload]
  (let [raw (or (when (map? payload) (or (:cmd payload) (get payload "cmd")))
                in-port
                :status)
        s (str/lower-case (if (keyword? raw) (name raw) (str raw)))]
    (case s
      ("inbox-peek" "peek-inbox") "inbox"
      ("wait" "wait_event") "wait-event"
      s)))

(defn build-command-map
  "Constructs a canonical Bitecho JSONL daemon command map (string keys) from `in-port`, `payload`, and `cap-attrs`."
  ([in-port payload]
   (build-command-map in-port payload {}))
  ([in-port payload cap-attrs]
   (let [verb (normalize-verb in-port payload)
         p (if (map? payload) payload {})
         subnet-id (or (:subnet-id p) (:subnet_id p) (get p "subnet_id")
                       (:subnet-id cap-attrs) (:subnet_id cap-attrs))
         min-bal (or (:min-balance p) (:min_balance p) (get p "min_balance")
                     (:min-balance cap-attrs) (:min_balance cap-attrs)
                     (when (contains? outbound-burn-verbs verb)
                       DEFAULT-MIN-BALANCE-ECH))]
     (case verb
       "status"
       {"cmd" "status"}

       "subscribe"
       (let [sid (or subnet-id (when (string? payload) payload) "global")]
         {"cmd" "subscribe"
          "subnet_id" (str sid)})

       "unsubscribe"
       (let [sid (or subnet-id (when (string? payload) payload) "global")]
         {"cmd" "unsubscribe"
          "subnet_id" (str sid)})

       "inbox"
       (let [peek? (if (contains? p :peek)
                     (boolean (:peek p))
                     (if (contains? p "peek")
                       (boolean (get p "peek"))
                       true))]
         (cond-> {"cmd" "inbox"
                  "peek" peek?}
           subnet-id (assoc "subnet_id" (str subnet-id))
           (contains? p :poll) (assoc "poll" (boolean (:poll p)))))

       "wait-event"
       (let [min-seq (or (:min-seq p) (:min_seq p) (get p "min_seq"))
             min-bcast-seq (or (:min-broadcast-seq p) (:min_broadcast_seq p) (get p "min_broadcast_seq"))
             timeout-ms (or (:timeout-ms p) (:timeout_ms p) (get p "timeout_ms") (:timeout-ms cap-attrs))]
         (cond-> {"cmd" "wait-event"}
           subnet-id (assoc "subnet_id" (str subnet-id))
           (some? min-seq) (assoc "min_seq" (long min-seq))
           (some? min-bcast-seq) (assoc "min_broadcast_seq" (long min-bcast-seq))
           (some? timeout-ms) (assoc "timeout_ms" (long timeout-ms))
           (contains? p :peek) (assoc "peek" (boolean (:peek p)))))

       "send"
       (let [peer (or (:peer p) (:to p) (get p "peer"))
             msg (or (:message p) (:msg p) (get p "message") (when (string? payload) payload))
             sid (or (:session-id p) (:session_id p) (get p "session_id"))
             amt (or (:amount p) (get p "amount") (:burn p) (get p "burn") (:cost p) (get p "cost"))]
         (cond-> {"cmd" "send"
                  "peer" (str (or peer ""))
                  "message" (str (or msg ""))}
           (and sid (not (str/blank? (str sid)))) (assoc "session_id" (str sid))
           subnet-id (assoc "subnet_id" (str subnet-id))
           (some? min-bal) (assoc "min_balance" (long min-bal))
           (some? amt) (assoc "amount" (long amt) "burn" (long amt))))

       "broadcast"
       (let [sid (or subnet-id "global")
             msg (or (:message p) (:msg p) (get p "message") (when (string? payload) payload))
             amt (or (:amount p) (get p "amount") (:burn p) (get p "burn") (:cost p) (get p "cost"))]
         (cond-> {"cmd" "broadcast"
                  "subnet_id" (str sid)
                  "message" (str (or msg ""))}
           (some? min-bal) (assoc "min_balance" (long min-bal))
           (some? amt) (assoc "amount" (long amt) "burn" (long amt))))

       ;; Generic fallback for any other Bitecho daemon verb (e.g. bounty-create, bip-submit, bip-status)
       (let [base-map (into {"cmd" verb}
                            (keep (fn [[k v]]
                                    (let [ks (str/replace (if (keyword? k) (name k) (str k)) "-" "_")]
                                      (when (not= ks "cmd")
                                        [ks v]))))
                            p)]
         (cond-> base-map
           (and subnet-id (not (contains? base-map "subnet_id")))
           (assoc "subnet_id" (str subnet-id))

           (and (some? min-bal)
                (contains? outbound-burn-verbs verb)
                (not (contains? base-map "min_balance")))
           (assoc "min_balance" (long min-bal))))))))

(defn build-jsonl-line
  "Serializes a Bitecho command for `in-port` and `payload` into a newline-terminated JSONL line."
  ([in-port payload]
   (build-jsonl-line in-port payload {}))
  ([in-port payload cap-attrs]
   (str (encode-json (build-command-map in-port payload cap-attrs)) "\n")))

(defn build-cli-args
  "Constructs the equivalent Bitecho CLI argument vector for `in-port` and `payload`."
  ([in-port payload]
   (build-cli-args in-port payload {}))
  ([in-port payload cap-attrs]
   (let [m (build-command-map in-port payload cap-attrs)
         verb (get m "cmd")]
     (case verb
       "status"
       ["status"]

       "subscribe"
       ["subscribe" "--subnet-id" (get m "subnet_id")]

       "unsubscribe"
       ["unsubscribe" "--subnet-id" (get m "subnet_id")]

       "inbox"
       (cond-> ["inbox"]
         (get m "peek") (conj "--peek")
         (contains? m "poll") (conj (if (get m "poll") "--poll" "--no-poll"))
         (get m "subnet_id") (into ["--subnet-id" (get m "subnet_id")]))

       "wait-event"
       (cond-> ["wait-event"]
         (get m "subnet_id") (into ["--subnet-id" (get m "subnet_id")])
         (contains? m "min_broadcast_seq") (into ["--min-broadcast-seq" (str (get m "min_broadcast_seq"))])
         (contains? m "min_seq") (into ["--min-seq" (str (get m "min_seq"))])
         (contains? m "timeout_ms") (into ["--timeout-ms" (str (get m "timeout_ms"))])
         (get m "peek") (conj "--peek"))

       "send"
       (cond-> ["send" "--peer" (get m "peer") "--message" (get m "message")]
         (get m "session_id") (into ["--session-id" (get m "session_id")])
         (get m "subnet_id") (into ["--subnet-id" (get m "subnet_id")])
         (contains? m "min_balance") (into ["--min-balance" (str (get m "min_balance"))]))

       "broadcast"
       (cond-> ["broadcast" "--subnet-id" (get m "subnet_id") "--message" (get m "message")]
         (contains? m "min_balance") (into ["--min-balance" (str (get m "min_balance"))]))

       (reduce
        (fn [acc [k v]]
          (let [flag (str "--" (str/replace (str k) "_" "-"))]
            (cond
              (or (= k "cmd") (nil? v) (false? v)) acc
              (true? v) (conj acc flag)
              (or (map? v) (coll? v)) (into acc [flag (encode-json v)])
              :else (into acc [flag (str v)]))))
        [verb]
        (sort-by first m))))))

;; =============================================================================
;; 3. Budget Floor Pre-Transition Guard (--min-balance / A-D26-4)
;; =============================================================================

(defn check-budget-floor
  "Pure pre-transition guard verifying that `current-balance` (minus any explicit spend/lock/burn amount)
   meets or exceeds `min-balance` before executing outbound burn/lock commands.
   Returns `{:ok? true}` or `{:ok? false :error \"insufficient-balance-floor\" ...}`."
  [cmd-map current-balance]
  (let [verb (get cmd-map "cmd")
        min-bal (get cmd-map "min_balance")
        spend-amount (long (or (get cmd-map "amount")
                               (get cmd-map "reward")
                               (get cmd-map "burn")
                               (get cmd-map "cost")
                               0))]
    (if (and (contains? outbound-burn-verbs verb)
             (number? min-bal)
             (number? current-balance)
             (< (- (long current-balance) spend-amount) (long min-bal)))
      {:ok? false
       :ok false
       :error "insufficient-balance-floor"
       :cmd verb
       :balance (long current-balance)
       :spend-amount spend-amount
       :projected-balance (- (long current-balance) spend-amount)
       :min-balance (long min-bal)
       :event [:request-faucet-topup {:balance (long current-balance)
                                      :spend-amount spend-amount
                                      :projected-balance (- (long current-balance) spend-amount)
                                      :min-balance (long min-bal)
                                      :cmd verb}]}
      {:ok? true :ok true})))

;; =============================================================================
;; 4. Capability Execution Logic
;; =============================================================================

(defn invoke-bitecho-bridge!
  "Executes a Bitecho capability invocation against:
   1. An in-memory/browser command handler (`:handler-fn` or `:in-memory-handler` in `cap-attrs`),
   2. A configured JSONL daemon transport/bridge function (`:bridge-fn` / `:transport-fn`), or
   3. Pure dry-run/mock command recording mode across JVM (`:clj`) and Browser/Node (`:cljs`)."
  [this in-port payload cas-store]
  (let [cap-attrs (:attrs this)
        state-atom (:state this)
        effective-store (or cas-store (:cas-store @state-atom))
        resolved-payload (if (and effective-store (cas/cas-ptr? payload))
                           (cas/resolve-ptr effective-store payload)
                           payload)
        cmd-map (build-command-map in-port resolved-payload cap-attrs)
        jsonl-line (str (encode-json cmd-map) "\n")
        cli-args (build-cli-args in-port resolved-payload cap-attrs)
        known-balance (or (when (map? resolved-payload) (:balance resolved-payload))
                          (:balance @state-atom)
                          (:balance cap-attrs))
        guard (check-budget-floor cmd-map known-balance)]
    (if-not (:ok? guard)
      (do
        (swap! state-atom update :rejected-commands (fnil conj [])
               {:cmd cmd-map :guard guard})
        {:rejected [guard]
         :reply [guard]})
      (let [in-mem-handler (or (:handler-fn cap-attrs)
                               (:in-memory-handler cap-attrs)
                               (:handler-fn @state-atom))
            bridge-fn (or (:bridge-fn cap-attrs)
                          (:transport-fn cap-attrs)
                          (:bridge-fn @state-atom))
            raw-resp (cond
                       in-mem-handler
                       (in-mem-handler cmd-map)

                       bridge-fn
                       (bridge-fn jsonl-line cmd-map)

                       :else
                       {:ok true
                        :mode #?(:clj :jvm-jsonl :cljs :cljs-browser)
                        :cmd (get cmd-map "cmd")
                        :jsonl (str/trimr jsonl-line)
                        :cli-args cli-args
                        :command cmd-map})
            parsed-resp (if (string? raw-resp)
                          (decode-json raw-resp)
                          raw-resp)]
        (swap! state-atom (fn [st]
                            (cond-> (update st :sent-jsonl (fnil conj []) (str/trimr jsonl-line))
                              (and (map? parsed-resp) (number? (:balance parsed-resp)))
                              (assoc :balance (long (:balance parsed-resp))))))
        {:reply [parsed-resp]
         :out [parsed-resp]
         :jsonl [(str/trimr jsonl-line)]}))))
