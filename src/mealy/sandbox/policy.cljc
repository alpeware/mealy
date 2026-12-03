(ns mealy.sandbox.policy
  "Pure `.cljc` Bubblewrap (`bwrap`) sandbox policy, EDN experiment schema validator,
   and DNS allowlist matcher — ported from `bitecho.experiments.sandbox` (`INV-D16-1`..`INV-D16-3`)."
  (:require [clojure.string :as str]))

(def supported-agy-models
  "Single canonical set of valid model identifiers supported by `agy --model <model>`
   (MEALY-BIP-002 Gate 5: includes all 3 `gemini-4-neon-*` tiers, excludes retired `argon`)."
  #{"gemini-4-neon-low"
    "gemini-4-neon-medium"
    "gemini-4-neon-high"
    "gemini-4-neon-xhigh"
    "gemini-4-carbon-medium"
    "gemini-4-carbon-high"
    "gemini-4-carbon-low"
    "gemini-4-hydrogen-high"
    "gemini-4-hydrogen-xhigh"
    "gemini-4-hydrogen-medium"
    "gemini-4-hydrogen-low"
    "gemini-pro-orchestrator"
    "gemini-3.8-flash-high"
    "gemini-3.8-flash-medium"
    "gemini-3.8-flash-low"
    "claude-opus-5-5-low"
    "claude-opus-5-5-medium"
    "claude-opus-5-5-high"
    "claude-sonnet-5-5-low"
    "claude-sonnet-5-5-medium"
    "claude-sonnet-5-5-high"
    "gpt-oss-120b-medium"})

(def root-funding-sources
  "Valid root funding parent identifiers that mint initial experiment supply."
  #{:genesis-custody :treasury})

(defn normalize-domain
  "Normalizes a DNS domain name to lowercase without trailing dots."
  [domain]
  (-> (str domain)
      str/trim
      str/lower-case
      (str/replace #"\.+$" "")))

(defn domain-allowed?
  "Returns true if `qname` matches any domain (exact or subdomain) in `allow-list`."
  [qname allow-list]
  (let [q (normalize-domain qname)]
    (boolean
     (some (fn [entry]
             (let [a (normalize-domain entry)]
               (and (not (str/blank? a))
                    (or (= q a)
                        (str/ends-with? q (str "." a))))))
           allow-list))))

(defn validate-node-config
  "Validates a single node configuration map per `INV-D16-1`."
  [node-cfg]
  (let [{:keys [node-id parent-id start-balance model-type initial-prompt dns-allow-list]} node-cfg]
    (cond
      (not (keyword? node-id))
      {:ok? false :error :invalid-node-id :node-id node-id}

      (not (keyword? parent-id))
      {:ok? false :error :invalid-parent-id :node-id node-id}

      (or (not (integer? start-balance)) (neg? start-balance))
      {:ok? false :error :invalid-start-balance :node-id node-id}

      (not (contains? supported-agy-models model-type))
      {:ok? false :error :unsupported-model-type :node-id node-id :model-type model-type}

      (or (not (string? initial-prompt)) (str/blank? initial-prompt))
      {:ok? false :error :blank-initial-prompt :node-id node-id}

      (or (not (sequential? dns-allow-list))
          (empty? dns-allow-list)
          (not (every? #(and (string? %) (not (str/blank? %))) dns-allow-list)))
      {:ok? false :error :invalid-dns-allow-list :node-id node-id}

      :else
      {:ok? true :node-id node-id})))

(defn validate-experiment-config
  "Validates a full multi-node experiment configuration map and resolves hierarchical
   parent-child funding (`INV-D16-1`)."
  [exp-cfg]
  (let [nodes (:nodes exp-cfg)]
    (cond
      (or (not (map? exp-cfg))
          (str/blank? (str (:experiment-id exp-cfg))))
      {:ok? false :error :missing-experiment-id}

      (or (not (sequential? nodes)) (empty? nodes))
      {:ok? false :error :empty-nodes}

      :else
      (let [node-validations (mapv validate-node-config nodes)
            first-err (first (remove :ok? node-validations))
            node-ids (mapv :node-id nodes)
            node-id-set (set node-ids)]
        (cond
          first-err
          first-err

          (not= (count node-ids) (count node-id-set))
          {:ok? false :error :duplicate-node-ids}

          :else
          (let [unknown-parent (first (filter (fn [{:keys [parent-id node-id]}]
                                                (or (= parent-id node-id)
                                                    (and (not (contains? root-funding-sources parent-id))
                                                         (not (contains? node-id-set parent-id)))))
                                              nodes))]
            (if unknown-parent
              {:ok? false
               :error :invalid-parent-reference
               :node-id (:node-id unknown-parent)
               :parent-id (:parent-id unknown-parent)}
              (let [initial-map (into {} (map (juxt :node-id :start-balance) nodes))
                    effective-map (reduce
                                   (fn [acc {:keys [parent-id start-balance]}]
                                     (if (contains? node-id-set parent-id)
                                       (update acc parent-id - start-balance)
                                       acc))
                                   initial-map
                                   nodes)
                    neg-parent (first (filter #(neg? (val %)) effective-map))]
                (if neg-parent
                  {:ok? false
                   :error :insufficient-parent-balance
                   :parent-id (key neg-parent)
                   :remaining (val neg-parent)}
                  {:ok? true
                   :effective-balances effective-map})))))))))

(defn build-bwrap-command
  "Pure `.cljc` builder for the exact `bwrap` command-line vector isolating a node (`INV-D16-2`).
   - `:review` mode: `--ro-bind / /` (real host repos strictly read-only), masks sensitive dirs.
   - `:implement` mode: masks real host repos with `--tmpfs` and binds ONLY `:disposable-copy-dir` writable."
  [exp-ctx node-ctx inner-cmd-vec]
  (let [mode (or (:mode exp-ctx) :review)
        user-home (or (:user-home exp-ctx) "/home/simonpure")
        repo-ssh (:repo-ssh exp-ctx)
        nodes-root (:nodes-root-dir exp-ctx)
        host-repo-dirs (or (:host-repo-dirs exp-ctx) [])
        node-dir (:node-dir node-ctx)
        workspace-dir (:workspace-dir node-ctx)
        state-dir (or (:state-dir node-ctx) (str workspace-dir "/data"))
        bootstrap (or (:bootstrap exp-ctx) "https://bitecho.org/devnet/bootstrap.txt")
        gemini-dir (:gemini-dir node-ctx)
        oauth-path (:oauth-token-path exp-ctx)
        resolv-conf (:resolv-conf-path node-ctx)
        nsswitch-conf (:nsswitch-conf-path node-ctx)
        hosts-path (:hosts-path node-ctx)
        copy-dir (:disposable-copy-dir node-ctx)
        gemini-root (str user-home "/.gemini")
        base-args (cond-> ["bwrap"
                           "--ro-bind" "/" "/"
                           "--dev" "/dev"
                           "--proc" "/proc"
                           "--unshare-pid"
                           "--unshare-ipc"
                           "--unshare-uts"
                           "--die-with-parent"
                           "--tmpfs" "/tmp"
                           "--tmpfs" "/run"
                           "--dir" "/run/systemd/resolve"
                           "--tmpfs" (str user-home "/.cache")
                           "--tmpfs" (str user-home "/.ssh")]
                    repo-ssh (into ["--tmpfs" repo-ssh])
                    nodes-root (into ["--tmpfs" nodes-root])
                    node-dir (into ["--bind" node-dir node-dir])
                    ;; MEALY-BIP-002 M1 (after --ro-bind / /):
                    ;; Bind ~/.gemini RW so atomic rename(tmp, jetski-standalone-oauth-token) and
                    ;; sibling .lock files work natively with zero EBUSY; mask IDE/browser profiles;
                    ;; then overlay per-twin gemini-dir onto ~/.gemini/antigravity-cli for isolation.
                    gemini-dir (into ["--bind" gemini-root gemini-root
                                      "--tmpfs" (str gemini-root "/antigravity")
                                      "--tmpfs" (str gemini-root "/antigravity-browser-profile")
                                      "--bind" gemini-dir (str gemini-root "/antigravity-cli")]))
        mode-args (if (= :implement mode)
                    (vec (concat (mapcat (fn [d] ["--tmpfs" d]) host-repo-dirs)
                                 (when copy-dir
                                   ["--bind" copy-dir copy-dir])))
                    [])
        oauth-args (if (and oauth-path (not (str/starts-with? (str oauth-path) (str gemini-root "/"))))
                     ["--bind" oauth-path oauth-path]
                     [])
        etc-args (cond-> []
                   resolv-conf (into ["--ro-bind" resolv-conf "/etc/resolv.conf"])
                   nsswitch-conf (into ["--ro-bind" nsswitch-conf "/etc/nsswitch.conf"])
                   hosts-path (into ["--ro-bind" hosts-path "/etc/hosts"])
                   true (into ["--setenv" "PATH" (str workspace-dir "/bin:" user-home "/.local/bin:/usr/local/bin:/usr/bin:/bin")
                               "--setenv" "BITECHO_NODE_ID" (name (:node-id node-ctx))
                               "--setenv" "BITECHO_NODE_WORKSPACE" (str workspace-dir)
                               "--setenv" "BITECHO_STATE_DIR" (str state-dir)
                               "--setenv" "BITECHO_BOOTSTRAP" (str bootstrap)
                               "--setenv" "BITECHO_DNS_PORT" (str (get-in node-ctx [:dns-server :port] 0))
                               "--chdir" (str (if (and (= :implement mode) copy-dir) copy-dir workspace-dir))
                               "--"]))]
    (vec (concat base-args mode-args oauth-args etc-args inner-cmd-vec))))
