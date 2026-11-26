(ns mealy.intelligence.adapters.agy-remote
  "MEALY-BIP-001 M3: Inverted (Host-Driven) Intelligence Adapter Contract & `agy-remote`.

   Unlike downward adapters (`hatch`, `agy`) that invoke an LLM subprocess or socket,
   an inverted adapter yields control upward to a host harness (e.g., Antigravity
   `define_subagent`) in two pure phases:

   1. `prepare-turn` / `begin-turn`: normalizes a request into a prompt envelope and
      an opaque, serializable `:pending-turn` checkpoint.
   2. `finish-turn` / `complete-turn`: validates `:pending-turn` + the host's
      completion payload and returns a canonical `mealy.intelligence.port` response.

   100% pure cross-platform .cljc (JVM, Node.js, Browser)."
  (:require [clojure.string :as str]
            [mealy.graph.cas :as cas]
            [mealy.intelligence.port :as port]))

;; =============================================================================
;; 1. Inverted Adapter Protocol (Adapter Contract v2)
;; =============================================================================

(defprotocol IInvertedIntelligenceAdapter
  "Host-driven (inverted) intelligence adapter contract.
   Phase 1 (`begin-turn`) emits a prompt envelope + serializable `:pending-turn` token.
   Phase 2 (`complete-turn`) binds the host's completion to `:pending-turn`."
  (begin-turn [this req]
    "Prepares an inference turn from `req` and returns
     `{:status :awaiting-host-completion :turn-id <str> :prompt <str> :pending-turn <map> ...}`.")
  (complete-turn [this pending-turn completion]
    "Binds `completion` (string or response map) to `pending-turn` and returns a
     validated canonical `mealy.intelligence.port` response map."))

;; =============================================================================
;; 2. Pure Turn Preparation & Completion
;; =============================================================================

(defn- sanitize-value-for-token
  "Recursively strips non-serializable function values from `v` so `:pending-turn` is pure data."
  [v]
  (cond
    (fn? v) nil
    (map? v) (reduce-kv (fn [acc k val]
                          (if (fn? val)
                            acc
                            (assoc acc k (sanitize-value-for-token val))))
                        {}
                        v)
    (vector? v) (into [] (comp (remove fn?) (map sanitize-value-for-token)) v)
    (sequential? v) (into [] (comp (remove fn?) (map sanitize-value-for-token)) v)
    :else v))

(defn- sanitize-request-for-token
  "Recursively strips non-serializable function values from `req` so `:pending-turn` is pure data."
  [req]
  (sanitize-value-for-token (or req {})))

(defn- compute-turn-id
  "Derives a deterministic turn identifier from the normalized request and optional chain tip."
  [req chain-tip]
  (or (:turn-id req)
      (str "turn-"
           (subs (cas/sha256-str
                  (pr-str {:prompt (:prompt req)
                           :system (:system req)
                           :messages (:messages req)
                           :model (:model req)
                           :chain-tip chain-tip
                           :nonce (:nonce req)}))
                 0 16))))

(defn prepare-turn
  "Pure Phase 1 of `agy-remote`: normalizes `req-or-prompt` and produces a prompt
   envelope plus a serializable `:pending-turn` checkpoint token."
  ([req-or-prompt]
   (prepare-turn req-or-prompt nil))
  ([req-or-prompt opts]
   (let [cfg (or opts {})
         req (port/normalize-request req-or-prompt cfg)
         chain-tip (or (:chain-tip req) (:chain-tip cfg))
         turn-id (compute-turn-id req chain-tip)
         sys (or (:system req) (:system cfg))
         json-schema (or (:json-schema req) (:json-schema cfg))
         messages (:messages req)
         prompt (:prompt req)
         pending-turn (cond-> {:adapter :agy-remote
                               :version 1
                               :turn-id turn-id
                               :request (sanitize-request-for-token req)}
                        chain-tip (assoc :chain-tip chain-tip)
                        (:created-at-ms cfg) (assoc :created-at-ms (:created-at-ms cfg)))]
     (cond-> {:status :awaiting-host-completion
              :adapter :agy-remote
              :turn-id turn-id
              :prompt prompt
              :pending-turn pending-turn}
       (and (string? sys) (not (str/blank? sys))) (assoc :system sys)
       (sequential? messages) (assoc :messages (vec messages))
       (map? json-schema) (assoc :json-schema json-schema)
       (string? (:model req)) (assoc :model (:model req))))))

(defn validate-pending-turn!
  "Validates that `pending-turn` is a well-formed `:agy-remote` v1 checkpoint token.
   Throws `ex-info` loudly on malformed, unsupported-version, or mismatched tokens."
  [pending-turn]
  (when-not (map? pending-turn)
    (throw (ex-info "Invalid :pending-turn token: expected map"
                    {:error :invalid-pending-turn
                     :pending-turn pending-turn})))
  (when-not (= :agy-remote (keyword (:adapter pending-turn)))
    (throw (ex-info "Invalid :pending-turn token: unexpected :adapter"
                    {:error :invalid-pending-turn
                     :adapter (:adapter pending-turn)})))
  (when-not (= 1 (:version pending-turn))
    (throw (ex-info "Invalid :pending-turn token: unsupported :version"
                    {:error :invalid-pending-turn
                     :version (:version pending-turn)})))
  (let [tid (:turn-id pending-turn)]
    (when-not (and (string? tid) (not (str/blank? tid)))
      (throw (ex-info "Invalid :pending-turn token: missing non-blank :turn-id"
                      {:error :invalid-pending-turn
                       :pending-turn pending-turn}))))
  pending-turn)

(defn finish-turn
  "Pure Phase 2 of `agy-remote`: validates `pending-turn` and normalizes `completion`
   into a canonical `mealy.intelligence.port` response map."
  [pending-turn completion]
  (let [token (validate-pending-turn! pending-turn)
        raw-resp (cond
                   (string? completion) {:text completion}
                   (map? completion) completion
                   :else (throw (ex-info "Invalid host completion: expected string or map"
                                         {:error :invalid-host-completion
                                          :completion completion
                                          :turn-id (:turn-id token)})))
        norm (port/normalize-response raw-resp)]
    (assoc norm
           :adapter :agy-remote
           :turn-id (:turn-id token))))

;; =============================================================================
;; 3. AgyRemoteAdapter Record (Inverted + Optional Host Callback IIntelligencePort)
;; =============================================================================

#_{:clj-kondo/ignore [:missing-docstring]}
(defrecord AgyRemoteAdapter [config state]
  IInvertedIntelligenceAdapter
  (begin-turn [_this req]
    (prepare-turn req config))
  (complete-turn [_this pending-turn completion]
    (finish-turn pending-turn completion))

  port/IIntelligencePort
  (start-session! [_this opts]
    (let [merged (merge (or config {}) (or opts {}))]
      (when state
        (reset! state {:status :started :config (sanitize-request-for-token merged)}))
      (->AgyRemoteAdapter merged state)))
  (generate! [this req]
    (let [envelope (begin-turn this req)
          host-fn (:host-complete-fn config)]
      (if (ifn? host-fn)
        (let [completion (host-fn envelope)]
          (complete-turn this (:pending-turn envelope) completion))
        (throw (ex-info "agy-remote requires host completion (no :host-complete-fn bound)"
                        {:error :awaiting-host-completion
                         :envelope envelope})))))
  (stop-session! [_this]
    (when state
      (reset! state {:status :stopped}))
    nil))

(defn make-agy-remote-adapter
  "Constructs an `AgyRemoteAdapter` implementing both `IInvertedIntelligenceAdapter`
   and `mealy.intelligence.port/IIntelligencePort`."
  ([]
   (make-agy-remote-adapter {}))
  ([config]
   (->AgyRemoteAdapter (or config {}) (atom {:status :initialized}))))
