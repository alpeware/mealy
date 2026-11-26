(ns mealy.intelligence.port
  "MEALY-BIP-001 M2: Canonical Intelligence-Port Contract.

   Defines one canonical request/response shape, one 1-arity generate signature
   `(fn [req] -> resp)`, and a formal session lifecycle protocol (`IIntelligencePort`).
   Eliminates ad-hoc 3->2->1 ArityException probing across capabilities.

   100% pure cross-platform .cljc (JVM, Node.js, Browser)."
  (:require [clojure.string :as str]))

;; =============================================================================
;; 1. Session Lifecycle Protocol
;; =============================================================================

(defprotocol IIntelligencePort
  "Canonical intelligence capability port contract with explicit session lifecycle."
  (start-session! [this opts]
    "Initializes any underlying inference session or transport and returns the started port.")
  (generate! [this req]
    "Executes one inference turn with a canonical request map `{:prompt <str> ...}`
     and returns a canonical response map `{:text <str> ...}` (or `{:error true :reason <str>}`).")
  (stop-session! [this]
    "Cleanly tears down any underlying inference session or transport and returns nil."))

;; =============================================================================
;; 2. Pure Request / Response Normalization & Validation
;; =============================================================================

(defn normalize-request
  "Normalizes a prompt string or request map into the canonical intelligence request shape:
   `{:prompt <string> :opts <map> :model <string, optional> :messages <vec, optional> :session <any, optional>}`."
  ([req-or-prompt]
   (normalize-request req-or-prompt nil))
  ([req-or-prompt defaults]
   (let [base (cond
                (map? req-or-prompt) req-or-prompt
                (string? req-or-prompt) {:prompt req-or-prompt}
                (nil? req-or-prompt) {:prompt ""}
                :else {:prompt (str req-or-prompt)})
         merged (merge (when (map? defaults) defaults) base)
         prompt (if (string? (:prompt merged))
                  (:prompt merged)
                  (str (or (:prompt merged) "")))
         opts (merge (when (map? (:opts defaults)) (:opts defaults))
                     (when (map? (:opts base)) (:opts base)))]
     (cond-> (assoc merged
                    :prompt prompt
                    :opts (or opts {}))
       (and (contains? merged :model) (nil? (:model merged)))
       (dissoc :model)))))

(defn normalize-response
  "Validates and normalizes an intelligence response map.
   Requires a map containing either `{:text <string>}` or `{:error true :reason <string>}`.
   Throws `ex-info` loudly on malformed responses (zero silent failures)."
  [resp]
  (cond
    (not (map? resp))
    (throw (ex-info "Invalid intelligence response: expected map with :text or :error"
                    {:error :invalid-intelligence-response
                     :response resp}))

    (:error resp)
    (let [reason (or (:reason resp) "Intelligence port error")]
      (assoc resp
             :error true
             :reason (if (and (string? reason) (not (str/blank? reason)))
                       reason
                       (str reason))))

    (string? (:text resp))
    resp

    :else
    (throw (ex-info "Invalid intelligence response: map missing string :text key"
                    {:error :invalid-intelligence-response
                     :response resp}))))

;; =============================================================================
;; 3. Lifecycle & Canonical 1-Arity Invocation
;; =============================================================================

(defn start-port!
  "Starts an `IIntelligencePort` instance (or returns a plain 1-arity fn unchanged)."
  [port-or-fn opts]
  (if (satisfies? IIntelligencePort port-or-fn)
    (or (start-session! port-or-fn (or opts {})) port-or-fn)
    port-or-fn))

(defn stop-port!
  "Stops an `IIntelligencePort` instance (no-op for plain functions)."
  [port-or-fn]
  (when (satisfies? IIntelligencePort port-or-fn)
    (stop-session! port-or-fn))
  nil)

(defn invoke-port!
  "Invokes an `IIntelligencePort` or canonical 1-arity `(fn [req] -> resp)` with a
   normalized request map, returning a validated canonical response map.
   Never probes multiple arities; wrong-arity functions fail loudly."
  ([port-or-fn req-or-prompt]
   (invoke-port! port-or-fn req-or-prompt nil))
  ([port-or-fn req-or-prompt defaults]
   (let [req (normalize-request req-or-prompt defaults)
         raw (cond
               (satisfies? IIntelligencePort port-or-fn)
               (generate! port-or-fn req)

               (ifn? port-or-fn)
               (port-or-fn req)

               :else
               (throw (ex-info "Intelligence port must satisfy IIntelligencePort or be a 1-arity function"
                               {:error :invalid-intelligence-port
                                :port port-or-fn})))]
     (normalize-response raw))))
