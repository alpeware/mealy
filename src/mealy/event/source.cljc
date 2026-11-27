(ns mealy.event.source
  "MEALY-BIP-001 M4: Event-Source Port & Standard Middleware Machinery.

   Defines the transport-agnostic `IEventSource` protocol and a pure Sans-IO
   middleware pipeline providing self-filtering, bounded deduplication,
   anti-ping-pong broadcast gating, and sliding-window rate limiting.

   Every dropped event produces a counted `:diagnose` effect (zero silent drops).
   Concrete Bitecho / network ingress drivers live in Hive (HIVE-BIP-001 H3).

   100% pure cross-platform .cljc (JVM, Node.js, Browser)."
  (:require [clojure.string :as str]))

;; =============================================================================
;; 1. Abstract Event-Source Port Protocol
;; =============================================================================

(defprotocol IEventSource
  "Transport-agnostic event source contract."
  (poll-event! [this cursor timeout-ms]
    "Polls for the next event strictly after `cursor`, waiting up to `timeout-ms`.
     Returns `{:event <map-or-nil> :cursor <next-cursor>}`.")
  (close-source! [this]
    "Cleanly releases any underlying source resources and returns nil."))

;; =============================================================================
;; 2. Pure Middleware State & Individual Guards
;; =============================================================================

(defn init-middleware-state
  "Constructs initial pure middleware state with bounded dedup, anti-ping-pong,
   and sliding-window rate-limit configuration plus counted diagnostics."
  ([]
   (init-middleware-state {}))
  ([opts]
   {:self-id (:self-id opts)
    :allowed-broadcast-senders (set (or (:allowed-broadcast-senders opts) #{}))
    :mention-tokens (mapv #(str/lower-case (str %)) (or (:mention-tokens opts) []))
    :max-per-window (long (or (:max-per-window opts) 10))
    :window-ms (long (or (:window-ms opts) 300000))
    :max-dm-per-peer-window (when (some? (:max-dm-per-peer-window opts))
                              (long (:max-dm-per-peer-window opts)))
    :dm-window-ms (long (or (:dm-window-ms opts) (:window-ms opts) 300000))
    :max-seen-ids (long (or (:max-seen-ids opts) 10000))
    :seen-ids #{}
    :seen-order []
    :reply-timestamps []
    :dm-peer-timestamps {}
    :diagnostics {:accepted 0
                  :self-filtered 0
                  :duplicate-dropped 0
                  :ping-pong-filtered 0
                  :dm-loop-guarded 0
                  :rate-limited 0}}))

(defn- event-id-of
  [event]
  (or (:id event) (:msg-id event) (:msg_id event) (:event-id event) (:event_id event)))

(defn- make-drop
  [state reason event]
  [(update-in state [:diagnostics reason] (fnil inc 0))
   {:action :drop
    :reason reason
    :event event
    :diagnose {:effect :diagnose
               :reason reason
               :event-id (event-id-of event)
               :from (:from event)}}])

(defn self-filter
  "Pure guard: drops events sent by `:self-id`."
  [state event _now-ms]
  (let [self-id (:self-id state)
        from (:from event)]
    (if (and (some? self-id) (= from self-id))
      (make-drop state :self-filtered event)
      [state {:action :pass}])))

(defn dedup-filter
  "Pure guard: drops events whose id has already been seen, maintaining a bounded
   FIFO eviction queue of size `:max-seen-ids`."
  [state event _now-ms]
  (if-let [eid (event-id-of event)]
    (if (contains? (:seen-ids state) eid)
      (make-drop state :duplicate-dropped event)
      (let [cap (max 1 (long (or (:max-seen-ids state) 10000)))
            order (conj (:seen-order state) eid)
            seen (conj (:seen-ids state) eid)
            [trimmed-order trimmed-seen]
            (if (> (count order) cap)
              (let [evicted (first order)]
                [(subvec order 1) (disj seen evicted)])
              [order seen])]
        [(assoc state
                :seen-order trimmed-order
                :seen-ids trimmed-seen)
         {:action :pass}]))
    [state {:action :pass}]))

(defn- mentions-self?
  [mention-tokens text]
  (when (and (seq mention-tokens) (string? text))
    (let [lower (str/lower-case text)]
      (boolean (some #(str/includes? lower %) mention-tokens)))))

(defn anti-ping-pong-filter
  "Pure guard: allows direct messages unconditionally; gates `:broadcast` events
   to `:allowed-broadcast-senders` (when non-empty) or explicit `:mention-tokens`."
  [state event _now-ms]
  (if (= (:kind event) :broadcast)
    (let [allowed (:allowed-broadcast-senders state)
          from (:from event)
          text (:text event)]
      (if (or (empty? allowed)
              (contains? allowed from)
              (mentions-self? (:mention-tokens state) text))
        [state {:action :pass}]
        (make-drop state :ping-pong-filtered event)))
    [state {:action :pass}]))

(defn rate-limit-filter
  "Pure guard: enforces at most `:max-per-window` accepted events within
   `:window-ms` relative to `now-ms`."
  [state event now-ms]
  (let [now (long now-ms)
        cutoff (- now (long (or (:window-ms state) 300000)))
        limit (long (or (:max-per-window state) 10))
        active (filterv #(> (long %) cutoff) (:reply-timestamps state))]
    (if (>= (count active) limit)
      (make-drop (assoc state :reply-timestamps active) :rate-limited event)
      [(assoc state :reply-timestamps (conj active now))
       {:action :pass}])))

(defn dm-loop-guard-filter
  "Pure guard (RCA F3): when `:max-dm-per-peer-window` is configured, bounds
   accepted `:dm` events per peer within `:dm-window-ms` and emits a counted
   `:dm-loop-guarded` `:diagnose` effect when exceeded."
  [state event now-ms]
  (let [limit (:max-dm-per-peer-window state)]
    (if (and (= :dm (:kind event)) (some? limit))
      (let [peer (or (:from event) :unknown)
            now (long now-ms)
            cutoff (- now (long (or (:dm-window-ms state) (:window-ms state) 300000)))
            active (filterv #(> (long %) cutoff) (get-in state [:dm-peer-timestamps peer] []))]
        (if (>= (count active) (long limit))
          (make-drop (assoc-in state [:dm-peer-timestamps peer] active) :dm-loop-guarded event)
          [(assoc-in state [:dm-peer-timestamps peer] (conj active now))
           {:action :pass}]))
      [state {:action :pass}])))

(def default-middleware-chain
  "Canonical ordered middleware chain: self-filter -> dedup -> anti-ping-pong -> dm-loop-guard -> rate-limit."
  [self-filter dedup-filter anti-ping-pong-filter dm-loop-guard-filter rate-limit-filter])

(defn apply-middleware
  "Runs `middleware-chain` (defaults to `default-middleware-chain`) over `event` at `now-ms`.
   Returns `[new-state {:action :accept :event event}]` or
   `[new-state {:action :drop :reason <kw> :event event :diagnose {:effect :diagnose ...}}]`."
  ([state event now-ms]
   (apply-middleware state event now-ms default-middleware-chain))
  ([state event now-ms middleware-chain]
   (loop [st state
          guards middleware-chain]
     (if (empty? guards)
       [(update-in st [:diagnostics :accepted] (fnil inc 0))
        {:action :accept :event event}]
       (let [guard-fn (first guards)
             [st' verdict] (guard-fn st event now-ms)]
         (if (= :drop (:action verdict))
           [st' verdict]
           (recur st' (rest guards))))))))
