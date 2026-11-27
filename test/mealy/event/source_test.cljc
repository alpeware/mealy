(ns mealy.event.source-test
  "MEALY-BIP-001 M4 (Event-source port + standard middleware machinery) generative & unit tests."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [mealy.event.source :as src]))

(defspec ^{:doc "M4 generative invariant: every event processed by apply-middleware is either accepted or dropped with a counted diagnostic (zero silent drops)."}
  prop-middleware-accounting-conservation
  60
  (prop/for-all [events (gen/vector
                         (gen/hash-map
                          :id (gen/elements ["m1" "m2" "m3" "m4" "m5" "m6"])
                          :from (gen/elements ["self" "peer-a" "peer-b" "sibling"])
                          :kind (gen/elements [:dm :broadcast])
                          :text (gen/elements ["hello" "ping @me" "chatter"]))
                         1 20)
                 max-per-window (gen/choose 1 5)]
                (let [init (src/init-middleware-state
                            {:self-id "self"
                             :allowed-broadcast-senders #{"peer-a"}
                             :mention-tokens ["@me"]
                             :max-per-window max-per-window
                             :window-ms 60000})
                      {:keys [state verdicts]}
                      (reduce (fn [{:keys [state verdicts t]} ev]
                                (let [[st' v] (src/apply-middleware state ev t)]
                                  {:state st'
                                   :verdicts (conj verdicts v)
                                   :t (+ t 1000)}))
                              {:state init :verdicts [] :t 10000}
                              events)
                      diag (:diagnostics state)
                      total-counted (+ (:accepted diag)
                                       (:self-filtered diag)
                                       (:duplicate-dropped diag)
                                       (:ping-pong-filtered diag)
                                       (:rate-limited diag))
                      drops (filter #(= :drop (:action %)) verdicts)]
                  (and (= (count events) total-counted)
                       (= (:accepted diag) (count (filter #(= :accept (:action %)) verdicts)))
                       (<= (:accepted diag) max-per-window)
                       (every? #(and (keyword? (:reason %))
                                     (= :diagnose (get-in % [:diagnose :effect])))
                               drops)))))

(defspec ^{:doc "M4 generative invariant: duplicate event IDs are never accepted twice within the dedup window."}
  prop-dedup-never-accepts-twice
  50
  (prop/for-all [id gen/string-alphanumeric]
                (let [ev {:id (str "id-" id) :from "peer-a" :kind :dm :text "hi"}
                      st0 (src/init-middleware-state {:self-id "self" :max-per-window 10})
                      [st1 v1] (src/apply-middleware st0 ev 1000)
                      [st2 v2] (src/apply-middleware st1 ev 2000)]
                  (and (= :accept (:action v1))
                       (= :drop (:action v2))
                       (= :duplicate-dropped (:reason v2))
                       (= 1 (get-in st2 [:diagnostics :duplicate-dropped]))))))

(deftest event-source-protocol-and-middleware-test
  (testing "IEventSource protocol poll + close contract"
    (let [closed? (atom false)
          queue (atom [{:id "e1" :from "peer-a" :kind :dm :text "hello"}])
          source (reify src/IEventSource
                   (poll-event! [_ cursor _timeout-ms]
                     (if-let [ev (first @queue)]
                       (do (swap! queue subvec 1)
                           {:event ev :cursor (inc (long cursor))})
                       {:event nil :cursor (long cursor)}))
                   (close-source! [_]
                     (reset! closed? true)
                     nil))]
      (is (= {:event {:id "e1" :from "peer-a" :kind :dm :text "hello"} :cursor 1}
             (src/poll-event! source 0 1000)))
      (is (= {:event nil :cursor 1}
             (src/poll-event! source 1 1000)))
      (src/close-source! source)
      (is (true? @closed?))))

  (testing "anti-ping-pong allows mentions and DMs, drops unaddressed sibling broadcasts"
    (let [st0 (src/init-middleware-state {:self-id "me"
                                          :allowed-broadcast-senders #{"mealy-1"}
                                          :mention-tokens ["mealy-agy-sonnet"]})
          [st1 v1] (src/apply-middleware st0 {:id "b1" :from "sibling" :kind :broadcast :text "general chatter"} 1000)
          [st2 v2] (src/apply-middleware st1 {:id "b2" :from "sibling" :kind :broadcast :text "hey mealy-agy-sonnet!"} 2000)
          [_ v3] (src/apply-middleware st2 {:id "d1" :from "sibling" :kind :dm :text "direct msg"} 3000)]
      (is (= :drop (:action v1)))
      (is (= :ping-pong-filtered (:reason v1)))
      (is (= :accept (:action v2)))
      (is (= :accept (:action v3)))))

  (testing "rate-limit resets cleanly after window-ms elapses"
    (let [st0 (src/init-middleware-state {:self-id "me" :max-per-window 1 :window-ms 5000})
          [st1 v1] (src/apply-middleware st0 {:id "r1" :from "peer" :kind :dm :text "1"} 1000)
          [st2 v2] (src/apply-middleware st1 {:id "r2" :from "peer" :kind :dm :text "2"} 2000)
          [_ v3] (src/apply-middleware st2 {:id "r3" :from "peer" :kind :dm :text "3"} 7000)]
      (is (= :accept (:action v1)))
      (is (= :drop (:action v2)))
      (is (= :rate-limited (:reason v2)))
      (is (= :accept (:action v3))))))

(defspec ^{:doc "RCA F3 generative invariant: DM loop guard caps consecutive DMs per peer within window and emits counted :dm-loop-guarded diagnostics."}
  prop-dm-loop-guard-caps-consecutive-dms
  40
  (prop/for-all [limit (gen/choose 1 4)
                 extra (gen/choose 1 4)]
                (let [st0 (src/init-middleware-state {:self-id "me"
                                                      :max-per-window 100
                                                      :max-dm-per-peer-window limit
                                                      :dm-window-ms 60000})
                      total (+ limit extra)
                      {:keys [state verdicts]}
                      (reduce (fn [{:keys [state verdicts]} idx]
                                (let [ev {:id (str "dm-" idx) :from "peer-a" :kind :dm :text (str "hi " idx)}
                                      [st' v] (src/apply-middleware state ev (+ 1000 (* idx 1000)))]
                                  {:state st' :verdicts (conj verdicts v)}))
                              {:state st0 :verdicts []}
                              (range total))
                      accepted (count (filter #(= :accept (:action %)) verdicts))
                      loop-dropped (filter #(= :dm-loop-guarded (:reason %)) verdicts)]
                  (and (= limit accepted)
                       (= extra (count loop-dropped))
                       (= extra (get-in state [:diagnostics :dm-loop-guarded]))
                       (every? #(= :diagnose (get-in % [:diagnose :effect])) loop-dropped)))))
