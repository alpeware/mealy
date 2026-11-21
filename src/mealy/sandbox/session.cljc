(ns mealy.sandbox.session
  "Pure `.cljc` single-authority generation-tagged lifecycle reducer for sandboxed
   agent sessions (`AGENTS.md` Rules 4 & 5: zero competing atoms, zero silent drops).")

(defn init-session
  "Initializes a pure generation-tagged session state for a digital twin seat."
  [seat-id model-selector]
  {:seat-id seat-id
   :model-selector model-selector
   :phase :idle
   :generation 0
   :in-flight? false
   :last-error nil
   :dropped 0
   :turns-completed 0})

(defn transition
  "Pure lifecycle reducer `(transition session event) -> [new-session effects]`.
   Stale-generation events (`(:generation event) < (:generation session)`) are
   never silently ignored — they increment `:dropped` and emit a counted `:diagnose` effect."
  [session event]
  (let [ev-type (:event event)
        cur-gen (long (:generation session))
        ev-gen (:generation event)]
    (if (and (some? ev-gen) (< (long ev-gen) cur-gen))
      [(update session :dropped inc)
       [[:diagnose {:reason :stale-generation-callback
                    :seat-id (:seat-id session)
                    :event ev-type
                    :event-gen ev-gen
                    :current-gen cur-gen}]]]
      (case ev-type
        :start
        (let [next-gen (inc cur-gen)]
          [(assoc session
                  :phase :starting
                  :generation next-gen
                  :in-flight? false
                  :last-error nil)
           [[:spawn-session {:seat-id (:seat-id session)
                             :model-selector (:model-selector session)
                             :generation next-gen}]]])

        :started
        [(assoc session :phase :ready :last-error nil) []]

        :turn-request
        (if (and (= :ready (:phase session)) (not (:in-flight? session)))
          [(assoc session :in-flight? true)
           [[:send-turn {:seat-id (:seat-id session)
                         :generation cur-gen
                         :prompt (:prompt event)}]]]
          [(update session :dropped inc)
           [[:diagnose {:reason :turn-request-while-not-ready
                        :seat-id (:seat-id session)
                        :phase (:phase session)
                        :in-flight? (:in-flight? session)}]]])

        :turn-response
        (if (:in-flight? session)
          [(-> session
               (assoc :in-flight? false)
               (update :turns-completed inc))
           [[:emit-turn-response {:seat-id (:seat-id session)
                                  :generation cur-gen
                                  :text (:text event)}]]]
          [(update session :dropped inc)
           [[:diagnose {:reason :unexpected-turn-response
                        :seat-id (:seat-id session)
                        :generation cur-gen}]]])

        :timeout
        (let [next-gen (inc cur-gen)]
          [(assoc session
                  :phase :closed
                  :generation next-gen
                  :in-flight? false
                  :last-error :turn-timeout)
           [[:close-session {:seat-id (:seat-id session) :generation cur-gen}]
            [:diagnose {:reason :turn-timeout
                        :seat-id (:seat-id session)
                        :generation cur-gen}]]])

        :close
        (let [next-gen (inc cur-gen)]
          [(assoc session
                  :phase :closed
                  :generation next-gen
                  :in-flight? false)
           [[:close-session {:seat-id (:seat-id session) :generation cur-gen}]]])

        [(update session :dropped inc)
         [[:diagnose {:reason :unknown-session-event
                      :seat-id (:seat-id session)
                      :event ev-type}]]]))))
