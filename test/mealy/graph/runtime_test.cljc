(ns mealy.graph.runtime-test
  "Generative property and unit tests for the cross-platform .cljc Agent, Device, CAS, and Capability Graph Architecture."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [malli.core :as m]
            [mealy.cell.reducer :as reducer]
            [mealy.graph.binder :as binder]
            [mealy.graph.cas :as cas]
            [mealy.graph.runtime :as graph]
            [mealy.graph.schema :as schema]))

;; -----------------------------------------------------------------------------
;; Generators
;; -----------------------------------------------------------------------------

(def gen-edn-scalar
  "Generator for scalar EDN values."
  (gen/one-of [gen/int gen/double gen/string-alphanumeric gen/keyword gen/boolean]))

(def gen-edn-value
  "Generator for recursive EDN collections."
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of [(gen/vector inner 0 5)
                  (gen/map gen/keyword inner)]))
   gen-edn-scalar))

;; -----------------------------------------------------------------------------
;; 1. Property Test: CAS Store Roundtrip, Bitecho Blob Harmonization & SHA-256
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: CAS store roundtrips values and harmonizes with Bitecho Blobs."}
  prop-cas-store-roundtrip-and-bitecho-blob-harmonization
  50
  (prop/for-all [val gen-edn-value]
                (let [store (cas/create-cas-store)
                      ptr (cas/put! store val)
                      resolved (cas/resolve-ptr store ptr)
                      blob (cas/get-blob store ptr)
                      expected-bytes (if (string? val)
                                       (cas/utf8->bytes val)
                                       (cas/utf8->bytes (pr-str val)))
                      expected-hex (cas/sha256-bytes expected-bytes)]
                  (and (m/validate schema/CasPtrSchema ptr)
                       (cas/cas-ptr? ptr)
                       (= val resolved)
                       (= (:cas/cid ptr) (str "sha256:" expected-hex))
                       (= (:blob/id ptr) expected-hex)
                       (= (:blob/cid ptr) expected-hex)
                       (cas/verify-blob blob)
                       (= (:blob/id blob) expected-hex)
                       (= val (cas/resolve-ptr store {:blob/id expected-hex}))))))

;; -----------------------------------------------------------------------------
;; 2. Property & Unit Tests: A-D26-5 Header + A-CARB-D26-6 Float Canonicalization
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: primitive-array->le-bytes prefixes bitecho-tensor-v1 header and hashes deterministically."}
  prop-primitive-array-le-bytes-header-and-float-canonicalization
  50
  (prop/for-all [vals (gen/not-empty (gen/vector (gen/double* {:infinite? false :NaN? false :min -1000.0 :max 1000.0}) 1 16))]
                (let [n (count vals)
                      arr1 #?(:clj (float-array (map float vals))
                              :cljs (js/Float32Array. (clj->js vals)))
                      arr2 #?(:clj (float-array (map float vals))
                              :cljs (js/Float32Array. (clj->js vals)))
                      bs1 (cas/primitive-array->le-bytes arr1)
                      bs2 (cas/primitive-array->le-bytes arr2)
                      expected-hdr (str "bitecho-tensor-v1|f32|[" n "]\n")
                      hdr-str (subs (cas/bytes->utf8 bs1) 0 (count expected-hdr))]
                  (and (= expected-hdr hdr-str)
                       (= (cas/sha256-bytes bs1) (cas/sha256-bytes bs2))
                       (= (cas/primitive-array-cid arr1) (cas/primitive-array-cid arr2))))))

(deftest test-ieee754-zero-and-nan-canonicalization
  (testing "A-D26-5 domain prefix and A-CARB-D26-6 IEEE 754 -0.0 -> +0.0 and NaN canonicalization"
    (is (str/starts-with? (cas/tensor-header-str :f32 [4]) "bitecho-tensor-v1|f32|[4]\n"))
    (is (= {:a 1} (edn/read-string (pr-str {:a 1}))))
    #?(:clj
       (let [pos-zero (float 0.0)
             neg-zero (Float/intBitsToFloat (unchecked-int 0x80000000))
             nan-1 (Float/intBitsToFloat 0x7fc00000)
             nan-2 (Float/intBitsToFloat 0x7fc00123)
             nan-3 (Float/intBitsToFloat (unchecked-int 0xffc00001))
             arr-a (float-array [pos-zero 1.5 nan-1 -4.25])
             arr-b (float-array [neg-zero 1.5 nan-2 -4.25])
             arr-c (float-array [neg-zero 1.5 nan-3 -4.25])
             bs-a (cas/primitive-array->le-bytes arr-a)
             bs-b (cas/primitive-array->le-bytes arr-b)
             bs-c (cas/primitive-array->le-bytes arr-c)
             hdr "bitecho-tensor-v1|f32|[4]\n"]
         (is (str/starts-with? (cas/bytes->utf8 bs-a) hdr))
         (is (= (seq bs-a) (seq bs-b)))
         (is (= (seq bs-a) (seq bs-c)))
         (is (= (cas/primitive-array-cid arr-a) (cas/primitive-array-cid arr-b)))
         (is (= (cas/primitive-array-cid arr-a) (cas/primitive-array-cid arr-c)))

         (let [d-pos-zero 0.0
               d-neg-zero (Double/longBitsToDouble (unchecked-long 0x8000000000000000))
               d-nan-1 (Double/longBitsToDouble 0x7ff8000000000000)
               d-nan-2 (Double/longBitsToDouble 0x7ff8000000000abc)
               d-arr-a (double-array [d-pos-zero d-nan-1 42.0])
               d-arr-b (double-array [d-neg-zero d-nan-2 42.0])]
           (is (= (cas/primitive-array-cid d-arr-a)
                  (cas/primitive-array-cid d-arr-b)))
           (is (str/starts-with? (cas/bytes->utf8 (cas/primitive-array->le-bytes d-arr-a))
                                 "bitecho-tensor-v1|f64|[3]\n")))))))

;; -----------------------------------------------------------------------------
;; 3. Property Test: Mealy Hash-Chain Tamper-Evidence & Replay Determinism
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: verify-event-log-chain detects any tampered envelope in the log."}
  prop-mealy-hash-chain-tamper-evidence
  50
  (prop/for-all [inputs (gen/not-empty (gen/vector gen/int 1 10))
                 tamper-field (gen/elements [:event/tx :event/prev-hash :event/hash :event/payload])]
                (let [counter-hiccup
                      [:agent {:id :counter-agent :ins [:in] :outs [:out] :requires {}}
                       [:mealy {:id :counter
                                :ins [:in]
                                :outs [:out]
                                :init-state {:count 0}
                                :step (fn [state _in-port payload]
                                        (let [next-c (+ (:count state) payload)]
                                          [{:count next-c} {:out [next-c]}]))}]
                       [:conn [:agent/in :in] [:counter :in]]
                       [:conn [:counter :out] [:agent/out :out]]]

                      inst (graph/compile-graph counter-hiccup)
                      executed (reduce (fn [acc inp]
                                         (-> acc
                                             (graph/enqueue-input :in inp)
                                             graph/run-graph!))
                                       inst
                                       inputs)
                      log (:event-log executed)]
                  (and (graph/verify-event-log-chain log)
                       (let [idx (rand-int (count log))
                             tampered-log (update-in log [idx tamper-field]
                                                     (fn [v]
                                                       (if (int? v)
                                                         (+ v 999)
                                                         (str v "_tampered"))))]
                         (try
                           (graph/verify-event-log-chain tampered-log)
                           false
                           (catch #?(:clj Exception :cljs :default) _
                             true)))))))

(defspec ^{:doc "Generative property: replay-graph reproduces exact node-states and outbox with zero capabilities."}
  prop-deterministic-replay-identity
  50
  (prop/for-all [prompts (gen/not-empty (gen/vector gen/string-alphanumeric 1 6))]
                (let [agent-hiccup
                      [:agent {:id :llm-turn-agent :ins [:user-prompt] :outs [:reply] :requires {:cap/llm :any}}
                       [:mealy {:id :turn-loop
                                :ins [:prompt :llm-resp]
                                :outs [:call-llm :final-reply]
                                :init-state {:turns 0}
                                :step (fn [state in-port payload]
                                        (case in-port
                                          :prompt
                                          [(update state :turns inc)
                                           {:call-llm [(str payload " (turn " (inc (:turns state)) ")")]}]
                                          :llm-resp
                                          [state
                                           {:final-reply [(str "Echo: " payload)]}]))}]
                       [:conn [:agent/in :user-prompt] [:turn-loop :prompt]]
                       [:conn [:turn-loop :call-llm] [:cap/llm :generate]]
                       [:conn [:cap/llm :generate] [:turn-loop :llm-resp]]
                       [:conn [:turn-loop :final-reply] [:agent/out :reply]]]

                      mock-llm (fn [_in-port payload]
                                 {:generate [(str "MockLLM[" payload "]")]})
                      inst (graph/compile-graph agent-hiccup {:capabilities {:llm mock-llm}})
                      executed (reduce (fn [acc prompt]
                                         (-> acc
                                             (graph/enqueue-input :user-prompt prompt)
                                             graph/run-graph!))
                                       inst
                                       prompts)
                      replayed (graph/replay-graph agent-hiccup (:event-log executed))]
                  (and (= (:node-states executed) (:node-states replayed))
                       (= (:outbox executed) (:outbox replayed))
                       (= (count (:event-log executed)) (count (:event-log replayed)))))))

;; -----------------------------------------------------------------------------
;; 4. Property & Unit Tests: Frozen Kernel [:verify] Gate Protection
;; -----------------------------------------------------------------------------

(defspec ^{:doc "Generative property: frozen-kernel-verify-node blocks overrides of frozen kernel keys."}
  prop-frozen-kernel-verify-gate-rejects-protected-keys
  40
  (prop/for-all [frozen-kw (gen/elements (vec reducer/frozen-dispatch-values))
                 safe-kw (gen/elements [:custom-skill :rss-check :summarize :user-query])]
                (let [agent-hiccup
                      [:agent {:id :self-mod-agent
                               :ins [:propose]
                               :outs [:adopted :blocked]
                               :requires {}}
                       (graph/frozen-kernel-verify-node {:id :kernel-gate
                                                         :ins [:in]
                                                         :outs [:verified :rejected]})
                       [:conn [:agent/in :propose] [:kernel-gate :in]]
                       [:conn [:kernel-gate :verified] [:agent/out :adopted]]
                       [:conn [:kernel-gate :rejected] [:agent/out :blocked]]]
                      inst (graph/compile-graph agent-hiccup)
                      after-frozen (-> inst
                                       (graph/enqueue-input :propose {:dispatch-val frozen-kw
                                                                      :code (str "(defmethod handle-event " frozen-kw " [s e] s)")})
                                       graph/run-graph!)
                      after-safe (-> inst
                                     (graph/enqueue-input :propose {:dispatch-val safe-kw
                                                                    :code (str "(defmethod handle-event " safe-kw " [s e] s)")})
                                     graph/run-graph!)]
                  (and (empty? (get-in after-frozen [:outbox :adopted]))
                       (= 1 (count (get-in after-frozen [:outbox :blocked])))
                       (= :frozen-kernel-violation (:error (first (get-in after-frozen [:outbox :blocked]))))
                       (= frozen-kw (:frozen-key (first (get-in after-frozen [:outbox :blocked]))))
                       (= 1 (count (get-in after-safe [:outbox :adopted])))
                       (empty? (get-in after-safe [:outbox :blocked]))))))

(deftest test-frozen-kernel-sociocratic-keys-present
  (testing "mealy.cell.reducer/frozen-dispatch-values contains :evaluate-consent, :propose-handler, and :adopt-handler"
    (is (contains? reducer/frozen-dispatch-values :evaluate-consent))
    (is (contains? reducer/frozen-dispatch-values :propose-handler))
    (is (contains? reducer/frozen-dispatch-values :adopt-handler))
    (doseq [k [:evaluate-consent :propose-handler :adopt-handler]]
      (let [[tag res] (graph/verify-frozen-kernel {:code (str "(defmethod mealy.cell.reducer/handle-event " k " [s _] {:state s :actions []})")})]
        (is (= :rejected tag))
        (is (= :frozen-kernel-violation (:error res)))
        (is (= k (:frozen-key res)))))))

;; -----------------------------------------------------------------------------
;; 5. Binder & Capability Lifecycle Tests
;; -----------------------------------------------------------------------------

(deftest test-binder-and-capabilities
  (testing "Device compilation, capability binding, and EDN roundtrip of primitive array event logs"
    (let [dev-hiccup
          [:device {:id :test-dev}
           [:cap {:id :sci-eval :type :eval/sci :sandbox :agent}]
           [:cap {:id :cas-store :type :storage/cas}]
           [:cap {:id :term-out :type :io/terminal :quiet? true}]
           [:cap {:id :einsum-llm :type :compute/einsum :backend :uop-cpu}]]
          dev (binder/compile-device dev-hiccup)]
      (is (= :test-dev (:id dev)))
      (is (nil? (binder/stop-device! dev))))

    #?(:clj
       (let [f-arr (float-array [1.25 -3.5 9.75 4.0])
             agent-hiccup
             [:agent {:id :prim-array-agent
                      :ins [:trigger]
                      :outs [:max-idx]
                      :requires {:gpu :any}}
              [:mealy {:id :requester
                       :ins [:in]
                       :outs [:fwd]
                       :init-state {}
                       :step (fn [s _ p] [s {:fwd [p]}])}]
              [:mealy {:id :consumer
                       :ins [:logits]
                       :outs [:idx]
                       :init-state {:seen []}
                       :step (fn [s _ payload]
                               (let [idx (cond
                                           (cas/primitive-array? payload)
                                           (let [^floats arr payload]
                                             (first (apply max-key second (map-indexed vector arr))))
                                           (and (map? payload) (contains? payload :cas/argmax))
                                           (:cas/argmax payload)
                                           :else -1)]
                                 [(update s :seen conj idx) {:idx [idx]}]))}]
              [:conn [:agent/in :trigger] [:requester :in]]
              [:conn [:requester :fwd] [:cap/gpu :forward]]
              [:conn [:cap/gpu :logits] [:consumer :logits]]
              [:conn [:consumer :idx] [:agent/out :max-idx]]]
             mock-gpu (fn [_port _payload]
                        {:logits [f-arr]})
             inst (graph/compile-graph agent-hiccup {:capabilities {:gpu mock-gpu}})
             executed (-> inst
                          (graph/enqueue-input :trigger (int-array [10 42 7]))
                          graph/run-graph!)
             serialized-edn (pr-str (:event-log executed))
             deserialized-log (edn/read-string serialized-edn)
             replayed (graph/replay-graph agent-hiccup deserialized-log)]
         (is (not (str/includes? serialized-edn "#object[")))
         (is (graph/verify-event-log-chain deserialized-log))
         (is (= (:outbox executed) (:outbox replayed)))
         (is (= (:node-states executed) (:node-states replayed)))))))

(deftest test-f-d26-13-graph-runtime-replaces-bus-store-and-action-router
  (testing "F-D26-13: mealy.graph.runtime covers multi-subscriber event routing (bus), hash-chained event-sourcing/replay (store), and declarative [:cap/<name> <port>] capability invocation (action)"
    (let [cap-invocations (atom [])
          mock-net-cap (fn [in-port payload]
                         (swap! cap-invocations conj [in-port payload])
                         {:ack [{:delivered payload :port in-port}]})
          ;; Agent graph with 1 publisher node routing to 2 subscriber nodes (EventBus semantics)
          ;; and invoking [:cap/net :broadcast] (replacing mealy.action.core/execute)
          agent-hiccup
          [:agent {:id :bus-store-action-agent
                   :ins [:publish-in]
                   :outs [:sub-a-out :sub-b-out :net-ack-out]
                   :requires {:net :any}}
           [:mealy {:id :publisher
                    :ins [:in]
                    :outs [:topic-event :net-cmd]
                    :init-state {:published 0}
                    :step (fn [st _ msg]
                            [(update st :published inc)
                             {:topic-event [msg]
                              :net-cmd [{:topic :alerts :msg msg}]}])}]
           [:mealy {:id :subscriber-a
                    :ins [:on-event]
                    :outs [:out]
                    :init-state {:received []}
                    :step (fn [st _ msg]
                            (let [next-st (update st :received conj msg)]
                              [next-st {:out [(:received next-st)]}]))}]
           [:mealy {:id :subscriber-b
                    :ins [:on-event]
                    :outs [:out]
                    :init-state {:count 0}
                    :step (fn [st _ _msg]
                            (let [next-st (update st :count inc)]
                              [next-st {:out [(:count next-st)]}]))}]
           ;; Fan-out connections from [:publisher :topic-event] to both subscribers (EventBus pub/sub)
           [:conn [:agent/in :publish-in] [:publisher :in]]
           [:conn [:publisher :topic-event] [:subscriber-a :on-event]]
           [:conn [:publisher :topic-event] [:subscriber-b :on-event]]
           ;; Declarative capability connection (replaces imperative mealy.action.core/execute)
           [:conn [:publisher :net-cmd] [:cap/net :broadcast]]
           [:conn [:cap/net :ack] [:agent/out :net-ack-out]]
           [:conn [:subscriber-a :out] [:agent/out :sub-a-out]]
           [:conn [:subscriber-b :out] [:agent/out :sub-b-out]]]
          inst (graph/compile-graph agent-hiccup {:capabilities {:net mock-net-cap}})
          executed (-> inst
                       (graph/enqueue-input :publish-in "event-1")
                       graph/run-graph!
                       (graph/enqueue-input :publish-in "event-2")
                       graph/run-graph!)
          event-log (:event-log executed)
          ;; Zero-capability deterministic event-sourcing replay (replaces mealy.runtime.jvm.store)
          replayed (graph/replay-graph agent-hiccup event-log)]
      ;; 1. Both subscribers received both published events in order
      (is (= ["event-1" "event-2"] (get-in executed [:node-states :subscriber-a :received])))
      (is (= 2 (get-in executed [:node-states :subscriber-b :count])))
      ;; 2. Capability was invoked declaratively via [:cap/net :broadcast]
      (is (= 2 (count @cap-invocations)))
      (is (= [:broadcast {:topic :alerts :msg "event-1"}] (first @cap-invocations)))
      ;; 3. Hash-chained event log is valid and replays to the exact same state & outbox with zero capabilities
      (is (graph/verify-event-log-chain event-log))
      (is (= (:node-states executed) (:node-states replayed)))
      (is (= (:outbox executed) (:outbox replayed))))))
