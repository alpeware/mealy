(ns mealy.kb.device
  "In-Graph KB Query Dispatch & Device-Resident Verbalization Bridge.
   Pure Sans-IO core, 100% cross-platform .cljc (JVM, Node.js, Browser)."
  {:clj-kondo/config '{:linters {:missing-docstring {:level :off}}}}
  (:require [clojure.string :as str]))

;; ==============================================================================
;; 1. Relation Mapping & Host Reference Queries
;; ==============================================================================

(def RELATION-INDICES
  "Maps relation keywords to their stacked 0-based matrix slice indices."
  {:parent 0
   :sibling 1
   :ancestor 2})

(def INDEX-RELATIONS
  "Maps stacked matrix slice indices back to relation keywords."
  {0 :parent
   1 :sibling
   2 :ancestor})

(defn relation->index
  "Returns the integer matrix index for relation keyword `rel-kw`."
  [rel-kw]
  (get RELATION-INDICES rel-kw))

(defn index->relation
  "Returns the relation keyword for integer matrix index `idx`."
  [idx]
  (get INDEX-RELATIONS idx))

(defn query-host-kb-reference
  "Computes ground-truth relational answers directly from KB facts for entity c."
  [kb rel-kw ^long c ^long _num-entities]
  (let [parents-facts (or (get-in kb [:facts :parent]) #{})
        child->parents (reduce (fn [acc [p ch]] (update acc ch (fnil conj #{}) p)) {} parents-facts)]
    (case rel-kw
      :parent
      (vec (sort (get child->parents c #{})))

      :sibling
      (let [ps (get child->parents c #{})]
        (if (empty? ps)
          []
          (vec (sort (filter (fn [s]
                               (and (not= s c)
                                    (= ps (get child->parents s #{}))))
                             (keys child->parents))))))

      :ancestor
      (loop [frontier (get child->parents c #{})
             acc #{}]
        (if (empty? frontier)
          (vec (sort acc))
          (let [curr (first frontier)
                next-acc (conj acc curr)
                next-parents (remove next-acc (get child->parents curr #{}))]
            (recur (into (disj frontier curr) next-parents) next-acc)))))))

;; ==============================================================================
;; 2. Relation Matrix Construction & Cross-Platform Device Query Protocol
;; ==============================================================================

(defprotocol IDeviceKBBackend
  "Cross-platform protocol (.cljc) for device-resident KB relation table queries
   (supporting JVM UOp/ROCm, WebGPU storage buffers, and pure host/browser fallback)."
  (allocate-kb-table! [backend table-data num-entities] "Pins the [3 N N] relation table on the target device.")
  (query-kb-row! [backend device-table rel-idx arg-idx num-entities] "Gathers row [rel-idx, arg-idx, 0..N-1] from device table.")
  (release-kb-table! [backend device-table] "Releases device-resident relation table resources."))

(defrecord HostDeviceKBBackend []
  IDeviceKBBackend
  (allocate-kb-table! [_ table-data num-entities]
    {:table table-data :num-entities (long num-entities)})
  (query-kb-row! [_ {:keys [table]} rel-idx arg-idx num-entities]
    (let [n (long num-entities)
          offset (+ (* (long rel-idx) n n) (* (long arg-idx) n))]
      (mapv (fn [j] (double (aget table (int (+ offset j))))) (range n))))
  (release-kb-table! [_ _] nil))

(defn create-host-kb-backend
  "Constructs a pure cross-platform (.cljc) host/browser IDeviceKBBackend instance."
  []
  (->HostDeviceKBBackend))

(defn build-relation-matrices
  "Builds stacked [3 N N] float array/TypedArray for PARENT, SIBLING, and ANCESTOR relations.
   Row i corresponds to query entity i; entry [rel, i, j] = 1.0f if j is in rel(i)."
  [kb ^long num-entities]
  (let [n num-entities
        total-size (* 3 n n)
        table-data #?(:clj (float-array total-size)
                      :cljs (js/Float32Array. total-size))]
    (doseq [rel-kw [:parent :sibling :ancestor]]
      (let [rel-idx (long (relation->index rel-kw))
            rel-offset (* rel-idx n n)]
        (dotimes [c n]
          (let [answers (query-host-kb-reference kb rel-kw c n)
                row-offset (+ rel-offset (* c n))]
            (doseq [ans answers]
              (when (< (long ans) n)
                (aset table-data (int (+ row-offset (long ans))) (float 1.0))))))))
    {:table table-data
     :shape [3 n n]
     :num-entities n}))

(defn row-slice->entity-indices
  "Extracts non-zero entity indices where gathered activation > 0.5."
  [row-data]
  (let [n (count row-data)]
    (vec
     (sort
      (filter (fn [i]
                (> (double (nth row-data i)) 0.5))
              (range n))))))

;; ==============================================================================
;; 3. Token-ID Protocol Detection & Verbalization Bridge
;; ==============================================================================

(def DEFAULT-DIGIT-TOKENS
  "Gemma 4 single-token digit ID mappings."
  {0 236771
   1 236770
   2 236778
   3 236800
   4 236812
   5 236810
   6 236825
   7 236832
   8 236828
   9 236819})

(def TOKEN->DIGIT
  "Reverse map from Gemma 4 digit token ID to numeric digit."
  (into {} (map (fn [[k v]] [v k]) DEFAULT-DIGIT-TOKENS)))

(def RELATION-TOKENS
  "Gemma 4 token IDs for kinship relation keywords."
  {41903 :ancestor
   209410 :ancestor
   36791 :sibling
   223663 :sibling
   108032 :sibling
   3724 :parent
   5432 :parent
   33059 :parent})

(defn find-kb-query-window
  "Inspects token stream for a completed query window delimited by open-tag-id and close-tag-id.
   Returns {:relation rel-kw, :rel-idx rel-idx, :arg entity-arg} or nil."
  [tokens ^long open-tag-id ^long close-tag-id]
  (let [tok-vec (vec tokens)
        n (count tok-vec)]
    (when (and (>= n 3) (= (peek tok-vec) close-tag-id))
      (let [open-idx
            (loop [i (- n 2)]
              (cond
                (< i 0) nil
                (= (nth tok-vec i) open-tag-id) i
                (> (- n i) 12) nil
                :else (recur (dec i))))]
        (when open-idx
          (let [inner-tokens (subvec tok-vec (inc open-idx) (dec n))
                content-tokens (filterv #(not= % 236743) inner-tokens)
                rel-kw (some #(get RELATION-TOKENS %) content-tokens)
                arg-val (some #(get TOKEN->DIGIT %) content-tokens)]
            (when (and rel-kw arg-val)
              {:relation rel-kw
               :rel-idx (relation->index rel-kw)
               :arg arg-val
               :open-idx open-idx
               :close-idx (dec n)})))))))

(defn format-answer-tokens
  "Formats entity indices into response tokens enclosed by ans-open-id and ans-close-id."
  ([ans-open-id ans-close-id index-token-map entity-indices]
   (format-answer-tokens ans-open-id ans-close-id index-token-map entity-indices 236743))
  ([ans-open-id ans-close-id index-token-map entity-indices space-tok-id]
   (let [sorted-indices (sort entity-indices)
         digit-tokens (mapv #(get index-token-map % (get DEFAULT-DIGIT-TOKENS %)) sorted-indices)
         inner (if (seq digit-tokens)
                 (vec (interleave (repeat space-tok-id) digit-tokens))
                 [space-tok-id])]
     (vec (concat [ans-open-id] inner [ans-close-id])))))

(defn extract-answer-entities
  "Extracts the set of returned entity IDs from the final verbalized answer."
  [text query-arg]
  (let [verbalized (cond
                     (str/includes? text "<tool_response|>")
                     (last (str/split text #"<tool_response\|>"))

                     (str/includes? text "<|turn>model")
                     (last (str/split text #"<\|turn>model\n?"))

                     :else text)
        lower (str/lower-case verbalized)]
    (if (or (re-find #"\b(no|none|neither|not have|has no)\b" lower)
            (re-find #"no (ancestors|siblings|parents)" lower))
      #{}
      (let [target-part (if-let [idx (or (let [i (str/index-of verbalized " are ")] (when (and i (>= i 0)) (+ i 5)))
                                         (let [i (str/index-of verbalized " is ")] (when (and i (>= i 0)) (+ i 4)))
                                         (let [i (str/index-of verbalized " are:")] (when (and i (>= i 0)) (+ i 5))))]
                          (subs verbalized idx)
                          (str/replace verbalized (re-pattern (str "(?i)(?:of )?person\\s*" query-arg)) ""))
            digits (mapv #(long (parse-long %)) (re-seq #"\d+" target-part))]
        (set digits)))))
