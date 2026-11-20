(ns dev.webgpu-client
  "Browser WebGPU LLM inference PoC client in ClojureScript.

   Supports both full-sequence models (GPT-2 F32) and KV-cache models
   (Gemma 4 E2B INT4 with external PLE row lookup) compiled by dev.webgpu-server."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; GPT-2 Byte-Level BPE Tokenizer (used when mode = "full-seq")
;; ---------------------------------------------------------------------------

(defn- make-bytes-to-unicode
  []
  (let [bs (concat (range 33 127) (range 161 173) (range 174 256))
        bs-set (set bs)
        b2u (js/Map.)
        u2b (js/Map.)]
    (doseq [b bs]
      (let [ch (.fromCharCode js/String b)]
        (.set b2u b ch)
        (.set u2b ch b)))
    (loop [b 0
           n 0]
      (when (< b 256)
        (if (contains? bs-set b)
          (recur (inc b) n)
          (let [ch (.fromCharCode js/String (+ 256 n))]
            (.set b2u b ch)
            (.set u2b ch b)
            (recur (inc b) (inc n))))))
    {:b2u b2u :u2b u2b}))

(def ^:private gpt2-pretokenize-re
  (js/RegExp. "'s|'t|'re|'ve|'m|'ll|'d| ?[A-Za-z\\u00C0-\\u00D6\\u00D8-\\u00F6\\u00F8-\\u00FF]+| ?\\d+| ?[^\\sA-Za-z\\u00C0-\\u00D6\\u00D8-\\u00F6\\u00F8-\\u00FF\\d]+|\\s+(?!\\S)|\\s+"
              "g"))

(defn- build-tokenizer
  [vocab-obj merges-text]
  (let [{:keys [b2u u2b]} (make-bytes-to-unicode)
        encoder (js/Map.)
        decoder (js/Map.)
        bpe-ranks (js/Map.)
        text-encoder (js/TextEncoder.)
        text-decoder (js/TextDecoder. "utf-8")]
    (doseq [k (.keys js/Object vocab-obj)]
      (let [id (aget vocab-obj k)]
        (.set encoder k id)
        (.set decoder id k)))
    (let [lines (->> (str/split-lines merges-text)
                     (remove #(or (str/blank? %) (str/starts-with? % "#"))))]
      (dorun
       (map-indexed
        (fn [idx line]
          (.set bpe-ranks line idx))
        lines)))
    {:b2u b2u
     :u2b u2b
     :encoder encoder
     :decoder decoder
     :bpe-ranks bpe-ranks
     :cache (js/Map.)
     :text-encoder text-encoder
     :text-decoder text-decoder}))

(defn- bpe-merge
  [{:keys [bpe-ranks cache]} token]
  (if (.has cache token)
    (.get cache token)
    (let [chars (vec (for [i (range (.-length token))] (.charAt token i)))]
      (if (< (count chars) 2)
        (do (.set cache token chars) chars)
        (loop [word chars]
          (if (< (count word) 2)
            (do (.set cache token word) word)
            (let [best (loop [i 0
                              best-rank js/Infinity
                              best-pair nil]
                         (if (>= i (dec (count word)))
                           best-pair
                           (let [a (nth word i)
                                 b (nth word (inc i))
                                 rank (.get bpe-ranks (str a " " b))]
                             (if (and (some? rank) (< rank best-rank))
                               (recur (inc i) rank [a b])
                               (recur (inc i) best-rank best-pair)))))]
              (if-not best
                (do (.set cache token word) word)
                (let [[first-sym second-sym] best
                      next-word
                      (loop [i 0
                             acc (transient [])]
                        (if (>= i (count word))
                          (persistent! acc)
                          (if (and (< (inc i) (count word))
                                   (= (nth word i) first-sym)
                                   (= (nth word (inc i)) second-sym))
                            (recur (+ i 2) (conj! acc (str first-sym second-sym)))
                            (recur (inc i) (conj! acc (nth word i))))))]
                  (recur next-word))))))))))

(defn encode-text
  "Encodes a UTF-8 string into GPT-2 byte-level BPE token IDs."
  [{:keys [b2u encoder text-encoder] :as tok} text]
  (let [matches (.match text gpt2-pretokenize-re)
        out (transient [])]
    (when matches
      (doseq [m (array-seq matches)]
        (let [bytes (.encode text-encoder m)
              mapped (apply str (for [i (range (.-length bytes))]
                                  (.get b2u (aget bytes i))))
              bpe-tokens (bpe-merge tok mapped)]
          (doseq [bt bpe-tokens]
            (let [id (.get encoder bt)]
              (when (some? id)
                (conj! out id)))))))
    (persistent! out)))

(defn decode-tokens
  "Decodes a sequence of GPT-2 BPE token IDs back into a UTF-8 string."
  [{:keys [u2b decoder text-decoder]} token-ids]
  (let [raw-str (apply str (map #(.get decoder %) token-ids))
        bytes (js/Uint8Array. (.-length raw-str))]
    (dotimes [i (.-length raw-str)]
      (aset bytes i (or (.get u2b (.charAt raw-str i)) 63)))
    (.decode text-decoder bytes)))

;; ---------------------------------------------------------------------------
;; DOM Helpers
;; ---------------------------------------------------------------------------

(defn- by-id [id] (.getElementById js/document id))

(defn- set-status!
  ([msg] (set-status! msg ""))
  ([msg cls]
   (when-let [el (by-id "status")]
     (set! (.-textContent el) msg)
     (set! (.-className el) (if (str/blank? cls) "status" (str "status " cls))))))

(defn- set-output! [text]
  (when-let [el (by-id "output")]
    (set! (.-textContent el) text)))

(defn- set-metrics! [text]
  (when-let [el (by-id "metrics")]
    (set! (.-textContent el) text)))

;; ---------------------------------------------------------------------------
;; WebGPU Runtime State & Network Helpers
;; ---------------------------------------------------------------------------

(defonce ^:private app-state
  (atom {:device nil
         :plan nil
         :tokenizer nil
         :buffers nil
         :dispatches nil
         :staging-buf nil
         :ple-cache (js/Map.)
         :uncaptured-errors []
         :busy? false}))

(defn- fetch-json [url]
  (-> (js/fetch url)
      (.then (fn [resp]
               (when-not (.-ok resp)
                 (throw (js/Error. (str "HTTP " (.-status resp) " fetching " url))))
               (.json resp)))))

(defn- post-json [url body-obj]
  (-> (js/fetch url #js {:method "POST"
                         :headers #js {"Content-Type" "application/json"}
                         :body (.stringify js/JSON body-obj)})
      (.then (fn [resp]
               (when-not (.-ok resp)
                 (throw (js/Error. (str "HTTP " (.-status resp) " posting " url))))
               (.json resp)))))

(defn- fetch-text [url]
  (-> (js/fetch url)
      (.then (fn [resp]
               (when-not (.-ok resp)
                 (throw (js/Error. (str "HTTP " (.-status resp) " fetching " url))))
               (.text resp)))))

(defn- fetch-array-buffer [url]
  (-> (js/fetch url)
      (.then (fn [resp]
               (when-not (.-ok resp)
                 (throw (js/Error. (str "HTTP " (.-status resp) " fetching " url))))
               (.arrayBuffer resp)))))

(defn- fetch-ple-row-async
  [ple-cache token-id]
  (if (.has ple-cache token-id)
    (js/Promise.resolve (.get ple-cache token-id))
    (-> (fetch-array-buffer (str "/api/ple-row/" token-id))
        (.then (fn [ab]
                 (.set ple-cache token-id ab)
                 ab)))))

(defn- align4 [n]
  (let [n (max 4 (js/Math.ceil n))]
    (bit-and (+ n 3) (bit-not 3))))

(defn- write-buffer-aligned!
  [device buf array-buf]
  (let [len (.-byteLength array-buf)]
    (if (and (pos? len) (zero? (bit-and len 3)))
      (.writeBuffer (.-queue device) buf 0 array-buf)
      (let [padded (js/Uint8Array. (align4 len))]
        (.set padded (js/Uint8Array. array-buf))
        (.writeBuffer (.-queue device) buf 0 padded)))))

(defn- compile-shaders-async
  [device shaders-obj]
  (let [entries (vec (for [k (.keys js/Object shaders-obj)]
                       [k (aget shaders-obj k)]))
        pipelines (js/Map.)]
    (letfn [(step [idx]
              (if (>= idx (count entries))
                (js/Promise.resolve pipelines)
                (let [[hash-key wgsl] (nth entries idx)
                      module (.createShaderModule device #js {:label (str "shader-" hash-key)
                                                              :code wgsl})]
                  (-> (.getCompilationInfo module)
                      (.then (fn [info]
                               (let [errors (filter #(= (.-type %) "error")
                                                    (array-seq (.-messages info)))]
                                 (when (seq errors)
                                   (let [msg (str/join "\n"
                                                       (map #(str "line " (.-lineNum %) ":" (.-linePos %) " " (.-message %))
                                                            errors))]
                                     (throw (js/Error. (str "WGSL compile error in " hash-key ":\n" msg))))))
                               (let [pipeline (.createComputePipeline
                                               device
                                               #js {:label (str "pipe-" hash-key)
                                                    :layout "auto"
                                                    :compute #js {:module module
                                                                  :entryPoint "main"}})]
                                 (.set pipelines hash-key pipeline)
                                 (step (inc idx)))))))))]
      (step 0))))

(defn- load-weights-async
  [device buffers-map weight-specs model-name]
  (let [total (count weight-specs)
        batch-size 4
        loaded-bytes (atom 0)]
    (letfn [(load-one [spec]
              (let [slot (.-slot spec)
                    tkey (.-tensor_key spec)
                    buf (.get buffers-map slot)
                    url (str "/api/tensor/" (js/encodeURIComponent tkey))]
                (-> (fetch-array-buffer url)
                    (.then (fn [ab]
                             (write-buffer-aligned! device buf ab)
                             (swap! loaded-bytes + (.-byteLength ab)))))))
            (run-batch [idx]
              (if (>= idx total)
                (js/Promise.resolve @loaded-bytes)
                (let [end (min total (+ idx batch-size))
                      chunk (subvec weight-specs idx end)]
                  (set-status! (str "Loading " model-name " weights to WebGPU... "
                                    idx "/" total " tensors ("
                                    (.toFixed (/ @loaded-bytes (* 1024 1024)) 1) " MB)"))
                  (-> (.all js/Promise (into-array (map load-one chunk)))
                      (.then (fn [_] (run-batch end)))))))]
      (run-batch 0))))

(defn- build-dispatches
  [device plan pipelines buffers-map]
  (mapv (fn [d]
          (let [hash-key (.-shader_hash d)
                pipeline (.get pipelines hash-key)
                layout (.getBindGroupLayout pipeline 0)
                slots (array-seq (.-buffer_slots d))
                entries (into-array
                         (map-indexed
                          (fn [idx slot]
                            #js {:binding idx
                                 :resource #js {:buffer (.get buffers-map slot)}})
                          slots))
                bind-group (.createBindGroup device #js {:label (.-name d)
                                                         :layout layout
                                                         :entries entries})
                gs (.-global_size d)]
            {:name (.-name d)
             :pipeline pipeline
             :bind-group bind-group
             :gx (aget gs 0)
             :gy (aget gs 1)
             :gz (aget gs 2)}))
        (array-seq (.-dispatches plan))))

;; ---------------------------------------------------------------------------
;; Argmax Helpers (F32 & BF16)
;; ---------------------------------------------------------------------------

(defn- argmax-f32-view
  [f32-arr]
  (let [n (.-length f32-arr)]
    (loop [i 0
           best-idx 0
           best-val js/-Infinity
           nan-count 0]
      (if (>= i n)
        {:next-token best-idx :max-logit best-val :nan-count nan-count}
        (let [v (aget f32-arr i)]
          (if (js/Number.isFinite v)
            (if (> v best-val)
              (recur (inc i) i v nan-count)
              (recur (inc i) best-idx best-val nan-count))
            (recur (inc i) best-idx best-val (inc nan-count))))))))

(defn- argmax-bf16-buffer
  [array-buf vocab-size]
  (let [u16 (js/Uint16Array. array-buf 0 vocab-size)
        u32 (js/Uint32Array. vocab-size)]
    (dotimes [i vocab-size]
      (aset u32 i (bit-shift-left (aget u16 i) 16)))
    (argmax-f32-view (js/Float32Array. (.-buffer u32)))))

;; ---------------------------------------------------------------------------
;; Mode 1: Full-Sequence Inference (GPT-2)
;; ---------------------------------------------------------------------------

(defn- run-fullseq-step-async
  [{:keys [device plan buffers dispatches staging-buf]} tokens]
  (let [max-seq-len (.-max_seq_len plan)
        vocab-size (.-vocab_size plan)
        cur-len (count tokens)
        x-arr (js/Int32Array. max-seq-len)
        pos-arr (js/Int32Array. max-seq-len)
        x-buf (.get buffers (.-x_slot plan))
        pos-buf (.get buffers (.-pos_ids_slot plan))
        logits-buf (.get buffers (.-logits_slot plan))
        logits-byte-offset (* (dec cur-len) vocab-size 4)
        logits-byte-len (* vocab-size 4)]
    (dotimes [i max-seq-len]
      (aset pos-arr i i)
      (aset x-arr i (if (< i cur-len) (nth tokens i) 0)))
    (.writeBuffer (.-queue device) x-buf 0 x-arr)
    (.writeBuffer (.-queue device) pos-buf 0 pos-arr)
    (let [encoder (.createCommandEncoder device)]
      (doseq [{:keys [pipeline bind-group gx gy gz]} dispatches]
        (let [pass (.beginComputePass encoder)]
          (.setPipeline pass pipeline)
          (.setBindGroup pass 0 bind-group)
          (.dispatchWorkgroups pass gx gy gz)
          (.end pass)))
      (.copyBufferToBuffer encoder logits-buf logits-byte-offset staging-buf 0 logits-byte-len)
      (.submit (.-queue device) #js [(.finish encoder)]))
    (-> (.mapAsync staging-buf (.-READ js/GPUMapMode))
        (.then (fn []
                 (let [view (js/Float32Array. (.getMappedRange staging-buf))
                       res (argmax-f32-view view)]
                   (.unmap staging-buf)
                   res))))))

(defn- run-fullseq-prompt!
  [{:keys [plan tokenizer] :as st} prompt max-new-tokens]
  (let [max-seq-len (.-max_seq_len plan)
        stop-set (set (array-seq (.-stop_tokens plan)))
        prompt-ids (encode-text tokenizer prompt)
        _ (when (empty? prompt-ids)
            (throw (js/Error. "Prompt encoded to 0 tokens")))
        clamped-prompt (if (>= (count prompt-ids) max-seq-len)
                         (subvec prompt-ids 0 (dec max-seq-len))
                         prompt-ids)
        steps-limit (min max-new-tokens (- max-seq-len (count clamped-prompt)))
        t-start (.now js/performance)]
    (set-output! (decode-tokens tokenizer clamped-prompt))
    (set-metrics! (str "Running WebGPU inference (" (count clamped-prompt) " prompt tokens)..."))
    (letfn [(gen-loop [tokens generated step-stats done?]
              (if (or done? (>= (count generated) steps-limit))
                (let [elapsed-ms (- (.now js/performance) t-start)
                      n-gen (count generated)
                      tps (if (pos? elapsed-ms) (/ (* 1000.0 n-gen) elapsed-ms) 0.0)
                      full-text (decode-tokens tokenizer tokens)
                      completion (decode-tokens tokenizer generated)]
                  (set-output! full-text)
                  (set-metrics! (str "Generated " n-gen " tokens in "
                                     (.toFixed elapsed-ms 1) " ms ("
                                     (.toFixed tps 2) " tok/s, "
                                     (.toFixed (/ elapsed-ms (max 1 n-gen)) 1) " ms/tok)"))
                  (js/Promise.resolve
                   #js {:prompt prompt
                        :completion completion
                        :full_text full-text
                        :prompt_tokens (into-array clamped-prompt)
                        :generated_tokens (into-array generated)
                        :steps (into-array step-stats)
                        :elapsed_ms elapsed-ms
                        :tok_per_sec tps
                        :uncaptured_errors (into-array (:uncaptured-errors @app-state))}))
                (let [t-step (.now js/performance)]
                  (-> (run-fullseq-step-async st tokens)
                      (.then (fn [{:keys [next-token max-logit nan-count]}]
                               (let [step-ms (- (.now js/performance) t-step)
                                     next-tokens (conj tokens next-token)
                                     next-gen (conj generated next-token)
                                     stat #js {:step (count generated)
                                               :token_id next-token
                                               :max_logit max-logit
                                               :nan_count nan-count
                                               :ms step-ms}
                                     stop? (or (contains? stop-set next-token) (pos? nan-count))]
                                 (set-output! (decode-tokens tokenizer next-tokens))
                                 (set-metrics! (str "Step " (count next-gen) "/" steps-limit
                                                    " | last tok=" next-token
                                                    " (" (.toFixed step-ms 1) " ms)"))
                                 (gen-loop next-tokens next-gen (conj step-stats stat) stop?))))))))]
      (gen-loop clamped-prompt [] [] false))))

;; ---------------------------------------------------------------------------
;; Mode 2: KV-Cache Inference (Gemma 4 E2B INT4 + External PLE Row Lookup)
;; ---------------------------------------------------------------------------

(defn- zero-kv-cache!
  [{:keys [device plan buffers]}]
  (doseq [pair (array-seq (.-kv_pairs plan))]
    (let [in-slot (aget pair 0)
          byte-len (aget pair 2)
          in-buf (.get buffers in-slot)]
      (.writeBuffer (.-queue device) in-buf 0 (js/Uint8Array. byte-len)))))

(defn- run-kv-step-async
  [{:keys [device plan buffers dispatches staging-buf ple-cache]} token-id pos read-logits?]
  (let [vocab-size (.-vocab_size plan)
        logits-dtype (.-logits_dtype plan)
        logits-bytes (* vocab-size (if (= logits-dtype "bf16") 2 4))
        x-buf (.get buffers (.-x_slot plan))
        pos-buf (.get buffers (.-pos_slot plan))
        ple-slot (.-raw_pl_tok_slot plan)
        logits-buf (.get buffers (.-logits_slot plan))
        kv-pairs (array-seq (.-kv_pairs plan))]
    (-> (if (some? ple-slot)
          (fetch-ple-row-async ple-cache token-id)
          (js/Promise.resolve nil))
        (.then (fn [ple-ab]
                 (.writeBuffer (.-queue device) x-buf 0 (js/Int32Array. #js [token-id]))
                 (.writeBuffer (.-queue device) pos-buf 0 (js/Int32Array. #js [pos]))
                 (when (and (some? ple-slot) ple-ab)
                   (.writeBuffer (.-queue device) (.get buffers ple-slot) 0 ple-ab))
                 (let [encoder (.createCommandEncoder device)]
                   (doseq [{:keys [pipeline bind-group gx gy gz]} dispatches]
                     (let [pass (.beginComputePass encoder)]
                       (.setPipeline pass pipeline)
                       (.setBindGroup pass 0 bind-group)
                       (.dispatchWorkgroups pass gx gy gz)
                       (.end pass)))
                   ;; On-GPU VRAM-to-VRAM KV cache state advance
                   (doseq [pair kv-pairs]
                     (let [in-buf (.get buffers (aget pair 0))
                           out-buf (.get buffers (aget pair 1))
                           byte-len (aget pair 2)]
                       (.copyBufferToBuffer encoder out-buf 0 in-buf 0 byte-len)))
                   (when read-logits?
                     (.copyBufferToBuffer encoder logits-buf 0 staging-buf 0 logits-bytes))
                   (.submit (.-queue device) #js [(.finish encoder)]))
                 (if-not read-logits?
                   (.onSubmittedWorkDone (.-queue device))
                   (-> (.mapAsync staging-buf (.-READ js/GPUMapMode))
                       (.then (fn []
                                (let [mapped (.getMappedRange staging-buf)
                                      res (if (= logits-dtype "bf16")
                                            (argmax-bf16-buffer mapped vocab-size)
                                            (argmax-f32-view (js/Float32Array. mapped)))]
                                  (.unmap staging-buf)
                                  res))))))))))

(defn- run-kv-prompt!
  [{:keys [plan] :as st} prompt max-new-tokens]
  (let [max-seq-len (.-max_seq_len plan)
        stop-set (set (array-seq (.-stop_tokens plan)))]
    (set-output! "")
    (set-metrics! "Tokenizing prompt...")
    (-> (post-json "/api/tokenize" #js {:text prompt})
        (.then (fn [tok-res]
                 (let [prompt-ids (vec (array-seq (.-token_ids tok-res)))
                       clamped (if (>= (count prompt-ids) max-seq-len)
                                 (subvec prompt-ids 0 (dec max-seq-len))
                                 prompt-ids)
                       n-prompt (count clamped)
                       steps-limit (min max-new-tokens (- max-seq-len n-prompt))
                       t-prefill (.now js/performance)]
                   (zero-kv-cache! st)
                   (set-metrics! (str "Prefilling " n-prompt " prompt tokens via WebGPU KV-cache..."))
                   (letfn [(prefill-loop [i]
                             (let [last-prompt? (= i (dec n-prompt))]
                               (-> (run-kv-step-async st (nth clamped i) i last-prompt?)
                                   (.then (fn [res]
                                            (if-not last-prompt?
                                              (do
                                                (set-metrics! (str "Prefill " (inc i) "/" n-prompt "..."))
                                                (prefill-loop (inc i)))
                                              (let [prefill-ms (- (.now js/performance) t-prefill)
                                                    t-decode (.now js/performance)]
                                                (decode-step res n-prompt [] [] prefill-ms t-decode))))))))
                           (decode-step [{:keys [next-token max-logit nan-count]} pos generated step-stats prefill-ms t-decode]
                             (let [next-gen (conj generated next-token)
                                   step-ms (- (.now js/performance) t-decode)
                                   stat #js {:step (count generated)
                                             :token_id next-token
                                             :max_logit max-logit
                                             :nan_count nan-count
                                             :elapsed_ms step-ms}
                                   next-stats (conj step-stats stat)
                                   stop? (or (contains? stop-set next-token)
                                             (pos? nan-count)
                                             (>= (count next-gen) steps-limit))]
                               (-> (post-json "/api/detokenize" #js {:token_ids (into-array next-gen)})
                                   (.then (fn [detok]
                                            (let [text (.-text detok)
                                                  decode-ms (- (.now js/performance) t-decode)
                                                  n-gen (count next-gen)
                                                  tps (if (pos? decode-ms) (/ (* 1000.0 n-gen) decode-ms) 0.0)]
                                              (set-output! text)
                                              (set-metrics! (str "Prefill: " n-prompt " toks in " (.toFixed prefill-ms 0) " ms | "
                                                                 "Decode: " n-gen "/" steps-limit " toks ("
                                                                 (.toFixed tps 2) " tok/s, "
                                                                 (.toFixed (/ decode-ms (max 1 n-gen)) 1) " ms/tok)"))
                                              (if stop?
                                                (js/Promise.resolve
                                                 #js {:prompt prompt
                                                      :completion text
                                                      :full_text text
                                                      :prompt_tokens (into-array clamped)
                                                      :generated_tokens (into-array next-gen)
                                                      :steps (into-array next-stats)
                                                      :prefill_ms prefill-ms
                                                      :decode_ms decode-ms
                                                      :tok_per_sec tps
                                                      :uncaptured_errors (into-array (:uncaptured-errors @app-state))})
                                                (-> (run-kv-step-async st next-token pos true)
                                                    (.then (fn [next-res]
                                                             (decode-step next-res (inc pos) next-gen next-stats prefill-ms t-decode)))))))))))]
                     (prefill-loop 0))))))))

;; ---------------------------------------------------------------------------
;; Unified Entrypoint & Initialization
;; ---------------------------------------------------------------------------

(defn run-prompt!
  "Runs autoregressive greedy inference on WebGPU for the given prompt."
  [prompt max-new-tokens]
  (let [{:keys [plan busy?] :as st} @app-state]
    (cond
      (nil? plan)
      (js/Promise.reject (js/Error. "WebGPU runtime not initialized yet"))

      busy?
      (js/Promise.reject (js/Error. "Inference already running"))

      :else
      (do
        (swap! app-state assoc :busy? true)
        (when-let [btn (by-id "submit-btn")] (set! (.-disabled btn) true))
        (let [p (if (= (.-mode plan) "kv-cache")
                  (run-kv-prompt! st prompt max-new-tokens)
                  (run-fullseq-prompt! st prompt max-new-tokens))]
          (-> p
              (.then (fn [res]
                       (swap! app-state assoc :busy? false)
                       (when-let [btn (by-id "submit-btn")] (set! (.-disabled btn) false))
                       res))
              (.catch (fn [err]
                        (swap! app-state assoc :busy? false)
                        (when-let [btn (by-id "submit-btn")] (set! (.-disabled btn) false))
                        (set-status! (str "Inference error: " (.-message err)) "error")
                        (throw err)))))))))

(defn- init!
  []
  (set! (.-__webgpuReady js/window) false)
  (set! (.-__webgpuError js/window) nil)
  (set! (.-__runPrompt js/window)
        (fn [prompt max-tokens]
          (run-prompt! (str prompt) (or max-tokens 16))))
  (if-not (.-gpu js/navigator)
    (let [msg "WebGPU (navigator.gpu) is not available in this browser."]
      (set! (.-__webgpuError js/window) msg)
      (set-status! msg "error"))
    (let [t0 (.now js/performance)]
      (set-status! "Requesting WebGPU adapter...")
      (-> (.requestAdapter (.-gpu js/navigator))
          (.then (fn [adapter]
                   (when-not adapter
                     (throw (js/Error. "navigator.gpu.requestAdapter() returned null")))
                   (let [limits (.-limits adapter)
                         info (.-info adapter)
                         req-limits #js {:maxBufferSize (.-maxBufferSize limits)
                                         :maxStorageBufferBindingSize (.-maxStorageBufferBindingSize limits)}]
                     (set-status! (str "Adapter: " (.-vendor info) " / " (.-architecture info)
                                       " — requesting device..."))
                     (-> (.requestDevice adapter #js {:requiredLimits req-limits})
                         (.then (fn [device]
                                  {:adapter-info {:vendor (.-vendor info)
                                                  :architecture (.-architecture info)
                                                  :maxBufferSize (.-maxBufferSize limits)
                                                  :maxStorageBufferBindingSize (.-maxStorageBufferBindingSize limits)}
                                   :device device}))))))
          (.then (fn [{:keys [device adapter-info]}]
                   (.addEventListener device "uncapturederror"
                                      (fn [ev]
                                        (let [msg (.. ev -error -message)]
                                          (js/console.error "[WebGPU uncapturederror]" msg)
                                          (swap! app-state update :uncaptured-errors conj msg))))
                   (set-status! "Fetching execution plan...")
                   (-> (fetch-json "/api/plan")
                       (.then (fn [plan]
                                (if (= (.-mode plan) "kv-cache")
                                  {:device device :adapter-info adapter-info :plan plan :tokenizer nil}
                                  (-> (.all js/Promise #js [(fetch-json "/api/tokenizer/vocab.json")
                                                            (fetch-text "/api/tokenizer/merges.txt")])
                                      (.then (fn [res]
                                               {:device device
                                                :adapter-info adapter-info
                                                :plan plan
                                                :tokenizer (build-tokenizer (aget res 0) (aget res 1))})))))))))
          (.then (fn [{:keys [device adapter-info plan tokenizer]}]
                   (let [buffers-map (js/Map.)
                         usage (bit-or (.-STORAGE js/GPUBufferUsage)
                                       (.-COPY_DST js/GPUBufferUsage)
                                       (.-COPY_SRC js/GPUBufferUsage))
                         buf-specs (vec (array-seq (.-buffers plan)))
                         weight-specs (filterv #(some? (.-tensor_key %)) buf-specs)
                         logits-elem-bytes (if (= (.-logits_dtype plan) "bf16") 2 4)]
                     (doseq [b buf-specs]
                       (let [buf (.createBuffer device
                                                #js {:label (.-name b)
                                                     :size (align4 (.-byte_length b))
                                                     :usage usage})]
                         (.set buffers-map (.-slot b) buf)))
                     (let [staging-buf (.createBuffer
                                        device
                                        #js {:label "logits-staging"
                                             :size (align4 (* (.-vocab_size plan) logits-elem-bytes))
                                             :usage (bit-or (.-MAP_READ js/GPUBufferUsage)
                                                            (.-COPY_DST js/GPUBufferUsage))})]
                       (set-status! (str "Compiling " (count (.keys js/Object (.-shaders plan)))
                                         " unique WGSL shaders for " (.-model plan) "..."))
                       (-> (compile-shaders-async device (.-shaders plan))
                           (.then (fn [pipelines]
                                    (let [dispatches (build-dispatches device plan pipelines buffers-map)]
                                      (-> (load-weights-async device buffers-map weight-specs (.-model plan))
                                          (.then (fn [loaded-bytes]
                                                   (-> (.onSubmittedWorkDone (.-queue device))
                                                       (.then (fn []
                                                                {:device device
                                                                 :adapter-info adapter-info
                                                                 :plan plan
                                                                 :tokenizer tokenizer
                                                                 :buffers buffers-map
                                                                 :dispatches dispatches
                                                                 :staging-buf staging-buf
                                                                 :loaded-bytes loaded-bytes}))))))))))))))
          (.then (fn [{:keys [device adapter-info plan tokenizer buffers dispatches staging-buf loaded-bytes]}]
                   (swap! app-state assoc
                          :device device
                          :plan plan
                          :tokenizer tokenizer
                          :buffers buffers
                          :dispatches dispatches
                          :staging-buf staging-buf)
                   (let [init-ms (- (.now js/performance) t0)
                         mb (.toFixed (/ loaded-bytes (* 1024 1024)) 1)]
                     (set! (.-__webgpuInfo js/window)
                           #js {:vendor (:vendor adapter-info)
                                :architecture (:architecture adapter-info)
                                :model (.-model plan)
                                :mode (.-mode plan)
                                :num_layers (.-num_layers plan)
                                :max_seq_len (.-max_seq_len plan)
                                :dispatches (count dispatches)
                                :shaders (count (.keys js/Object (.-shaders plan)))
                                :loaded_mb (js/parseFloat mb)
                                :init_ms init-ms})
                     (set! (.-__webgpuReady js/window) true)
                     (set-status! (str "Ready on " (:vendor adapter-info) " (" (:architecture adapter-info) ") | "
                                       (.-model plan) " (" (.-num_layers plan) "L, max_seq=" (.-max_seq_len plan)
                                       ", " (.-mode plan) ") | " (count (.keys js/Object (.-shaders plan))) " shaders, "
                                       (count dispatches) " dispatches, " mb " MB weights loaded in "
                                       (.toFixed (/ init-ms 1000.0) 2) "s")
                                  "ready")
                     (when-let [btn (by-id "submit-btn")]
                       (set! (.-disabled btn) false)
                       (.addEventListener
                        btn "click"
                        (fn []
                          (let [prompt (.-value (by-id "prompt"))
                                max-toks (js/parseInt (.-value (by-id "max-tokens")) 10)]
                            (run-prompt! prompt (if (js/Number.isFinite max-toks) max-toks 16)))))))))
          (.catch (fn [err]
                    (let [msg (or (.-message err) (str err))]
                      (js/console.error "[webgpu-client] Init failed:" err)
                      (set! (.-__webgpuError js/window) msg)
                      (set-status! (str "Error: " msg) "error"))))))))

(.addEventListener js/window "DOMContentLoaded" init!)
