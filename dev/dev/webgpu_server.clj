(ns dev.webgpu-server
  "Minimal JVM HTTP server for the Mealy browser WebGPU inference PoC.

   Supports AOT-compiling GPT-2 (F32 full-sequence) or Gemma 4 E2B (INT4 + KV-cache
   with external PLE row lookup) to WGSL shaders + execution plan via clj-einsum's
   :uop-webgpu pipeline, and serves the CLJS bundle, execution plan, tokenizer
   endpoints, and weight tensor slices directly from model.safetensors."
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [einsum.logic.exl3 :as exl3]
            [einsum.models.gemma :as gemma-logic]
            [einsum.models.gemma4 :as gemma4]
            [einsum.models.gemma4.config :as g4-cfg]
            [einsum.models.gemma4.kernels :as g4-kern]
            [einsum.models.gpt2 :as gpt2]
            [einsum.runtime.safetensors :as safetensors]
            [einsum.runtime.tokenizer.core :as tok-core]
            [einsum.runtime.tokenizer.protocol :as tok-proto]
            [einsum.uop.lower :as uop-lower]
            [einsum.uop.opt :as uop-opt]
            [einsum.uop.render :as uop-render]
            [einsum.uop.schedule :as uop-schedule]
            [org.httpkit.server :as http])
  (:import [java.io File RandomAccessFile]
           [java.net URLDecoder]
           [java.nio ByteBuffer ByteOrder]))

(def ^:private default-port 8090)

(defn- dtype->byte-size
  [dtype]
  (case dtype
    (:f32 :i32 :u32) 4
    (:f16 :bf16 :i16 :u16) 2
    (:i8 :u8 :bool :i1) 1
    (:i64 :f64 :u64) 8
    4))

(defn- read-file-slice
  [^File file ^long offset ^long length]
  (let [buf (byte-array length)]
    (with-open [raf (RandomAccessFile. file "r")]
      (.seek raf offset)
      (.readFully raf buf))
    buf))

(defn- shorts->le-bytes
  [^shorts arr]
  (let [n (alength arr)
        bb (doto (ByteBuffer/allocate (* 2 n))
             (.order ByteOrder/LITTLE_ENDIAN))]
    (dotimes [i n]
      (.putShort bb (aget arr i)))
    (.array bb)))

(defn- bf16-le-bytes->floats
  [^bytes bs]
  (let [n (quot (alength bs) 2)
        out (float-array n)
        bb (doto (ByteBuffer/wrap bs)
             (.order ByteOrder/LITTLE_ENDIAN))]
    (dotimes [i n]
      (let [bits (bit-and (int (.getShort bb)) 0xFFFF)]
        (aset out i (Float/intBitsToFloat (unchecked-int (bit-shift-left bits 16))))))
    out))

(defn- compile-schedule->wgsl
  [sched]
  (let [compiled-kernels
        (mapv (fn [k]
                (let [opt-k (uop-opt/optimize-kernel k {:backend :webgpu})
                      rendered (uop-render/render-wgsl opt-k)]
                  {:name (name (:fn-name rendered))
                   :shader-hash (:kernel-hash rendered)
                   :source (:source rendered)
                   :buffer-slots (:buffer-slots rendered)
                   :global-size (:global-size rendered)
                   :local-size (:local-size rendered)}))
              (:kernels sched))
        shaders (reduce (fn [acc {:keys [shader-hash source]}]
                          (assoc acc shader-hash source))
                        {}
                        compiled-kernels)
        dispatches (mapv (fn [k]
                           {:name (:name k)
                            :shader_hash (:shader-hash k)
                            :buffer_slots (:buffer-slots k)
                            :global_size (:global-size k)
                            :local_size (:local-size k)})
                         compiled-kernels)]
    {:shaders shaders :dispatches dispatches}))

;; ---------------------------------------------------------------------------
;; GPT-2 Compiler (F32 full-sequence PoC)
;; ---------------------------------------------------------------------------

(defn- build-gpt2-invars
  [num-layers max-seq-len]
  (into [[:x [:tensor [1 max-seq-len] :i32]]
         [:pos_ids [:tensor [1 max-seq-len] :i32]]
         [:wte [:tensor [50257 768] :f32]]
         [:wpe [:tensor [1024 768] :f32]]
         [:ln_f_g [:tensor [768] :f32]]
         [:ln_f_b [:tensor [768] :f32]]]
        (mapcat (fn [i]
                  [[(keyword (str "ln1_g_" i)) [:tensor [768] :f32]]
                   [(keyword (str "ln1_b_" i)) [:tensor [768] :f32]]
                   [(keyword (str "attn_w_" i)) [:tensor [768 2304] :f32]]
                   [(keyword (str "attn_b_" i)) [:tensor [2304] :f32]]
                   [(keyword (str "proj_w_" i)) [:tensor [768 768] :f32]]
                   [(keyword (str "proj_b_" i)) [:tensor [768] :f32]]
                   [(keyword (str "ln2_g_" i)) [:tensor [768] :f32]]
                   [(keyword (str "ln2_b_" i)) [:tensor [768] :f32]]
                   [(keyword (str "mlp_fc_w_" i)) [:tensor [768 3072] :f32]]
                   [(keyword (str "mlp_fc_b_" i)) [:tensor [3072] :f32]]
                   [(keyword (str "mlp_proj_w_" i)) [:tensor [3072 768] :f32]]
                   [(keyword (str "mlp_proj_b_" i)) [:tensor [768] :f32]]])
                (range num-layers))))

(defn compile-gpt2-plan
  "AOT-compiles GPT-2 into a browser-executable WebGPU plan map and tensor offset index."
  [{:keys [model-dir max-seq-len num-layers]
    :or {model-dir "../clj-einsum/.models/gpt2"
         max-seq-len 32
         num-layers 12}}]
  (let [model-path (.getCanonicalFile (io/file model-dir))
        weights-file (io/file model-path "model.safetensors")
        _ (when-not (.exists weights-file)
            (throw (ex-info "GPT-2 model.safetensors not found"
                            {:path (.getAbsolutePath weights-file)})))
        t0 (System/nanoTime)
        header (safetensors/read-header (.getAbsolutePath weights-file))
        data-base (+ 8 (long (:header-size header)))
        st-meta (:metadata header)
        ast (gpt2/gpt2-model-ast {:num-layers num-layers :max-seq-len max-seq-len})
        invars (build-gpt2-invars num-layers max-seq-len)
        graph (uop-lower/ast->uop-graph (str "gpt2_" num-layers "l") invars ast [:logits])
        sched (uop-schedule/schedule-graph graph)
        invar-slots (:invar-slots sched)
        output-slots (:output-slots sched)
        x-slot (get invar-slots :x)
        pos-ids-slot (get invar-slots :pos_ids)
        logits-slot (get output-slots :logits)
        {:keys [shaders dispatches]} (compile-schedule->wgsl sched)
        tensor-index (atom {})
        buffers
        (->> (:buffers sched)
             (sort-by key)
             (mapv (fn [[slot {:keys [name dtype shape size role]}]]
                     (let [byte-length (* (long size) (dtype->byte-size dtype))
                           dynamic-input? (or (= slot x-slot) (= slot pos-ids-slot))
                           tensor-key (when (and (= role :input) (not dynamic-input?))
                                        (gpt2/gpt2-alias-resolver name))]
                       (when tensor-key
                         (let [meta-entry (get st-meta tensor-key)]
                           (when-not meta-entry
                             (throw (ex-info "Weight tensor missing from model.safetensors"
                                             {:slot slot :invar name :tensor-key tensor-key})))
                           (let [[off-start off-end] (or (:data_offsets meta-entry)
                                                         (get meta-entry "data_offsets"))
                                 file-bytes (- (long off-end) (long off-start))]
                             (when-not (= file-bytes byte-length)
                               (throw (ex-info "Weight tensor byte size mismatch"
                                               {:tensor-key tensor-key
                                                :expected byte-length
                                                :actual file-bytes})))
                             (swap! tensor-index assoc tensor-key
                                    {:kind :raw
                                     :offset (+ data-base (long off-start))
                                     :length file-bytes}))))
                       {:slot slot
                        :name (clojure.core/name name)
                        :dtype (clojure.core/name dtype)
                        :shape shape
                        :size size
                        :byte_length byte-length
                        :role (clojure.core/name role)
                        :tensor_key tensor-key}))))
        elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
    (println (format "[webgpu-server] Compiled GPT-2 (%d layers, max_seq_len=%d): %d dispatches, %d unique WGSL shaders, %d buffers (%d weight tensors) in %.1f ms"
                     num-layers max-seq-len (count dispatches) (count shaders)
                     (count buffers) (count @tensor-index) elapsed-ms))
    {:plan {:model "gpt2"
            :mode "full-seq"
            :num_layers num-layers
            :max_seq_len max-seq-len
            :vocab_size 50257
            :x_slot x-slot
            :pos_ids_slot pos-ids-slot
            :logits_slot logits-slot
            :logits_dtype "f32"
            :stop_tokens [50256]
            :buffers buffers
            :shaders shaders
            :dispatches dispatches}
     :tensor-index @tensor-index
     :quant-cache (atom {})
     :model-dir model-path
     :weights-file weights-file}))

;; ---------------------------------------------------------------------------
;; Gemma 4 E2B Compiler (INT4 + KV-cache + external PLE row lookup)
;; ---------------------------------------------------------------------------

(defn- resolve-gemma4-raw-key
  [st-meta raw-key]
  (cond
    (contains? st-meta raw-key) raw-key
    (str/includes? raw-key ".v_proj.")
    (let [k-key (str/replace raw-key #"\.v_proj\." ".k_proj.")]
      (when (contains? st-meta k-key) k-key))
    :else nil))

(defn compile-gemma4-plan
  "AOT-compiles Gemma 4 E2B (INT4 + KV-cache + external PLE lookup) into a browser WebGPU plan."
  [{:keys [model-dir max-seq-len]
    :or {model-dir "../clj-einsum/.models/gemma-4-E2B-it"
         max-seq-len 128}}]
  (let [model-path (.getCanonicalFile (io/file model-dir))
        weights-file (io/file model-path "model.safetensors")
        _ (when-not (.exists weights-file)
            (throw (ex-info "Gemma 4 model.safetensors not found"
                            {:path (.getAbsolutePath weights-file)})))
        t0 (System/nanoTime)
        header (safetensors/read-header (.getAbsolutePath weights-file))
        data-base (+ 8 (long (:header-size header)))
        st-meta (:metadata header)
        cfg (-> (g4-cfg/build-model-config {:header st-meta} (.getAbsolutePath model-path)
                                           {:precision :int4
                                            :max-seq-len max-seq-len
                                            :last-token-only? true})
                (assoc :skip-layers #{}
                       :external-ple-lookup? true
                       :q-len 1))
        alias-fn (gemma4/gemma4-alias-resolver (:prefix-base cfg))
        invars (g4-kern/build-gemma4-kv-invars cfg max-seq-len)
        targets (g4-kern/build-gemma4-kv-outvars cfg)
        ast (gemma-logic/gemma4-kv-model-ast cfg)
        graph (uop-lower/ast->uop-graph "gemma4_e2b_int4_kv" invars ast targets)
        sched (uop-schedule/schedule-graph graph)
        invar-slots (:invar-slots sched)
        output-slots (:output-slots sched)
        x-slot (get invar-slots :x)
        pos-slot (get invar-slots :pos)
        raw-pl-tok-slot (get invar-slots :raw_pl_tok)
        logits-slot (get output-slots :logits)
        logits-dtype (clojure.core/name (:dtype (get (:buffers sched) logits-slot)))
        num-unshared (- (long (:num-layers cfg)) (long (or (:num-kv-shared-layers cfg) 0)))
        kv-pairs
        (vec (mapcat (fn [i]
                       (let [k-in (get invar-slots (keyword (str "k_cache_in_" i)))
                             k-out (get output-slots (keyword (str "k_cache_out_" i)))
                             v-in (get invar-slots (keyword (str "v_cache_in_" i)))
                             v-out (get output-slots (keyword (str "v_cache_out_" i)))
                             kb (get (:buffers sched) k-in)
                             vb (get (:buffers sched) v-in)]
                         [[k-in k-out (* (long (:size kb)) (dtype->byte-size (:dtype kb)))]
                          [v-in v-out (* (long (:size vb)) (dtype->byte-size (:dtype vb)))]]))
                     (range num-unshared)))
        kv-in-slots (set (map first kv-pairs))
        dynamic-slots (into #{x-slot pos-slot raw-pl-tok-slot} kv-in-slots)
        {:keys [shaders dispatches]} (compile-schedule->wgsl sched)
        group-size (long (or (:group-size cfg) 128))
        tensor-index (atom {})
        buffers
        (->> (:buffers sched)
             (sort-by key)
             (mapv (fn [[slot {:keys [name dtype shape size role]}]]
                     (let [byte-length (* (long size) (dtype->byte-size dtype))
                           name-str (clojure.core/name name)
                           weight? (and (= role :input) (not (contains? dynamic-slots slot)))
                           tensor-key (when weight? name-str)]
                       (when weight?
                         (let [hf-key (alias-fn name)
                               is-scale? (str/ends-with? hf-key ".scales")
                               base-hf-key (if is-scale?
                                             (subs hf-key 0 (- (count hf-key) (count ".scales")))
                                             hf-key)
                               actual-hf-key (resolve-gemma4-raw-key st-meta base-hf-key)]
                           (cond
                             ;; Case 1: INT4 packed weight (:i8) or its companion scale (.scales)
                             (or (= dtype :i8) is-scale?)
                             (let [prequant? (and actual-hf-key (contains? st-meta (str actual-hf-key ".scales")))]
                               (if prequant?
                                 (let [meta-entry (get st-meta (if is-scale? (str actual-hf-key ".scales") actual-hf-key))
                                       [off-s off-e] (or (:data_offsets meta-entry) (get meta-entry "data_offsets"))]
                                   (swap! tensor-index assoc tensor-key
                                          {:kind :raw
                                           :offset (+ data-base (long off-s))
                                           :length (- (long off-e) (long off-s))}))
                                 (let [meta-entry (get st-meta actual-hf-key)
                                       _ (when-not meta-entry
                                           (throw (ex-info "Missing BF16 source tensor for INT4 quantization"
                                                           {:invar name :hf-key base-hf-key})))
                                       [off-s off-e] (or (:data_offsets meta-entry) (get meta-entry "data_offsets"))
                                       [rows cols] (or (:shape meta-entry) (get meta-entry "shape"))]
                                   (swap! tensor-index assoc tensor-key
                                          {:kind (if is-scale? :int4-scale :int4-data)
                                           :pair-key actual-hf-key
                                           :offset (+ data-base (long off-s))
                                           :length (- (long off-e) (long off-s))
                                           :rows (long rows)
                                           :cols (long cols)
                                           :group-size group-size
                                           :expected-bytes byte-length}))))

                             ;; Case 2: Direct BF16 tensor in safetensors
                             actual-hf-key
                             (let [meta-entry (get st-meta actual-hf-key)
                                   [off-s off-e] (or (:data_offsets meta-entry) (get meta-entry "data_offsets"))
                                   file-bytes (- (long off-e) (long off-s))]
                               (when-not (= file-bytes byte-length)
                                 (throw (ex-info "Gemma 4 tensor byte size mismatch"
                                                 {:invar name :hf-key actual-hf-key
                                                  :expected byte-length :actual file-bytes})))
                               (swap! tensor-index assoc tensor-key
                                      {:kind :raw
                                       :offset (+ data-base (long off-s))
                                       :length file-bytes}))

                             ;; Case 3: Missing optional scalar/norm (e.g. layer_scalar default 1.0)
                             :else
                             (swap! tensor-index assoc tensor-key
                                    {:kind :fill-bf16
                                     :value (if (str/starts-with? name-str "layer_scalar") 1.0 0.0)
                                     :count (long size)}))))
                       {:slot slot
                        :name name-str
                        :dtype (clojure.core/name dtype)
                        :shape shape
                        :size size
                        :byte_length byte-length
                        :role (clojure.core/name role)
                        :tensor_key tensor-key}))))
        ;; Index embed_tokens_per_layer for 17.9 KB single-row lookups
        ple-hf-key (str (:prefix-base cfg) "embed_tokens_per_layer.weight")
        ple-meta (get st-meta ple-hf-key)
        _ (when-not ple-meta
            (throw (ex-info "Missing embed_tokens_per_layer.weight in safetensors" {:key ple-hf-key})))
        [ple-off-s _] (or (:data_offsets ple-meta) (get ple-meta "data_offsets"))
        ple-info {:offset (+ data-base (long ple-off-s))
                  :row-bytes (* (long (:total-pl-dim cfg)) 2)
                  :vocab-size (long (:vocab-size cfg))}
        tokenizer (tok-core/from-file (.getAbsolutePath (io/file model-path "tokenizer.json")))
        elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
    (println (format "[webgpu-server] Compiled Gemma 4 E2B INT4 (%d layers, max_seq_len=%d): %d dispatches, %d unique WGSL shaders, %d buffers (%d weight tensors, PLE offloaded) in %.1f ms"
                     (:num-layers cfg) max-seq-len (count dispatches) (count shaders)
                     (count buffers) (count @tensor-index) elapsed-ms))
    {:plan {:model "gemma4-e2b-int4"
            :mode "kv-cache"
            :num_layers (:num-layers cfg)
            :max_seq_len max-seq-len
            :vocab_size (:vocab-size cfg)
            :x_slot x-slot
            :pos_slot pos-slot
            :raw_pl_tok_slot raw-pl-tok-slot
            :logits_slot logits-slot
            :logits_dtype logits-dtype
            :kv_pairs kv-pairs
            :stop_tokens [1 106 50]
            :buffers buffers
            :shaders shaders
            :dispatches dispatches}
     :tensor-index @tensor-index
     :quant-cache (atom {})
     :ple-info ple-info
     :tokenizer tokenizer
     :model-dir model-path
     :weights-file weights-file}))

(defn- fetch-tensor-bytes
  [^File weights-file quant-cache entry]
  (case (:kind entry)
    :raw
    (read-file-slice weights-file (:offset entry) (:length entry))

    :fill-bf16
    (let [n (long (:count entry))
          bf-short (short (bit-shift-right (Float/floatToRawIntBits (float (:value entry))) 16))
          arr (short-array n)]
      (java.util.Arrays/fill arr bf-short)
      (shorts->le-bytes arr))

    (:int4-data :int4-scale)
    (let [pair-key (:pair-key entry)
          part (if (= (:kind entry) :int4-data) :data :scales)]
      (if-let [cached (get-in @quant-cache [pair-key part])]
        (do
          (swap! quant-cache update pair-key dissoc part)
          (when (empty? (get @quant-cache pair-key))
            (swap! quant-cache dissoc pair-key))
          cached)
        (let [raw-bs (read-file-slice weights-file (:offset entry) (:length entry))
              floats (bf16-le-bytes->floats raw-bs)
              {:keys [data scales]} (exl3/quantize-weights-per-row-int4
                                     floats (:rows entry) (:cols entry)
                                     {:as :bf16 :group-size (:group-size entry)})
              scale-bs (shorts->le-bytes scales)
              other-part (if (= part :data) :scales :data)
              other-val (if (= part :data) scale-bs data)]
          (swap! quant-cache assoc-in [pair-key other-part] other-val)
          (if (= part :data) data scale-bs))))))

;; ---------------------------------------------------------------------------
;; HTTP Handler & Server
;; ---------------------------------------------------------------------------

(defn- content-type-for
  [path]
  (cond
    (str/ends-with? path ".html") "text/html; charset=utf-8"
    (str/ends-with? path ".js") "application/javascript; charset=utf-8"
    (str/ends-with? path ".json") "application/json; charset=utf-8"
    (str/ends-with? path ".txt") "text/plain; charset=utf-8"
    (str/ends-with? path ".css") "text/css; charset=utf-8"
    :else "application/octet-stream"))

(defn- serve-static-file
  [^File base-dir rel-path]
  (let [clean-rel (str/replace rel-path #"^/+" "")
        target (.getCanonicalFile (io/file base-dir clean-rel))
        base-canon (.getCanonicalPath base-dir)]
    (if (and (str/starts-with? (.getPath target) base-canon)
             (.isFile target))
      {:status 200
       :headers {"Content-Type" (content-type-for (.getName target))
                 "Cache-Control" "no-cache"}
       :body target}
      {:status 404
       :headers {"Content-Type" "text/plain"}
       :body (str "Not found: " rel-path)})))

(defn make-handler
  "Creates the Ring HTTP handler serving the WebGPU PoC UI, execution plan, tokenizer, and weight tensor slices."
  [{:keys [plan tensor-index quant-cache ple-info tokenizer model-dir weights-file]}]
  (let [public-dir (.getCanonicalFile (io/file "dev/resources/public"))
        plan-json (json/generate-string plan)]
    (fn [req]
      (let [uri (:uri req)]
        (cond
          (or (= uri "/") (= uri "/webgpu.html"))
          (serve-static-file public-dir "webgpu.html")

          (= uri "/api/health")
          {:status 200
           :headers {"Content-Type" "application/json"}
           :body (json/generate-string
                  {:status "ok"
                   :model (:model plan)
                   :mode (:mode plan)
                   :num_layers (:num_layers plan)
                   :max_seq_len (:max_seq_len plan)
                   :shader_count (count (:shaders plan))
                   :dispatch_count (count (:dispatches plan))
                   :weight_tensor_count (count tensor-index)})}

          (= uri "/api/plan")
          {:status 200
           :headers {"Content-Type" "application/json"
                     "Cache-Control" "no-cache"}
           :body plan-json}

          (str/starts-with? uri "/api/tensor/")
          (let [raw-key (subs uri (count "/api/tensor/"))
                tensor-key (URLDecoder/decode raw-key "UTF-8")]
            (if-let [entry (get tensor-index tensor-key)]
              (let [^bytes bs (fetch-tensor-bytes weights-file quant-cache entry)]
                {:status 200
                 :headers {"Content-Type" "application/octet-stream"
                           "Content-Length" (str (alength bs))
                           "Cache-Control" "public, max-age=3600"}
                 :body bs})
              {:status 404
               :headers {"Content-Type" "text/plain"}
               :body (str "Unknown tensor: " tensor-key)}))

          (str/starts-with? uri "/api/ple-row/")
          (if-not ple-info
            {:status 404 :headers {"Content-Type" "text/plain"} :body "PLE not enabled"}
            (let [tok-id (Long/parseLong (subs uri (count "/api/ple-row/")))
                  {:keys [offset row-bytes vocab-size]} ple-info]
              (if (and (>= tok-id 0) (< tok-id vocab-size))
                (let [^bytes bs (read-file-slice weights-file (+ offset (* tok-id row-bytes)) row-bytes)]
                  {:status 200
                   :headers {"Content-Type" "application/octet-stream"
                             "Content-Length" (str (alength bs))
                             "Cache-Control" "public, max-age=3600"}
                   :body bs})
                {:status 400 :headers {"Content-Type" "text/plain"} :body "Invalid token ID"})))

          (and (= uri "/api/tokenize") tokenizer)
          (let [body-str (if (:body req) (slurp (:body req)) "{}")
                {:keys [text raw]} (json/parse-string body-str true)
                prompt-text (if raw
                              (str text)
                              (str "<|turn>user\n" text "<turn|>\n<|turn>model\n<|thought>\n<thought|>"))
                bos (tok-proto/bos-id tokenizer)
                encoded (vec (tok-proto/encode tokenizer prompt-text))
                ids (if (and bos (not= (first encoded) bos))
                      (into [bos] encoded)
                      encoded)]
            {:status 200
             :headers {"Content-Type" "application/json"}
             :body (json/generate-string {:token_ids ids})})

          (and (= uri "/api/detokenize") tokenizer)
          (let [body-str (if (:body req) (slurp (:body req)) "{}")
                {:keys [token_ids]} (json/parse-string body-str true)
                decoded (tok-proto/decode tokenizer (mapv long token_ids))]
            {:status 200
             :headers {"Content-Type" "application/json"}
             :body (json/generate-string {:text decoded})})

          (= uri "/api/tokenizer/vocab.json")
          (serve-static-file model-dir "vocab.json")

          (= uri "/api/tokenizer/merges.txt")
          (serve-static-file model-dir "merges.txt")

          (str/starts-with? uri "/js/")
          (serve-static-file public-dir uri)

          :else
          {:status 404
           :headers {"Content-Type" "text/plain"}
           :body (str "Not found: " uri)})))))

(defn- parse-args
  [args]
  (loop [opts {:model "gpt2"
               :port default-port
               :max-seq-len nil
               :num-layers 12
               :model-dir nil}
         remaining args]
    (if (empty? remaining)
      opts
      (let [[flag val & more] remaining]
        (case flag
          "--model" (recur (assoc opts :model val) more)
          "--port" (recur (assoc opts :port (Long/parseLong val)) more)
          "--max-seq-len" (recur (assoc opts :max-seq-len (Long/parseLong val)) more)
          "--layers" (recur (assoc opts :num-layers (Long/parseLong val)) more)
          "--model-dir" (recur (assoc opts :model-dir val) more)
          (throw (ex-info (str "Unknown CLI flag: " flag) {:flag flag})))))))

(defn -main
  "Starts the WebGPU PoC HTTP server (--model gpt2|gemma4-e2b)."
  [& args]
  (let [{:keys [model port max-seq-len num-layers model-dir]} (parse-args args)
        compiled (case model
                   "gpt2"
                   (compile-gpt2-plan {:model-dir (or model-dir "../clj-einsum/.models/gpt2")
                                       :max-seq-len (or max-seq-len 32)
                                       :num-layers num-layers})
                   "gemma4-e2b"
                   (compile-gemma4-plan {:model-dir (or model-dir "../clj-einsum/.models/gemma-4-E2B-it")
                                         :max-seq-len (or max-seq-len 128)})
                   (throw (ex-info (str "Unknown --model: " model) {:model model})))
        handler (make-handler compiled)
        stop-fn (http/run-server handler {:port port :ip "127.0.0.1"})]
    (println (format "[webgpu-server] Serving %s WebGPU PoC on http://127.0.0.1:%d/" model port))
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable (fn [] (stop-fn :timeout 200))))
    @(promise)))
