(ns mealy.graph.cas
  "Content-Addressed Storage (CAS) harmonized with Bitecho's canonical Blob/Pointer model
   (bitecho.core.data compatible {:blob/id <64-hex> :blob/cid <64-hex> :blob/bytes ...}
   and {:cas/cid \"sha256:<64-hex>\"} bridge).
   Includes cross-platform primitive-array->le-bytes & primitive-array-cid with:
   1. Canonical ASCII header \"bitecho-tensor-v1|<dtype>|<shape>\\n\" (A-D26-5)
   2. IEEE 754 float -0.0 -> +0.0 and NaN (0x7fc00000 / 0x7ff8000000000000) canonicalization (A-CARB-D26-6)
   3. Full support for JVM primitive arrays and JS TypedArrays."
  (:require [clojure.string :as str]
            [mealy.graph.schema :as schema])
  #?(:clj (:import [java.nio ByteBuffer ByteOrder]
                   [java.nio.charset StandardCharsets]
                   [java.security MessageDigest])))

;; -----------------------------------------------------------------------------
;; 1. Cross-Platform UTF-8 & SHA-256 Digest Helpers
;; -----------------------------------------------------------------------------

(defn utf8->bytes
  "Encodes string s as a UTF-8 byte array (byte[] on JVM, Uint8Array on CLJS)."
  [s]
  #?(:clj (.getBytes (str (or s "")) StandardCharsets/UTF_8)
     :cljs (.encode (js/TextEncoder.) (str (or s "")))))

(defn bytes->utf8
  "Decodes a UTF-8 byte array (byte[] on JVM, Uint8Array on CLJS) to a string."
  [b]
  #?(:clj (String. ^bytes b StandardCharsets/UTF_8)
     :cljs (.decode (js/TextDecoder. "utf-8") b)))

(defn byte-length
  "Returns the byte length of a byte array or Uint8Array."
  ^long [b]
  #?(:clj (alength ^bytes b)
     :cljs (.-byteLength b)))

#?(:clj
   (def ^:private ^java.util.HexFormat hex-format (java.util.HexFormat/of)))

#?(:cljs
   (def ^:private sha256-k
     (js/Uint32Array.
      #js [0x428a2f98 0x71374491 0xb5c0fbcf 0xe9b5dba5 0x3956c25b 0x59f111f1 0x923f82a4 0xab1c5ed5
           0xd807aa98 0x12835b01 0x243185be 0x550c7dc3 0x72be5d74 0x80deb1fe 0x9bdc06a7 0xc19bf174
           0xe49b69c1 0xefbe4786 0x0fc19dc6 0x240ca1cc 0x2de92c6f 0x4a7484aa 0x5cb0a9dc 0x76f988da
           0x983e5152 0xa831c66d 0xb00327c8 0xbf597fc7 0xc6e00bf3 0xd5a79147 0x06ca6351 0x14292967
           0x27b70a85 0x2e1b2138 0x4d2c6dfc 0x53380d13 0x650a7354 0x766a0abb 0x81c2c92e 0x92722c85
           0xa2bfe8a1 0xa81a664b 0xc24b8b70 0xc76c51a3 0xd192e819 0xd6990624 0xf40e3585 0x106aa070
           0x19a4c116 0x1e376c08 0x2748774c 0x34b0bcb5 0x391c0cb3 0x4ed8aa4a 0x5b9cca4f 0x682e6ff3
           0x748f82ee 0x78a5636f 0x84c87814 0x8cc70208 0x90befffa 0xa4506ceb 0xbef9a3f7 0xc67178f2])))

#?(:cljs
   (defn- rotr32 [x n]
     (bit-or (unsigned-bit-shift-right x n) (bit-shift-left x (- 32 n)))))

#?(:cljs
   (defn- sha256-cljs-hex [u8]
     (let [bytes-u8 (if (instance? js/Uint8Array u8) u8 (js/Uint8Array. u8))
           len (.-length bytes-u8)
           bit-len (* len 8)
           padded-len (* (js/Math.ceil (/ (+ len 9) 64)) 64)
           padded (js/Uint8Array. padded-len)
           _ (.set padded bytes-u8 0)
           _ (aset padded len 0x80)
           dv (js/DataView. (.-buffer padded))
           _ (.setUint32 dv (- padded-len 8) (js/Math.floor (/ bit-len 4294967296)) false)
           _ (.setUint32 dv (- padded-len 4) (unsigned-bit-shift-right bit-len 0) false)
           w (js/Uint32Array. 64)
           h (js/Uint32Array. #js [0x6a09e667 0xbb67ae85 0x3c6ef372 0xa54ff53a
                                   0x510e527f 0x9b05688c 0x1f83d9ab 0x5be0cd19])]
       (loop [off 0]
         (when (< off padded-len)
           (dotimes [i 16]
             (aset w i (.getUint32 dv (+ off (* i 4)) false)))
           (loop [i 16]
             (when (< i 64)
               (let [v15 (aget w (- i 15))
                     s0 (bit-xor (rotr32 v15 7) (rotr32 v15 18) (unsigned-bit-shift-right v15 3))
                     v2 (aget w (- i 2))
                     s1 (bit-xor (rotr32 v2 17) (rotr32 v2 19) (unsigned-bit-shift-right v2 10))]
                 (aset w i (unsigned-bit-shift-right (+ (aget w (- i 16)) s0 (aget w (- i 7)) s1) 0))
                 (recur (inc i)))))
           (let [a (atom (aget h 0)) b (atom (aget h 1)) c (atom (aget h 2)) d (atom (aget h 3))
                 e (atom (aget h 4)) f (atom (aget h 5)) g (atom (aget h 6)) hh (atom (aget h 7))]
             (dotimes [i 64]
               (let [S1 (bit-xor (rotr32 @e 6) (rotr32 @e 11) (rotr32 @e 25))
                     ch (bit-xor (bit-and @e @f) (bit-and (bit-not @e) @g))
                     temp1 (unsigned-bit-shift-right (+ @hh S1 ch (aget sha256-k i) (aget w i)) 0)
                     S0 (bit-xor (rotr32 @a 2) (rotr32 @a 13) (rotr32 @a 22))
                     maj (bit-xor (bit-and @a @b) (bit-and @a @c) (bit-and @b @c))
                     temp2 (unsigned-bit-shift-right (+ S0 maj) 0)]
                 (reset! hh @g)
                 (reset! g @f)
                 (reset! f @e)
                 (reset! e (unsigned-bit-shift-right (+ @d temp1) 0))
                 (reset! d @c)
                 (reset! c @b)
                 (reset! b @a)
                 (reset! a (unsigned-bit-shift-right (+ temp1 temp2) 0))))
             (aset h 0 (unsigned-bit-shift-right (+ (aget h 0) @a) 0))
             (aset h 1 (unsigned-bit-shift-right (+ (aget h 1) @b) 0))
             (aset h 2 (unsigned-bit-shift-right (+ (aget h 2) @c) 0))
             (aset h 3 (unsigned-bit-shift-right (+ (aget h 3) @d) 0))
             (aset h 4 (unsigned-bit-shift-right (+ (aget h 4) @e) 0))
             (aset h 5 (unsigned-bit-shift-right (+ (aget h 5) @f) 0))
             (aset h 6 (unsigned-bit-shift-right (+ (aget h 6) @g) 0))
             (aset h 7 (unsigned-bit-shift-right (+ (aget h 7) @hh) 0)))
           (recur (+ off 64))))
       (apply str (for [i (range 8)]
                    (let [s (.toString (unsigned-bit-shift-right (aget h i) 0) 16)]
                      (str (apply str (repeat (- 8 (.-length s)) "0")) s)))))))

(defn sha256-bytes
  "Computes a 64-character lowercase hexadecimal SHA-256 digest of byte array b."
  [b]
  #?(:clj (let [md (MessageDigest/getInstance "SHA-256")]
            (.formatHex hex-format (.digest md ^bytes b)))
     :cljs (sha256-cljs-hex b)))

(defn sha256-str
  "Computes a 64-character lowercase hexadecimal SHA-256 digest of string s (UTF-8)."
  [s]
  (sha256-bytes (utf8->bytes s)))

(def compute-cid
  "Alias for sha256-bytes matching bitecho.core.data/compute-cid."
  sha256-bytes)

;; -----------------------------------------------------------------------------
;; 2. Canonical Tensor Serialization & IEEE 754 Canonicalization (A-D26-5, A-CARB-D26-6)
;; -----------------------------------------------------------------------------

(def ^:const CANONICAL-F32-NAN-BITS
  "Canonical IEEE 754 binary32 quiet NaN bit pattern (0x7fc00000)."
  (int 0x7fc00000))

(def ^:const CANONICAL-F64-NAN-BITS
  "Canonical IEEE 754 binary64 quiet NaN bit pattern (0x7ff8000000000000)."
  (long 0x7ff8000000000000))

(defn canonical-f32-bits
  "Normalizes an IEEE 754 float value to canonical 32-bit integer bits:
   - -0.0 and +0.0 both normalize to 0x00000000 (+0.0)
   - Any NaN normalizes to 0x7fc00000 (canonical quiet NaN)"
  ^long [v]
  (let [d (double v)]
    (cond
      #?(:clj (Double/isNaN d) :cljs (js/Number.isNaN d))
      CANONICAL-F32-NAN-BITS

      (zero? d)
      0

      :else
      #?(:clj (Float/floatToRawIntBits (float d))
         :cljs (let [ab (js/ArrayBuffer. 4)
                     dv (js/DataView. ab)]
                 (.setFloat32 dv 0 d true)
                 (.getInt32 dv 0 true))))))

(defn canonical-f64-bits
  "Normalizes an IEEE 754 double value to canonical 64-bit integer bits:
   - -0.0 and +0.0 both normalize to 0x0000000000000000 (+0.0)
   - Any NaN normalizes to 0x7ff8000000000000 (canonical quiet NaN)"
  ^long [v]
  (let [d (double v)]
    (cond
      #?(:clj (Double/isNaN d) :cljs (js/Number.isNaN d))
      CANONICAL-F64-NAN-BITS

      (zero? d)
      0

      :else
      #?(:clj (Double/doubleToRawLongBits d)
         :cljs d))))

#?(:clj (def ^:private float-array-class (Class/forName "[F")))
#?(:clj (def ^:private int-array-class (Class/forName "[I")))
#?(:clj (def ^:private long-array-class (Class/forName "[J")))
#?(:clj (def ^:private double-array-class (Class/forName "[D")))
#?(:clj (def ^:private short-array-class (Class/forName "[S")))

(defn primitive-array?
  "Returns true if x is a primitive JVM array ([F, [I, [J, [D, [S, [B) or JS TypedArray."
  [x]
  #?(:clj (or (instance? float-array-class x)
              (instance? int-array-class x)
              (instance? long-array-class x)
              (instance? double-array-class x)
              (instance? short-array-class x)
              (bytes? x))
     :cljs (or (instance? js/Float32Array x)
               (instance? js/Int32Array x)
               (instance? js/Float64Array x)
               (instance? js/Int16Array x)
               (instance? js/Uint8Array x)
               (instance? js/Int8Array x)
               (and (exists? js/BigInt64Array) (instance? js/BigInt64Array x)))))

(defn- normalize-dtype-str
  [dt]
  (let [n (if (keyword? dt) (name dt) (str dt))]
    (case n
      ("f32" "float" "float32") "f32"
      ("i32" "int" "int32") "i32"
      ("i64" "long" "int64") "i64"
      ("f64" "double" "float64") "f64"
      ("i16" "short" "int16") "i16"
      ("u8" "i8" "byte" "bytes" "raw") "u8"
      n)))

(defn tensor-header-str
  "Formats the canonical Bitecho tensor domain-separation header (A-D26-5):
   \"bitecho-tensor-v1|<dtype>|<shape>\\n\"."
  [dtype shape]
  (str "bitecho-tensor-v1|" (normalize-dtype-str dtype) "|" (pr-str (vec shape)) "\n"))

(defn- detect-array-meta
  [val opts]
  (let [custom-shape (cond
                       (vector? opts) opts
                       (and (map? opts) (:shape opts)) (vec (:shape opts))
                       :else nil)
        custom-dtype (when (map? opts) (:dtype opts))]
    #?(:clj
       (cond
         (instance? float-array-class val)
         (let [n (alength ^floats val)]
           {:dtype (or custom-dtype :f32) :kind :tensor/f32 :shape (or custom-shape [n]) :count n :elem-bytes 4})

         (instance? int-array-class val)
         (let [n (alength ^ints val)]
           {:dtype (or custom-dtype :i32) :kind :tensor/i32 :shape (or custom-shape [n]) :count n :elem-bytes 4})

         (instance? long-array-class val)
         (let [n (alength ^longs val)]
           {:dtype (or custom-dtype :i64) :kind :tensor/i64 :shape (or custom-shape [n]) :count n :elem-bytes 8})

         (instance? double-array-class val)
         (let [n (alength ^doubles val)]
           {:dtype (or custom-dtype :f64) :kind :tensor/f64 :shape (or custom-shape [n]) :count n :elem-bytes 8})

         (instance? short-array-class val)
         (let [n (alength ^shorts val)]
           {:dtype (or custom-dtype :i16) :kind :tensor/i16 :shape (or custom-shape [n]) :count n :elem-bytes 2})

         (bytes? val)
         (let [n (alength ^bytes val)]
           {:dtype (or custom-dtype :u8) :kind :bytes/raw :shape (or custom-shape [n]) :count n :elem-bytes 1})

         :else nil)
       :cljs
       (cond
         (instance? js/Float32Array val)
         (let [n (.-length val)]
           {:dtype (or custom-dtype :f32) :kind :tensor/f32 :shape (or custom-shape [n]) :count n :elem-bytes 4})

         (instance? js/Int32Array val)
         (let [n (.-length val)]
           {:dtype (or custom-dtype :i32) :kind :tensor/i32 :shape (or custom-shape [n]) :count n :elem-bytes 4})

         (and (exists? js/BigInt64Array) (instance? js/BigInt64Array val))
         (let [n (.-length val)]
           {:dtype (or custom-dtype :i64) :kind :tensor/i64 :shape (or custom-shape [n]) :count n :elem-bytes 8})

         (instance? js/Float64Array val)
         (let [n (.-length val)]
           {:dtype (or custom-dtype :f64) :kind :tensor/f64 :shape (or custom-shape [n]) :count n :elem-bytes 8})

         (instance? js/Int16Array val)
         (let [n (.-length val)]
           {:dtype (or custom-dtype :i16) :kind :tensor/i16 :shape (or custom-shape [n]) :count n :elem-bytes 2})

         (or (instance? js/Uint8Array val) (instance? js/Int8Array val))
         (let [n (.-length val)]
           {:dtype (or custom-dtype :u8) :kind :bytes/raw :shape (or custom-shape [n]) :count n :elem-bytes 1})

         :else nil))))

(defn primitive-array->le-bytes
  "Serializes a primitive array (or TypedArray) into a canonical byte array prefixed with
   \"bitecho-tensor-v1|<dtype>|<shape>\\n\" (A-D26-5) followed by little-endian element bytes
   with IEEE 754 -0.0 -> +0.0 and quiet-NaN canonicalization (A-CARB-D26-6)."
  ([val]
   (primitive-array->le-bytes val nil))
  ([val opts]
   (when-let [{:keys [dtype shape count elem-bytes]} (detect-array-meta val opts)]
     (let [hdr-bytes (utf8->bytes (tensor-header-str dtype shape))
           hdr-len (byte-length hdr-bytes)
           body-len (* (long count) (long elem-bytes))
           total-len (+ hdr-len body-len)]
       #?(:clj
          (let [out (byte-array total-len)
                _ (System/arraycopy hdr-bytes 0 out 0 hdr-len)
                bb (.order (ByteBuffer/wrap out hdr-len body-len) ByteOrder/LITTLE_ENDIAN)]
            (cond
              (instance? float-array-class val)
              (let [arr ^floats val]
                (dotimes [i count]
                  (.putInt bb (int (canonical-f32-bits (aget arr i))))))

              (instance? int-array-class val)
              (let [arr ^ints val]
                (dotimes [i count]
                  (.putInt bb (aget arr i))))

              (instance? long-array-class val)
              (let [arr ^longs val]
                (dotimes [i count]
                  (.putLong bb (aget arr i))))

              (instance? double-array-class val)
              (let [arr ^doubles val]
                (dotimes [i count]
                  (.putLong bb (canonical-f64-bits (aget arr i)))))

              (instance? short-array-class val)
              (let [arr ^shorts val]
                (dotimes [i count]
                  (.putShort bb (aget arr i))))

              (bytes? val)
              (System/arraycopy val 0 out hdr-len count))
            out)
          :cljs
          (let [out (js/Uint8Array. total-len)
                _ (.set out hdr-bytes 0)
                dv (js/DataView. (.-buffer out) hdr-len body-len)]
            (cond
              (instance? js/Float32Array val)
              (dotimes [i count]
                (.setInt32 dv (* i 4) (canonical-f32-bits (aget val i)) true))

              (instance? js/Int32Array val)
              (dotimes [i count]
                (.setInt32 dv (* i 4) (aget val i) true))

              (and (exists? js/BigInt64Array) (instance? js/BigInt64Array val))
              (dotimes [i count]
                (.setBigInt64 dv (* i 8) (aget val i) true))

              (instance? js/Float64Array val)
              (dotimes [i count]
                (let [v (aget val i)
                      off (* i 8)]
                  (cond
                    (js/Number.isNaN v)
                    (do (.setUint32 dv off 0x00000000 true)
                        (.setUint32 dv (+ off 4) 0x7ff80000 true))
                    (zero? v)
                    (do (.setUint32 dv off 0x00000000 true)
                        (.setUint32 dv (+ off 4) 0x00000000 true))
                    :else
                    (.setFloat64 dv off v true))))

              (instance? js/Int16Array val)
              (dotimes [i count]
                (.setInt16 dv (* i 2) (aget val i) true))

              (or (instance? js/Uint8Array val) (instance? js/Int8Array val))
              (dotimes [i count]
                (.setUint8 dv i (bit-and (aget val i) 0xff))))
            out))))))

(defn- argmax-numeric-array
  ^long [arr ^long n]
  (if (<= n 0)
    0
    (loop [i 1
           max-idx 0
           max-val (double (aget arr 0))]
      (if (< i n)
        (let [v (double (aget arr i))]
          (if (> v max-val)
            (recur (inc i) i v)
            (recur (inc i) max-idx max-val)))
        max-idx))))

(defn- digest-primitive-array
  [val opts]
  (when-let [meta-info (detect-array-meta val opts)]
    (let [le-bytes (primitive-array->le-bytes val opts)
          hex (sha256-bytes le-bytes)
          n (:count meta-info)
          kind (:kind meta-info)
          argmax (when (and (pos? n) (contains? #{:tensor/f32 :tensor/i32} kind))
                   (int (argmax-numeric-array val n)))]
      {:hex hex
       :le-bytes le-bytes
       :bytes-cnt (byte-length le-bytes)
       :kind kind
       :shape (:shape meta-info)
       :argmax argmax})))

(defn primitive-array-cid
  "Computes the deterministic 'sha256:<64-hex>' content identifier for a primitive array
   over its canonical 'bitecho-tensor-v1|<dtype>|<shape>\\n' + little-endian IEEE 754 normalized bytes."
  ([val]
   (primitive-array-cid val nil))
  ([val opts]
   (when-let [{:keys [hex]} (digest-primitive-array val opts)]
     (str "sha256:" hex))))

;; -----------------------------------------------------------------------------
;; 3. Bitecho-Harmonized Blob & Pointer Primitives
;; -----------------------------------------------------------------------------

(defn cas-ptr?
  "Returns true if x conforms to a CAS pointer map."
  [x]
  (schema/cas-ptr? x))

(defn normalize-cid-hex
  "Extracts the 64-character lowercase hex digest from either 'sha256:<hex>' or '<hex>'."
  [cid]
  (when (string? cid)
    (let [trimmed (str/lower-case (str/trim cid))]
      (if (str/starts-with? trimmed "sha256:")
        (subs trimmed 7)
        trimmed))))

(defn make-blob
  "Constructs a Bitecho-compatible Blob map {:blob/id <64-hex> :blob/cid <64-hex> :blob/bytes ...}."
  ([content]
   (make-blob content "application/octet-stream"))
  ([content media-type]
   (let [bs (cond
              (primitive-array? content)
              (if #?(:clj (bytes? content) :cljs (instance? js/Uint8Array content))
                content
                (primitive-array->le-bytes content))

              (string? content)
              (utf8->bytes content)

              :else
              (utf8->bytes (pr-str content)))
         hex (sha256-bytes bs)]
     {:blob/id hex
      :blob/cid hex
      :blob/media-type (str (or media-type "application/octet-stream"))
      :blob/bytes bs})))

(defn verify-blob
  "Verifies that a Blob map has valid structure and matching SHA-256 content CID."
  [blob]
  (let [expected (normalize-cid-hex (or (:blob/id blob) (:blob/cid blob)))
        bs (:blob/bytes blob)]
    (boolean
     (and (map? blob)
          (string? expected)
          (== 64 (count expected))
          (some? bs)
          (= expected (sha256-bytes bs))))))

;; -----------------------------------------------------------------------------
;; 4. Store Construction & Operations (Blob + Pointer + CasPtr Bridge)
;; -----------------------------------------------------------------------------

(defn create-cas-store
  "Creates a new in-memory Content-Addressed Store wrapping an atom.
   Stores both Bitecho Blobs/Pointers and graph CasPtr values."
  []
  {:entries (atom {})
   :pointers (atom {})})

(defn- store-atom
  [store]
  (if (instance? #?(:clj clojure.lang.IAtom :cljs Atom) store)
    store
    (or (:entries store)
        (throw (ex-info "Invalid CAS store: missing atom or :entries" {:store store})))))

(defn put-blob!
  "Verifies and inserts a Bitecho Blob into the CAS store, indexing by both <64-hex> and 'sha256:<64-hex>'."
  [store blob]
  (when-not (verify-blob blob)
    (throw (ex-info "Blob CID verification failed" {:blob blob})))
  (let [hex (normalize-cid-hex (or (:blob/id blob) (:blob/cid blob)))
        cid (str "sha256:" hex)
        canon-blob (assoc blob :blob/id hex :blob/cid hex)
        ptr {:cas/cid cid
             :cas/kind :bytes/raw
             :cas/uri (str "mem://cas/" hex)
             :cas/bytes (byte-length (:blob/bytes blob))
             :blob/id hex
             :blob/cid hex}
        atm (store-atom store)
        entry {:ptr ptr :blob canon-blob :value (:blob/bytes canon-blob)}]
    (swap! atm assoc cid entry hex entry)
    canon-blob))

(defn get-blob
  "Retrieves a Bitecho Blob map by <64-hex> or 'sha256:<64-hex>' CID from the CAS store."
  [store cid-or-ptr]
  (let [raw-id (if (map? cid-or-ptr)
                 (or (:blob/id cid-or-ptr) (:blob/cid cid-or-ptr) (:cas/cid cid-or-ptr))
                 cid-or-ptr)
        hex (normalize-cid-hex raw-id)
        atm (store-atom store)]
    (when hex
      (:blob (or (get @atm hex) (get @atm (str "sha256:" hex)))))))

(defn put-pointer!
  "Binds a mutable Pointer (subnet, path) -> target-cid with monotonic :pointer/seq in the CAS store."
  [store {:keys [pointer/subnet pointer/path pointer/seq pointer/target] :as pointer}]
  (let [sub (str (or subnet "global"))
        p (str path)
        s (long (or seq 1))
        norm-target (normalize-cid-hex target)
        canon-ptr (assoc pointer
                         :pointer/subnet sub
                         :pointer/path p
                         :pointer/seq s
                         :pointer/target norm-target)]
    (when-let [ptrs (:pointers store)]
      (swap! ptrs update [sub p]
             (fn [existing]
               (if (or (nil? existing) (> s (long (:pointer/seq existing 0))))
                 canon-ptr
                 existing))))
    canon-ptr))

(defn resolve-pointer
  "Resolves (subnet, path) in the store's Pointer table to its current Pointer map."
  [store subnet path]
  (when-let [ptrs (:pointers store)]
    (get @ptrs [(str (or subnet "global")) (str path)])))

(defn put!
  "Stores value val in the CAS store, returning an immutable CasPtr map harmonized with Bitecho Blob IDs.
   Options can specify:
     :cid   - custom CID (defaults to \"sha256:\" + SHA-256 of canonical bytes)
     :kind  - keyword (defaults to :text/utf8 if string?, :tensor/* if primitive array, or :edn/value)
     :uri   - string URI (defaults to \"mem://cas/\" + hex hash)
     :bytes - integer byte size
     :shape - optional shape vector"
  ([store val]
   (put! store val {}))
  ([store val opts]
   (let [prim-info (digest-primitive-array val opts)
         raw-bytes (if prim-info
                     (:le-bytes prim-info)
                     (if (string? val)
                       (utf8->bytes val)
                       (utf8->bytes (pr-str val))))
         hex (if (:cid opts)
               (normalize-cid-hex (:cid opts))
               (or (:hex prim-info) (sha256-bytes raw-bytes)))
         cid (if (and (:cid opts) (str/starts-with? (str (:cid opts)) "sha256:"))
               (:cid opts)
               (str "sha256:" hex))
         kind (or (:kind opts)
                  (:kind prim-info)
                  (if (string? val) :text/utf8 :edn/value))
         uri (or (:uri opts) (str "mem://cas/" hex))
         bytes-cnt (or (:bytes opts)
                       (:bytes-cnt prim-info)
                       (byte-length raw-bytes))
         shape (or (:shape opts) (:shape prim-info))
         argmax (or (:argmax opts) (:argmax prim-info))
         ptr (cond-> {:cas/cid cid
                      :cas/kind kind
                      :cas/uri uri
                      :cas/bytes bytes-cnt
                      :blob/id hex
                      :blob/cid hex}
               shape (assoc :cas/shape shape)
               (some? argmax) (assoc :cas/argmax (int argmax)))
         blob {:blob/id hex
               :blob/cid hex
               :blob/media-type (name kind)
               :blob/bytes raw-bytes}
         atm (store-atom store)
         entry {:ptr ptr :blob blob :value val}]
     (swap! atm assoc cid entry hex entry)
     ptr)))

(defn resolve-ptr
  "Resolves a pointer x in the CAS store (by :cas/cid, :blob/id, or :blob/cid).
   If x is a cas-ptr?, returns the stored :value (or nil if not found).
   If x is not a cas-ptr?, returns x unchanged."
  [store x]
  (if (and store (cas-ptr? x))
    (let [atm (store-atom store)
          cid (or (:cas/cid x) (:blob/id x) (:blob/cid x))
          hex (normalize-cid-hex cid)
          entry (or (get @atm cid) (when hex (get @atm hex)) (when hex (get @atm (str "sha256:" hex))))]
      (:value entry))
    x))

(def ^:private primitive-cas-kinds
  #{:tensor/f32 :tensor/i32 :tensor/i64 :tensor/f64 :tensor/i16 :bytes/raw})

(defn externalize-primitives!
  "Recursively traverses `payload` and stores any primitive arrays or TypedArrays
   in `store` via `put!`, replacing them with pure-EDN `CasPtr` maps."
  [store payload]
  (if (nil? store)
    payload
    (cond
      (primitive-array? payload)
      (put! store payload)

      (vector? payload)
      (mapv #(externalize-primitives! store %) payload)

      (and (map? payload) (not (cas-ptr? payload)))
      (persistent!
       (reduce-kv (fn [acc k v]
                    (assoc! acc k (externalize-primitives! store v)))
                  (transient {})
                  payload))

      :else
      payload)))

(defn resolve-payload
  "Recursively traverses `payload` and resolves any primitive-array `CasPtr` (`:tensor/*` or `:bytes/raw`)
   whose `:cas/cid` / `:blob/id` is present in `store`. If `store` does not contain the entry,
   leaves the `CasPtr` intact."
  [store payload]
  (if (nil? store)
    payload
    (cond
      (and (cas-ptr? payload) (contains? primitive-cas-kinds (:cas/kind payload)))
      (let [v (resolve-ptr store payload)]
        (if (some? v) v payload))

      (vector? payload)
      (mapv #(resolve-payload store %) payload)

      (and (map? payload) (not (cas-ptr? payload)))
      (persistent!
       (reduce-kv (fn [acc k v]
                    (assoc! acc k (resolve-payload store v)))
                  (transient {})
                  payload))

      :else
      payload)))

(defn maybe-externalize!
  "If payload is a string exceeding max-inline-chars in length, stores it in the CAS
   store and returns the resulting CasPtr; otherwise returns payload unchanged."
  [store payload max-inline-chars]
  (if (and (string? payload) (> (count payload) (long max-inline-chars)))
    (put! store payload {:kind :text/utf8})
    payload))
