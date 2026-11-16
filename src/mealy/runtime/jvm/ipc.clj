(ns mealy.runtime.jvm.ipc
  "Unix-domain-socket IPC client for the Hatch daemon inference socket.
   Speaks length-prefixed JSON frames: a 4-byte big-endian length followed
   by a UTF-8 JSON payload (max 32 MiB per frame, matching the daemon).
   The daemon answers with exactly one frame and closes the connection.
   Requires JDK 16+ (java.net.UnixDomainSocketAddress)."
  (:require [cheshire.core :as json])
  (:import [java.io ByteArrayOutputStream]
           [java.net UnixDomainSocketAddress]
           [java.nio ByteBuffer]
           [java.nio.channels SocketChannel]
           [java.nio.charset StandardCharsets]
           [java.util.concurrent ExecutionException TimeUnit TimeoutException]))

(def max-frame-bytes
  "Maximum frame size in bytes (32 MiB), matching the daemon's own cap."
  (* 32 1024 1024))

(defn encode-frame
  "Encodes a payload map as a length-prefixed JSON frame (byte array):
   4-byte big-endian payload length followed by the UTF-8 JSON bytes.
   Throws ex-info when the payload exceeds max-frame-bytes."
  [payload-map]
  (let [payload (.getBytes ^String (json/generate-string payload-map) StandardCharsets/UTF_8)
        len (alength payload)]
    (when (> len max-frame-bytes)
      (throw (ex-info "Hatch IPC request frame too large"
                      {:bytes len :max-bytes max-frame-bytes})))
    (let [buf (ByteBuffer/allocate (+ 4 len))]
      (.putInt buf len)
      (.put buf payload)
      (.array buf))))

(defn decode-frame
  "Decodes a length-prefixed JSON frame (byte array) into a map with
   keyword keys. Throws ex-info on truncation or an oversized length."
  [^bytes bs]
  (let [total (alength bs)]
    (when (< total 4)
      (throw (ex-info "Hatch IPC response was truncated"
                      {:bytes total})))
    (let [buf (ByteBuffer/wrap bs)
          len (.getInt buf)]
      (when (> len max-frame-bytes)
        (throw (ex-info "Hatch IPC response frame too large"
                        {:bytes len :max-bytes max-frame-bytes})))
      (when (< (- total 4) len)
        (throw (ex-info "Hatch IPC response ended before full frame arrived"
                        {:bytes total :frame-bytes len})))
      (json/parse-string (String. bs 4 len StandardCharsets/UTF_8) true))))

(defn send-ipc-request!
  "Sends one length-prefixed JSON frame to the Unix socket at socket-path
   and returns the decoded response map. Blocks until the daemon closes
   the connection (its single-frame reply) or timeout-ms elapses.
   Throws ex-info on connect failure, timeout, truncation, or an
   oversized response frame."
  [socket-path payload-map timeout-ms]
  (let [addr (UnixDomainSocketAddress/of ^String socket-path)
        ch (SocketChannel/open addr)]
    (try
      (.write ch (ByteBuffer/wrap (encode-frame payload-map)))
      (let [reader (future
                     (let [out (ByteArrayOutputStream.)
                           buf (ByteBuffer/allocate 8192)]
                       (loop []
                         (let [n (.read ch buf)]
                           (when (pos? n)
                             (.write out (.array buf) 0 n)
                             (.clear buf)
                             (recur))))
                       (.toByteArray out)))]
        (try
          (decode-frame (.get ^java.util.concurrent.Future reader timeout-ms TimeUnit/MILLISECONDS))
          (catch TimeoutException _
            (try (.close ch) (catch Exception _ nil))
            (throw (ex-info "Hatch IPC request timed out"
                            {:socket-path socket-path :timeout-ms timeout-ms})))
          (catch ExecutionException e
            (throw (or (.getCause e) e)))))
      (finally
        (try (.close ch) (catch Exception _ nil))))))
