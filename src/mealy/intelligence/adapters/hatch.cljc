(ns mealy.intelligence.adapters.hatch
  "Hatch Adapter for Mealy Intelligence.
   Routes LLM completions through the local Hatch daemon inference Unix socket
   instead of a remote HTTP API.

   Wire protocol (see the Spaces runtime reference implementation):
   the daemon owns a Unix socket (HATCH_SPACE_INFERENCE_SOCKET, e.g.
   /run/hatch/sandbox/space-inference.sock) speaking length-prefixed JSON
   frames — a 4-byte big-endian length followed by a UTF-8 JSON payload.
   A completion request is {\"kind\" \"complete\", \"request_id\"
   \"space-inference-<uuid>\", \"slug\" <string>, \"prompt\" <string>,
   \"system\" <string, optional>, \"json_schema\" <JSON Schema>,
   \"timeout_secs\" <int, optional>}. The daemon answers with one frame
   {\"ok\" true, \"result\" {\"kind\" \"complete\", \"content\" <validated
   against json_schema>, \"model\" <string>, \"usage\" <map, optional>}}
   and closes the connection, or {\"ok\" false, \"error\" <string>,
   \"error_code\" <string, optional>}.

   This namespace is pure (Sans-IO): it only builds the request map and
   parses the daemon's response envelope. The socket dial and framing live
   in the :ipc-request action executor (mealy.runtime.jvm.ipc). The provider
   config supplies :socket-path and :slug; the daemon may reject an
   unregistered slug, which surfaces as an ordinary adapter error."
  (:require [clojure.string :as str]
            #?(:clj [cheshire.core :as json])))

(defn- decode-json [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

(def ^:private response-schema
  "JSON Schema sent with every completion request. The daemon validates its
   reply against this schema, so a successful content is always
   {\"response\" <string>}."
  {:type "object"
   :properties {:response {:type "string"}}
   :required ["response"]
   :additionalProperties false})

(defn- generate-request-id []
  #?(:clj (str (java.util.UUID/randomUUID))
     :cljs (str (random-uuid))))

(defn- system-content
  "Content of the first system message, or nil when there is none."
  [messages]
  (:content (first (filter #(= (:role %) "system") messages))))

(defn- render-prompt
  "Renders the non-system messages as \"role: content\" lines, one per line."
  [messages]
  (->> messages
       (remove #(= (:role %) "system"))
       (map (fn [m] (str (:role m) ": " (:content m))))
       (str/join "\n")))

(defn build-request
  "Pure function to build the Hatch IPC request map.
   Returns {:socket-path <string> :payload <complete-request map>} for the
   :ipc-request action executor. The 3-arity generates a request id; the
   4-arity takes an explicit one (deterministic, for tests)."
  ([socket-path slug messages]
   (build-request socket-path slug messages (generate-request-id)))
  ([socket-path slug messages request-id]
   (let [payload (cond-> {:kind "complete"
                          :request_id (str "space-inference-" request-id)
                          :slug slug
                          :prompt (render-prompt messages)
                          :json_schema response-schema}
                   (system-content messages)
                   (assoc :system (system-content messages)))]
     {:socket-path socket-path
      :payload payload})))

(defn- extract-text
  "Extracts the reply text from a validated completion content value."
  [content]
  (cond
    (string? content) content
    (map? content) (or (:response content) (get content "response")
                       (:text content) (get content "text")
                       (:content content) (get content "content")
                       (pr-str content))
    (nil? content) ""
    :else (pr-str content)))

(defn- extract-tokens
  "Extracts a token count from a usage map, or 0 when it carries none."
  [usage]
  (if (map? usage)
    (let [n (or (:total_tokens usage) (get usage "total_tokens")
                (:totalTokens usage) (get usage "totalTokens")
                (:tokens usage) (get usage "tokens"))]
      (if (number? n) (long n) 0))
    0))

(defn parse-response
  "Pure function to parse the daemon's response envelope.
   Expects :body to be the already-parsed envelope map (or a JSON string).
   Returns {:response <string> :tokens <long>} on success, or
   {:error true :reason <string> :backoff-ms <long>} on failure."
  [response-map]
  (let [status (or (:status response-map) 500)
        body (:body response-map)
        parsed-body (cond
                      (map? body) body
                      (string? body) (try (decode-json body)
                                          (catch #?(:clj Exception :cljs :default) _
                                            ::unparseable))
                      :else nil)]
    (cond
      (= parsed-body ::unparseable)
      {:error true
       :reason "Hatch IPC response was not valid JSON"
       :backoff-ms 1000}

      (and (>= status 200) (< status 300)
           (:ok parsed-body)
           (map? (:result parsed-body))
           (= "complete" (:kind (:result parsed-body))))
      (let [result (:result parsed-body)]
        {:response (extract-text (:content result))
         :tokens (extract-tokens (:usage result))})

      :else
      (let [error-msg (cond
                        (:error parsed-body) (:error parsed-body)
                        (and (>= status 200) (< status 300))
                        "Hatch IPC response missing a complete result"
                        :else (str "Hatch IPC error: " status))
            error-code (:error_code parsed-body)
            rate-limited? (or (= status 429)
                              (= error-code "rate_limited")
                              (= error-code "rate-limited"))]
        {:error true
         :reason error-msg
         :backoff-ms (if rate-limited? 60000 1000)}))))
