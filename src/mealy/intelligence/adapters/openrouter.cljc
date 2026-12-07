(ns mealy.intelligence.adapters.openrouter
  "OpenRouter Responses API Adapter for Mealy Intelligence (`https://openrouter.ai/api/v1/responses`).
   Pure Sans-IO `.cljc` module targeting OpenRouter's free-models collection and Responses API shape.
   Returns HTTP request descriptors for the `:http-request` action executor and parses
   pre-parsed EDN or raw JSON response envelopes cleanly across JVM and ClojureScript."
  (:require [clojure.string :as str]
            #?(:clj [cheshire.core :as json])))

(def default-url
  "Canonical OpenRouter Responses API endpoint."
  "https://openrouter.ai/api/v1/responses")

(def default-model
  "Canonical default free-tier OpenRouter model router from the free-models collection."
  "openrouter/free")

(def default-timeout-ms
  "Bounded per-attempt HTTP timeout in milliseconds (30 seconds)."
  30000)

(def default-retry-policy
  "Bounded retry policy for transient OpenRouter free-tier 429/5xx/timeout errors.
   Hard-capped to prevent unbounded spinning on shared free-tier quotas."
  {:max-retries 2
   :base-backoff-ms 500
   :max-backoff-ms 8000})

(def ^:private max-allowed-retries
  "Hard upper bound on per-request retries regardless of caller configuration."
  5)

(defn- normalize-retry-policy [policy]
  (let [p (if (map? policy) policy {})
        max-r (if (number? (:max-retries p))
                (long (:max-retries p))
                (:max-retries default-retry-policy))
        bounded-r (min max-allowed-retries (max 0 max-r))
        base-ms (max 0 (if (number? (:base-backoff-ms p))
                         (long (:base-backoff-ms p))
                         (:base-backoff-ms default-retry-policy)))
        max-ms (max base-ms (if (number? (:max-backoff-ms p))
                              (long (:max-backoff-ms p))
                              (:max-backoff-ms default-retry-policy)))]
    {:max-retries bounded-r
     :base-backoff-ms base-ms
     :max-backoff-ms max-ms}))

(defn- resolve-timeout-ms [timeout-ms]
  (if (and (number? timeout-ms) (pos? (long timeout-ms)))
    (long timeout-ms)
    default-timeout-ms))

(defn- encode-json [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

(defn- decode-json [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

(defn- resolve-url [url]
  (if (or (nil? url) (not (string? url)) (str/blank? url))
    default-url
    (let [trimmed (str/replace url #"/+$" "")]
      (if (str/ends-with? trimmed "/responses")
        trimmed
        (str trimmed "/responses")))))

(defn- resolve-model [model]
  (if (and (string? model) (not (str/blank? model)))
    model
    default-model))

(defn- format-input-item [m]
  (if (and (map? m) (or (contains? m :type) (contains? m "type")))
    m
    {:role (str (or (:role m) (get m "role") "user"))
     :content (str (or (:content m) (get m "content") ""))}))

(defn- format-input [messages]
  (cond
    (string? messages) messages
    (sequential? messages) (mapv format-input-item messages)
    (nil? messages) ""
    :else (str messages)))

(defn mcp-tools->openrouter-tools
  "Converts a collection of MCP `tools/list` descriptors into OpenRouter Responses API tool maps."
  [mcp-tools]
  (->> (or mcp-tools [])
       (keep (fn [tool]
               (when (map? tool)
                 (let [tname (or (:name tool) (get tool "name"))
                       tdesc (or (:description tool) (get tool "description") "")
                       schema (or (:inputSchema tool) (get tool "inputSchema")
                                  (:parameters tool) (get tool "parameters")
                                  {"type" "object" "properties" {}})]
                   (when (and (string? tname) (not (str/blank? tname)))
                     {:type "function"
                      :name tname
                      :description (str tdesc)
                      :parameters schema})))))
       vec))

(defn format-tool-call-output
  "Formats a Responses API `function_call_output` input item for `call-id`."
  [call-id output]
  {:type "function_call_output"
   :call_id (str (or call-id ""))
   :output (cond
             (string? output) output
             (nil? output) ""
             :else (encode-json output))})

(defn build-request
  "Pure function to build an HTTP request descriptor map for the OpenRouter Responses API.
   Supports `(build-request api-key model messages)` and `(build-request api-key model messages opts)`
   where `opts` may include `:url`, `:referer`, `:title`, `:instructions`, `:max-output-tokens`,
   `:tools`, `:tool-choice`, `:timeout-ms`, and `:retry-policy`."
  ([api-key model messages]
   (build-request api-key model messages nil))
  ([api-key model messages opts]
   (let [{:keys [url referer title instructions max-output-tokens
                 tools tool-choice timeout-ms retry-policy]} opts
         payload (cond-> {:model (resolve-model model)
                          :input (format-input messages)}
                   (and (string? instructions) (not (str/blank? instructions)))
                   (assoc :instructions instructions)

                   (number? max-output-tokens)
                   (assoc :max_output_tokens (long max-output-tokens))

                   (seq tools)
                   (assoc :tools (vec tools))

                   (some? tool-choice)
                   (assoc :tool_choice tool-choice))
         headers (cond-> {"Authorization" (str "Bearer " (or api-key ""))
                          "Content-Type" "application/json"}
                   (and (string? referer) (not (str/blank? referer)))
                   (assoc "HTTP-Referer" referer)

                   (and (string? title) (not (str/blank? title)))
                   (assoc "X-Title" title))]
     {:method :post
      :url (resolve-url url)
      :headers headers
      :body (encode-json payload)
      :timeout (resolve-timeout-ms timeout-ms)
      :retry-policy (normalize-retry-policy retry-policy)})))

(defn- parse-body-safe [body]
  (cond
    (map? body) body
    (string? body) (try
                     (let [parsed (decode-json body)]
                       (if (map? parsed) parsed body))
                     (catch #?(:clj Exception :cljs :default) _
                       body))
    :else body))

(defn- extract-error-reason [status response-map parsed-body]
  (let [nested-err (when (map? parsed-body) (:error parsed-body))
        nested-msg (when (map? nested-err) (or (:message nested-err) (:error nested-err)))
        metadata-raw (when (map? nested-err) (get-in nested-err [:metadata :raw]))]
    (or (when (string? (:reason response-map)) (:reason response-map))
        (when (and (= "Provider returned error" nested-msg)
                   (string? metadata-raw)
                   (not (str/blank? metadata-raw)))
          metadata-raw)
        nested-msg
        (when (string? nested-err) nested-err)
        (when (and (map? parsed-body) (string? (:message parsed-body)))
          (:message parsed-body))
        (when (and (map? parsed-body) (string? (:reason parsed-body)))
          (:reason parsed-body))
        (str "OpenRouter HTTP Error: " (or status "unknown")))))

(defn- rate-limited? [status parsed-body reason]
  (let [nested-err (when (map? parsed-body) (:error parsed-body))
        code (when (map? nested-err) (:code nested-err))
        reason-str (str (or reason "") " " (or code ""))]
    (boolean
     (or (= status 429)
         (= code 429)
         (= code "rate_limited")
         (re-find #"(?i)rate.?limit|too many requests" reason-str)))))

(defn- extract-content-part-text [part]
  (cond
    (string? part) part
    (map? part) (let [ptype (:type part)]
                  (when (or (nil? ptype)
                            (= ptype "output_text")
                            (= ptype "text"))
                    (or (:text part) (:content part))))
    :else nil))

(defn- extract-content-text [content]
  (cond
    (string? content) content
    (sequential? content) (let [parts (keep extract-content-part-text content)]
                            (when (seq parts)
                              (apply str parts)))
    :else nil))

(defn- extract-message-item-text [item]
  (let [itype (:type item)
        role (:role item)]
    (when (or (= itype "message")
              (and (nil? itype) (= role "assistant")))
      (extract-content-text (:content item)))))

(defn- extract-output-text [parsed-body]
  (let [output (:output parsed-body)
        msg-texts (when (sequential? output)
                    (keep extract-message-item-text output))]
    (cond
      (seq msg-texts) (apply str msg-texts)
      (string? (:output_text parsed-body)) (:output_text parsed-body)
      (sequential? (:choices parsed-body))
      (extract-content-text (get-in parsed-body [:choices 0 :message :content]))
      :else nil)))

(defn- extract-tokens [parsed-body]
  (let [usage (when (map? parsed-body) (:usage parsed-body))]
    (if (map? usage)
      (let [total (or (:total_tokens usage)
                      (when (or (number? (:input_tokens usage))
                                (number? (:output_tokens usage)))
                        (+ (long (or (:input_tokens usage) 0))
                           (long (or (:output_tokens usage) 0))))
                      (when (or (number? (:prompt_tokens usage))
                                (number? (:completion_tokens usage)))
                        (+ (long (or (:prompt_tokens usage) 0))
                           (long (or (:completion_tokens usage) 0)))))]
        (if (number? total) (long total) 0))
      0)))

(defn- extract-tool-calls [parsed-body]
  (let [output (:output parsed-body)]
    (when (sequential? output)
      (->> output
           (keep (fn [item]
                   (when (and (map? item) (= "function_call" (:type item)))
                     (let [cid (or (:call_id item) (:id item) "")]
                       {:id cid
                        :call-id cid
                        :name (str (or (:name item) ""))
                        :arguments (let [a (:arguments item)]
                                     (cond
                                       (string? a) a
                                       (nil? a) "{}"
                                       :else (encode-json a)))}))))
           vec))))

(defn parse-response
  "Pure function to parse an OpenRouter Responses API HTTP response envelope.
   Handles pre-parsed EDN maps (via `:http-request` auto-parsing) and raw JSON strings,
   plus `hato` exception envelopes (`{:error true ...}`).
   Returns `{:response <string> :tokens <long>}` (with optional `:tool-calls` vector)
   or `{:error true :reason <string> :backoff-ms <long>}`."
  [response-map]
  (cond
    (not (map? response-map))
    {:error true
     :reason "OpenRouter response missing or malformed"
     :backoff-ms 1000}

    (and (map? (:response response-map))
         (not (contains? response-map :status))
         (not (contains? response-map :error)))
    (parse-response (:response response-map))

    :else
    (let [status (or (:status response-map) (if (:error response-map) 500 200))
          parsed-body (parse-body-safe (:body response-map))
          embedded-error? (and (map? parsed-body) (some? (:error parsed-body)))
          failed-status? (and (map? parsed-body) (= "failed" (:status parsed-body)))]
      (cond
        (or (:error response-map) (< status 200) (>= status 300) embedded-error? failed-status?)
        (let [reason (extract-error-reason status response-map parsed-body)]
          {:error true
           :reason reason
           :backoff-ms (if (rate-limited? status parsed-body reason) 60000 1000)})

        (map? parsed-body)
        (let [text (extract-output-text parsed-body)
              tool-calls (extract-tool-calls parsed-body)
              tokens (extract-tokens parsed-body)]
          (cond
            (seq tool-calls)
            {:response (or text "")
             :tool-calls tool-calls
             :tokens tokens}

            (some? text)
            {:response text
             :tokens tokens}

            :else
            {:error true
             :reason (if (= "incomplete" (:status parsed-body))
                       "OpenRouter response incomplete without output text"
                       "Invalid OpenRouter response format")
             :backoff-ms 1000}))

        :else
        {:error true
         :reason "Invalid OpenRouter response format"
         :backoff-ms 1000}))))

(def ^:private retryable-statuses
  #{408 429 500 502 503 504})

(def ^:private fatal-statuses
  #{400 401 403 404 422})

(defn- parse-numeric-code [code]
  (cond
    (number? code) (long code)
    (string? code) (let [trimmed (str/trim code)]
                     (when (re-matches #"\d+" trimmed)
                       #?(:clj (Long/parseLong trimmed)
                          :cljs (js/parseInt trimmed 10))))
    :else nil))

(defn retryable-failure?
  "Returns true when `failure` represents a transient OpenRouter/network condition
   eligible for bounded retry (408, 429, 5xx, upstream rate-limit, timeout, or transient transport error).
   Deterministic client/TLS/DNS/URL errors (400, 401, 403, 404, 422, UnknownHost, SSL, PKIX, MalformedURL) never retry."
  [failure]
  (if-not (map? failure)
    false
    (let [status (:status failure)
          parsed-body (parse-body-safe (:body failure))
          nested-err (when (map? parsed-body) (:error parsed-body))
          nested-code (parse-numeric-code (when (map? nested-err) (:code nested-err)))
          reason (str (or (:reason failure) ""))]
      (cond
        (contains? fatal-statuses status) false
        (contains? fatal-statuses nested-code) false
        (contains? retryable-statuses status) true
        (contains? retryable-statuses nested-code) true
        (true? (:timed-out? failure)) true
        (rate-limited? status parsed-body reason) true
        (boolean (re-find #"(?i)unknown.?host|unresolved|ssl|tls|pkix|certificate|malformed.?url|illegal.?argument"
                          reason)) false
        (boolean (re-find #"(?i)timeout|timed out|reset|refused|eof|broken pipe|connect|overloaded|capacity|temporarily|unavailable"
                          reason)) true
        :else false))))

(defn- parse-retry-after-ms [headers]
  (when (map? headers)
    (when-let [ra (or (get headers "retry-after")
                      (get headers "Retry-After")
                      (:retry-after headers))]
      (let [trimmed (str/trim (str ra))]
        (when (re-matches #"\d+" trimmed)
          (* 1000 #?(:clj (Long/parseLong trimmed)
                     :cljs (js/parseInt trimmed 10))))))))

(defn- compute-retry-delay-ms [policy attempt failure]
  (let [{:keys [base-backoff-ms max-backoff-ms]} policy
        shift (min 16 (max 0 (long attempt)))
        exp-delay (* base-backoff-ms (bit-shift-left 1 shift))
        ra-ms (or (parse-retry-after-ms (:headers failure)) 0)]
    (min max-backoff-ms (max exp-delay ra-ms))))

(defn plan-retry
  "Pure Sans-IO bounded retry planner.
   Given `policy`, zero-indexed `attempt`, and `failure` map:
   - If `(and (< attempt max-retries) (retryable-failure? failure))`, returns
     `{:retry? true :next-attempt (inc attempt) :delay-ms <long> :reason <string>}`.
   - Otherwise fails closed with
     `{:retry? false :exhausted? <bool> :attempts-used (inc attempt) :parsed <error-map>}`."
  [policy attempt failure]
  (let [norm-policy (normalize-retry-policy policy)
        att (max 0 (long (or attempt 0)))
        retryable? (retryable-failure? failure)
        parsed-err (let [p (parse-response failure)]
                     (if (:error p)
                       p
                       {:error true
                        :reason (or (:reason failure) "OpenRouter request failed")
                        :backoff-ms 1000}))]
    (if (and retryable? (< att (:max-retries norm-policy)))
      {:retry? true
       :next-attempt (inc att)
       :delay-ms (compute-retry-delay-ms norm-policy att failure)
       :reason (:reason parsed-err)}
      {:retry? false
       :exhausted? (boolean retryable?)
       :attempts-used (inc att)
       :parsed parsed-err})))
