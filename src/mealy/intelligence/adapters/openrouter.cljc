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
  "Canonical default free-tier OpenRouter model from the free-models collection."
  "baidu/ernie-5.5-flash-preview:free")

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

(defn- format-input [messages]
  (cond
    (string? messages) messages
    (sequential? messages) (mapv (fn [m]
                                   {:role (str (or (:role m) "user"))
                                    :content (str (or (:content m) ""))})
                                 messages)
    (nil? messages) ""
    :else (str messages)))

(defn build-request
  "Pure function to build an HTTP request descriptor map for the OpenRouter Responses API.
   Supports `(build-request api-key model messages)` and `(build-request api-key model messages opts)`
   where `opts` may include `:url`, `:referer`, `:title`, `:instructions`, and `:max-output-tokens`."
  ([api-key model messages]
   (build-request api-key model messages nil))
  ([api-key model messages opts]
   (let [{:keys [url referer title instructions max-output-tokens]} opts
         payload (cond-> {:model (resolve-model model)
                          :input (format-input messages)}
                   (and (string? instructions) (not (str/blank? instructions)))
                   (assoc :instructions instructions)

                   (number? max-output-tokens)
                   (assoc :max_output_tokens (long max-output-tokens)))
         headers (cond-> {"Authorization" (str "Bearer " (or api-key ""))
                          "Content-Type" "application/json"}
                   (and (string? referer) (not (str/blank? referer)))
                   (assoc "HTTP-Referer" referer)

                   (and (string? title) (not (str/blank? title)))
                   (assoc "X-Title" title))]
     {:method :post
      :url (resolve-url url)
      :headers headers
      :body (encode-json payload)})))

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

(defn- extract-message-item-text [item]
  (let [itype (:type item)
        role (:role item)]
    (when (or (= itype "message")
              (and (nil? itype) (= role "assistant")))
      (let [content (:content item)]
        (cond
          (string? content) content
          (sequential? content) (let [parts (keep extract-content-part-text content)]
                                  (when (seq parts)
                                    (apply str parts)))
          :else nil)))))

(defn- extract-output-text [parsed-body]
  (let [output (:output parsed-body)
        msg-texts (when (sequential? output)
                    (keep extract-message-item-text output))]
    (cond
      (seq msg-texts) (apply str msg-texts)
      (string? (:output_text parsed-body)) (:output_text parsed-body)
      (sequential? (:choices parsed-body))
      (get-in parsed-body [:choices 0 :message :content])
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

(defn parse-response
  "Pure function to parse an OpenRouter Responses API HTTP response envelope.
   Handles pre-parsed EDN maps (via `:http-request` auto-parsing) and raw JSON strings,
   plus `hato` exception envelopes (`{:error true ...}`).
   Returns `{:response <string> :tokens <long>}` or `{:error true :reason <string> :backoff-ms <long>}`."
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
        (if-let [text (extract-output-text parsed-body)]
          {:response text
           :tokens (extract-tokens parsed-body)}
          {:error true
           :reason (if (= "incomplete" (:status parsed-body))
                     "OpenRouter response incomplete without output text"
                     "Invalid OpenRouter response format")
           :backoff-ms 1000})

        :else
        {:error true
         :reason "Invalid OpenRouter response format"
         :backoff-ms 1000}))))
