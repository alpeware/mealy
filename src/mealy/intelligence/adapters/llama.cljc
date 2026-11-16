(ns mealy.intelligence.adapters.llama
  "Llama Adapter for Mealy Intelligence.
   Implements a non-blocking Provider Actor that interfaces with a local Llama instance
   (e.g., via the local Ollama REST API)."
  #?(:clj (:require [cheshire.core :as json])))

(defn- encode-json [m]
  #?(:clj (json/generate-string m)
     :cljs (.stringify js/JSON (clj->js m))))

(defn- decode-json [s]
  #?(:clj (json/parse-string s true)
     :cljs (js->clj (.parse js/JSON s) :keywordize-keys true)))

(defn build-request
  "Pure function to build the hato request map."
  [url _model messages]
  {:url (str url "/v1/chat/completions")
   :method :post
   :headers {"Content-Type" "application/json"}
   :body (encode-json
          {:messages messages
           :max_tokens 262144
           :stop ["<|im_end|>" "<|endoftext|>" "<|end_of_turn|>"]
           :stream false})})

(defn parse-response
  "Pure function to parse the HTTP response map from Ollama.
   Expects :body to be an already-parsed EDN map (auto-parsed by the
   :http-request executor). Falls back to JSON parsing if body is a string."
  [{:keys [body] :as response-map}]
  (let [status (or (:status response-map) 500)
        parsed-body (if (string? body)
                      (try (decode-json body) (catch #?(:clj Exception :cljs :default) _ body))
                      body)]
    (if (and (>= status 200) (< status 300))
      (let [response-text (-> parsed-body :choices first :message :content)
            token-count (-> parsed-body :usage :total_tokens)]
        {:response response-text
         :tokens (or token-count 0)})
      (let [error-msg (if (map? parsed-body)
                        (or (:error parsed-body) (str "HTTP Error: " status))
                        (str "HTTP Error: " status))]
        {:error true
         :reason error-msg
         :backoff-ms 1000}))))
