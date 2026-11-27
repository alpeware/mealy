(ns mealy.agent.core
  "Autonomous software architecture agent loop, SCI Clojure tool calling,
   prompt synthesis, thinking trace extraction, and semantic early stopping.
   100% cross-platform .cljc (JVM, Node.js, Browser)."
  (:require #?(:clj [clojure.java.io :as io])
            [clojure.string :as str]
            [mealy.graph.cas :as cas]
            [sci.core :as sci]))

(defn- nano-time []
  #?(:clj (System/nanoTime)
     :cljs (* 1e6 (if (and (exists? js/performance) (.-now js/performance))
                    (.now js/performance)
                    (.now js/Date)))))

(defn- regex-escape
  [s]
  (str/replace (str s) #"[.*+?^${}()|\[\]\\]" "\\\\$0"))

;; =============================================================================
;; 1. Default Prompts & Options
;; =============================================================================

(def DEFAULT-TOOL-DECLARATION
  "Default Gemma 4 native tool declaration for eval_clojure."
  "<|tool>declaration:eval_clojure{description:<|\"|>Execute Clojure code in the SCI Clojure sandbox and return the evaluation result. Code must be valid Clojure s-expressions.<|\"|>,parameters:{properties:{code:{description:<|\"|>The Clojure code to evaluate.<|\"|>,type:<|\"|>string<|\"|>}},required:[<|\"|>code<|\"|>],type:<|\"|>object<|\"|>}}<tool|>")

(def DEFAULT-SYSTEM-PROMPT
  "Default system prompt for native tool calling."
  "You are a Clojure assistant with access to the eval_clojure tool.
Call eval_clojure to execute or test Clojure code. Once you have the result, provide your final response to the user in plain text without further tool calls.
Syntax rules: use square brackets for bindings and parameters: [x], [k v], vectors: [1 2 3], and (range start end).")

(def DEFAULT-SYSTEM-PROMPT-XML
  "Default system prompt for XML-tagged Clojure code execution."
  "You are a Clojure assistant with access to an interactive Clojure REPL sandbox.
To evaluate or test Clojure code, output your code wrapped in <clojure>...</clojure> tags:
<clojure>
(defn my-fn [x]
  (* x 2))
</clojure>
Execution results will be returned in <clojure_result>...</clojure_result>.
Once you have the result, provide your final response to the user in plain text without further code tags.
Syntax rules: use square brackets for bindings and parameters: [x], [k v], vectors: [1 2 3], and (range start end).")

(def DEFAULT-SYSTEM-PROMPT-FENCED
  "Default system prompt for markdown-fenced Clojure code execution."
  "You are a Clojure assistant with access to an interactive Clojure REPL sandbox.
To evaluate or test Clojure code, output your code wrapped in a ```clojure ... ``` markdown fence:
```clojure
(defn my-fn [x]
  (* x 2))
```
Execution results will be returned in ```clojure_result ... ```.
Once you have the result, provide your final response to the user in plain text without further code tags.
Syntax rules: use square brackets for bindings and parameters: [x], [k v], vectors: [1 2 3], and (range start end).")

(def DEFAULT-AGENT-OPTS
  "Default configuration options for the multi-turn coding agent."
  {:prompt "Write a Clojure function returning the first 10 integers."
   :model ".models/gemma-4-E2B-it"
   :system DEFAULT-SYSTEM-PROMPT
   :tool-declaration DEFAULT-TOOL-DECLARATION
   :tool-syntax :native
   :decode :host
   :max-new-tokens 512
   :max-seq-len 1024
   :max-turns 5
   :max-consecutive-errors 3
   :sandbox :agent
   :temperature 0.0
   :top-k 10
   :repetition-penalty 1.0
   :method nil
   :backend :uop-rocm
   :precision :bf16
   :thinking false
   :out "scratch/output_agent_loop.txt"
   :profile-out "scratch/gemma4_agent_profile.edn"
   :chrome-trace-out "scratch/gemma4_agent_chrome_trace.json"
   :quiet false})

;; =============================================================================
;; 2. Reader-Based S-Expression & Code Parsing
;; =============================================================================

(def ^:private default-reader-ctx (sci/init {}))

(defn try-parse-sci-reader
  "Attempts to parse the first form from string `s` using SCI's reader.
   Returns the string form if complete, or nil if incomplete or malformed."
  [s]
  (try
    (second (sci/parse-next+string default-reader-ctx (sci/source-reader s)))
    (catch #?(:clj Throwable :cljs :default) _ nil)))

(defn extract-balanced-sexpr
  "Finds the first balanced s-expression string starting with `(` in text using SCI's reader."
  [text]
  (when (string? text)
    (loop [offset 0]
      (let [start (str/index-of text "(" offset)]
        (when (and start (>= start 0))
          (let [candidate (subs text start)]
            (if-let [parsed (try-parse-sci-reader candidate)]
              parsed
              (if (re-find #"^\((?:defn|defn-|defmacro|def)\b" candidate)
                nil
                (recur (inc start))))))))))

(defn- unescape-json-string
  "Unescapes standard JSON string escape sequences."
  [s]
  (if (string? s)
    (-> s
        (str/replace #"\\\"" "\"")
        (str/replace #"\\n" "\n")
        (str/replace #"\\t" "\t")
        (str/replace #"\\\\" "\\"))
    s))

(defn parse-tool-call-code
  "Extracts the Clojure code string from a Gemma 4 tool call argument block."
  [args-str]
  (let [trimmed (str/trim (or args-str ""))
        unbraced (-> trimmed
                     (str/replace #"^\{" "")
                     (str/replace #"\}$" "")
                     str/trim)]
    (cond
      ;; 1. Gemma 4 native string delimiter
      (re-find #"[\s\S]*code\s*[:=]+\s*<\|\"\|>([\s\S]*?)(?:<\|\"\|>|$)" unbraced)
      (second (re-find #"[\s\S]*code\s*[:=]+\s*<\|\"\|>([\s\S]*?)(?:<\|\"\|>|$)" unbraced))

      ;; 2. Standard JSON quotes with escaped string support
      (re-find #"code\s*[:=]+\s*\"([^\"\\]*(?:\\.[^\"\\]*)*)\"" unbraced)
      (unescape-json-string (second (re-find #"code\s*[:=]+\s*\"([^\"\\]*(?:\\.[^\"\\]*)*)\"" unbraced)))

      ;; 3. Single quotes
      (re-find #"code\s*[:=]+\s*\'([^\']*)\'" unbraced)
      (second (re-find #"code\s*[:=]+\s*\'([^\']*)\'" unbraced))

      ;; 4. code: or code:= followed by an s-expression or raw code
      (re-find #"code\s*[:=]+" unbraced)
      (let [[_ after-code] (re-find #"code\s*[:=]+\s*([\s\S]*)" unbraced)]
        (when after-code
          (let [code-segment (first (str/split after-code #",\s*[a-zA-Z_][a-zA-Z0-9_-]*\s*:" 2))
                clean-after (-> (or code-segment after-code)
                                (str/replace #"(?:<\|\"\|>|\"|\'|[,\}\s])+$" "")
                                str/trim)
                balanced (try (extract-balanced-sexpr after-code) (catch #?(:clj Throwable :cljs :default) _ nil))]
            (or (when (and (seq clean-after) (str/starts-with? clean-after "("))
                  clean-after)
                (when (seq balanced) balanced)
                (when (seq clean-after) clean-after)))))

      ;; 5. Any bare s-expression or raw code within the tool call argument block
      :else
      (let [code-segment (first (str/split unbraced #",\s*[a-zA-Z_][a-zA-Z0-9_-]*\s*:" 2))
            clean-unbraced (-> (or code-segment unbraced)
                               (str/replace #"(?:<\|\"\|>|\"|\'|[,\}\s])+$" "")
                               str/trim)
            balanced (try (extract-balanced-sexpr unbraced) (catch #?(:clj Throwable :cljs :default) _ nil))]
        (or (when (and (seq clean-unbraced) (str/starts-with? clean-unbraced "("))
              clean-unbraced)
            (when (seq balanced) balanced))))))

;; =============================================================================
;; 3. Thought & Reasoning Trace Extraction
;; =============================================================================

(def ^:private THOUGHT-TAG-PAIRS
  [["<|channel>thought" "<channel|>"]
   ["<|thought|>" "<thought|>"]
   ["<thought>" "</thought>"]
   ["<think>" "</think>"]])

(defn inside-unclosed-thought?
  "Returns true if `text` contains an active unclosed thought channel or block."
  [text]
  (when (string? text)
    (loop [pairs THOUGHT-TAG-PAIRS]
      (if (empty? pairs)
        false
        (let [[open-tag close-tag] (first pairs)
              last-open (str/last-index-of text open-tag)]
          (if (and last-open (>= last-open 0))
            (let [last-close (str/last-index-of text close-tag)]
              (if (or (nil? last-close) (< last-close 0) (< last-close last-open))
                true
                (recur (rest pairs))))
            (recur (rest pairs))))))))

(defn extract-thinking-trace
  "Extracts reasoning thoughts from model output text."
  [text]
  (when (string? text)
    (let [patterns [#"<\|channel>thought\s*([\s\S]*?)(?:<channel\|>|$)"
                    #"<\|thought\|>\s*([\s\S]*?)(?:<thought\|>|$)"
                    #"<thought>\s*([\s\S]*?)(?:</thought>|$)"
                    #"<think>\s*([\s\S]*?)(?:</think>|$)"]
          matches (mapcat (fn [pat]
                            (mapv second (re-seq pat text)))
                          patterns)
          cleaned (mapv str/trim (filter #(seq (str/trim %)) matches))]
      (when (seq cleaned)
        (str/join "\n\n" cleaned)))))

(defn strip-thinking-trace
  "Removes thinking and reasoning blocks from text to isolate final response or tool calls."
  [text]
  (if (string? text)
    (let [patterns [#"<\|channel>thought\s*[\s\S]*?(?:<channel\|>|$)"
                    #"<\|thought\|>\s*[\s\S]*?(?:<thought\|>|$)"
                    #"<thought>\s*[\s\S]*?(?:</thought>|$)"
                    #"<think>\s*[\s\S]*?(?:</think>|$)"]]
      (str/trim (reduce (fn [acc pat] (str/replace acc pat "")) text patterns)))
    text))

(defn extract-tool-call
  "Extracts the tool call from text if present.
   Supports :native Gemma 4 syntax, :xml syntax, and :fenced syntax."
  ([text]
   (extract-tool-call text :native))
  ([text tool-syntax]
   (let [clean (strip-thinking-trace (or text ""))
         syntax (keyword (or tool-syntax :native))]
     (case syntax
       :xml
       (when-let [[raw code] (re-find #"<(?:clojure|clj)>\s*([\s\S]*?)\s*(?:</(?:clojure|clj)>|$)" clean)]
         (let [trimmed-code (str/trim (or code ""))]
           (when (seq trimmed-code)
             {:name "eval_clojure"
              :code trimmed-code
              :raw (if (or (str/ends-with? (str/trim raw) "</clojure>")
                           (str/ends-with? (str/trim raw) "</clj>"))
                     (str/trim raw)
                     (str "<clojure>\n" trimmed-code "\n</clojure>"))})))

       :fenced
       (when-let [[raw code] (or (re-find #"```(?:clojure|clj)(?!_)\s*\n?([\s\S]*?)(?:```|$)" clean)
                                 (re-find #"```\s*\n([\s\S]*?)\n```" clean))]
         (let [trimmed-code (str/trim (or code ""))]
           (when (seq trimmed-code)
             {:name "eval_clojure"
              :code trimmed-code
              :raw (if (str/ends-with? (str/trim raw) "```")
                     (str/trim raw)
                     (str "```clojure\n" trimmed-code "\n```"))})))

       ;; default :native
       (when-let [[raw fn-name args] (re-find #"<\|tool_call>(?:call:)?(\w+)?\s*([\s\S]*?)(?:<tool_call\|>|$)" clean)]
         (when-let [code (parse-tool-call-code args)]
           {:name (if (seq fn-name) fn-name "eval_clojure")
            :code (str/trim code)
            :raw (if (str/ends-with? raw "<tool_call|>")
                   raw
                   (str raw "<tool_call|>"))}))))))

(defn sanitize-history-model-content
  "Sanitizes model output before recording into conversation history."
  [tool-call final-response model-reply]
  (cond
    tool-call
    (let [thinking (extract-thinking-trace model-reply)]
      (if (seq thinking)
        (str "<|channel>thought\n" (str/trim thinking) "\n<channel|>" (:raw tool-call))
        (:raw tool-call)))

    (and (string? final-response) (seq (str/trim final-response)))
    (str/trim final-response)

    :else
    "[Incomplete generation: token limit reached without tool call]"))

(defn- format-tool-response-value
  [v]
  (cond
    (nil? v)
    "<|\"|><|\"|>"

    (or (number? v) (boolean? v))
    (str v)

    (keyword? v)
    (str "<|\"|>" (name v) "<|\"|>")

    :else
    (str "<|\"|>" (str/trim (str v)) "<|\"|>")))

(defn format-tool-response
  "Formats the tool execution result as a tool response observation."
  ([res]
   (format-tool-response "eval_clojure" res :native))
  ([tool-name res]
   (if (keyword? res)
     (format-tool-response "eval_clojure" tool-name res)
     (format-tool-response tool-name res :native)))
  ([tool-name res tool-syntax]
   (let [syntax (keyword (or tool-syntax :native))]
     (if (or (= syntax :xml) (= syntax :fenced))
       (let [content (cond
                       (string? res) (str/trim res)
                       (map? res) (let [out (str/trim (or (:output res) ""))
                                        already-has-summary? (or (str/includes? out "Public tests:")
                                                                 (str/includes? out "Failing tests:"))
                                        failures (when (and (not already-has-summary?) (:failures res))
                                                   (str "Failures: " (str/trim (str (:failures res)))))
                                        nudge (when (and (not already-has-summary?) (:nudge res))
                                                (str/trim (str (:nudge res))))
                                        directive (when (or (= (:status res) :failed)
                                                            (= (:status res) :error)
                                                            (seq failures))
                                                    (if (= syntax :fenced)
                                                      "Please inspect the test results and provide your revised implementation in ```clojure ... ```."
                                                      "Please inspect the test results and provide your revised implementation in <clojure>...</clojure>."))
                                        pieces (filter seq [out failures nudge directive])]
                                    (if (seq pieces)
                                      (str/join "\n\n" pieces)
                                      (pr-str (dissoc res :early-exit?))))
                       :else (str/trim (str res)))]
         (if (= syntax :fenced)
           (str "```clojure_result\n" content "\n```")
           (str "<clojure_result>\n" content "\n</clojure_result>")))
       (let [t-name (if (seq tool-name) tool-name "eval_clojure")]
         (cond
           (string? res)
           (str "<|tool_response>response:" t-name "{output:<|\"|>" (str/trim res) "<|\"|>}<tool_response|>")

           (map? res)
           (let [priority-keys [:status :failures :nudge :tests_passed :tests_total :output :system_note]
                 all-keys (distinct (concat (filter #(contains? res %) priority-keys)
                                            (sort (keys (apply dissoc res (conj priority-keys :early-exit?))))))
                 entries (keep (fn [k]
                                 (when-let [v (get res k)]
                                   (when (not (and (string? v) (str/blank? v)))
                                     (str (name k) ":" (format-tool-response-value v)))))
                               all-keys)
                 body (if (seq entries)
                        (str/join "," entries)
                        (str "output:" (format-tool-response-value (or (:output res) ""))))]
             (str "<|tool_response>response:" t-name "{" body "}<tool_response|>"))

           :else
           (str "<|tool_response>response:" t-name "{output:<|\"|>" (str/trim (str res)) "<|\"|>}<tool_response|>")))))))

(defn extract-clojure-code-blocks
  "Extracts all code block strings, XML tags, Gemma 4 tool_call tags, or raw S-expressions from text."
  [text]
  (let [extract-raw (fn [s allow-loose?]
                      (let [tagged-matches (mapv str/trim (filter #(seq (str/trim %)) (mapv second (re-seq #"```(?:clojure|clj)(?!_)\s*\n?([\s\S]*?)(?:```|$)" s))))
                            bare-matches (when (empty? tagged-matches)
                                           (mapv str/trim (filter #(seq (str/trim %)) (mapv second (re-seq #"```\s*\n([\s\S]*?)\n```" s)))))
                            raw-matches (vec (concat tagged-matches bare-matches))
                            cleaned-blocks (mapv (fn [block]
                                                   (-> block
                                                       (str/replace #"^```[a-z]*>?" "")
                                                       (str/replace #"```$" "")
                                                       str/trim))
                                                 raw-matches)
                            xml-pattern #"<(?:clojure|clj)>\s*\n?([\s\S]*?)\s*(?:</(?:clojure|clj)>|$)"
                            xml-matches (mapv str/trim (filter #(seq (str/trim %)) (mapv second (re-seq xml-pattern s))))
                            tool-call-pattern #"<\|tool_call>call:(\w+)([\s\S]*?)(?:<tool_call\|>|$)"
                            tool-call-matches (mapv (fn [[_ fn-name args]]
                                                      (let [clean-args (str/trim (str/replace args #"^\{|\}$" ""))]
                                                        (if (seq clean-args)
                                                          (str "(" fn-name " " clean-args ")")
                                                          (str "(" fn-name ")"))))
                                                    (re-seq tool-call-pattern s))]
                        (cond
                          (seq cleaned-blocks) (vec cleaned-blocks)
                          (seq xml-matches) (vec xml-matches)
                          (seq tool-call-matches) (vec tool-call-matches)
                          allow-loose?
                          (let [raw-fn-pattern #"\((?:defn|def|range|take|filter|map|reduce|\+|\-|\*|/|list-files|slurp|system-info|println)\b[^\)]*\)"
                                raw-matches (mapv str/trim (re-seq raw-fn-pattern s))]
                            (cond
                              (seq raw-matches) (vec raw-matches)
                              :else (if-let [sexpr (extract-balanced-sexpr s)]
                                      (let [trimmed (str/trim sexpr)]
                                        (if (and (> (count trimmed) 3) (re-find #"^\([a-zA-Z\+\-\*/0-9]" trimmed))
                                          [trimmed]
                                          []))
                                      [])))
                          :else [])))
        stripped (strip-thinking-trace text)
        stripped-blocks (extract-raw stripped true)]
    (if (seq stripped-blocks)
      stripped-blocks
      (extract-raw text false))))

;; =============================================================================
;; 4. Semantic Early Stopping
;; =============================================================================

(defn- contains-target-definition?
  [code-str target-fn]
  (if-not target-fn
    true
    (let [target-name (name target-fn)]
      (boolean (re-find (re-pattern (str "\\((?:defn|defn-|defmacro|def)\\s+"
                                         (regex-escape target-name)
                                         "(?![\\w\\-\\?\\!\\*\\+\\/])"))
                        (or code-str ""))))))

(defn semantic-stop?
  "Evaluates whether text satisfies semantic early stopping conditions."
  ([text]
   (semantic-stop? text nil))
  ([text opts]
   (when (string? text)
     (if (inside-unclosed-thought? text)
       false
       (let [body (strip-thinking-trace text)
             target-fn (:target-fn opts)
             tool-syntax (keyword (or (:tool-syntax opts) :native))]
         (cond
           (and (= tool-syntax :xml)
                (boolean (re-find #"<(?:clojure|clj)>[\s\S]*?</(?:clojure|clj)>" body)))
           true

           (and (= tool-syntax :fenced)
                (boolean (or (re-find #"```(?:clojure|clj)(?!_)\s*\n?\s*(\S[\s\S]*?)\s*```" body)
                             (re-find #"```\s*\n\s*(\S[\s\S]*?)\s*```" body))))
           true

           (boolean (re-find #"<\|tool_call>(?:call:)?\w*?\s*\{[\s\S]*?\}<tool_call\|>" body))
           true

           (when-let [[_ code-content] (or (re-find #"```(?:clojure|clj)(?!_)\s*\n([\s\S]*?)\n```" body)
                                           (re-find #"```\s*\n([\s\S]*?)\n```" body))]
             (if target-fn
               (contains-target-definition? code-content target-fn)
               (some? (try-parse-sci-reader (str/trim code-content)))))
           true

           (when-let [sexpr (extract-balanced-sexpr body)]
             (let [trimmed (str/trim sexpr)]
               (and (re-find #"^\((?:defn|defn-|defmacro|def)\b" trimmed)
                    (if target-fn
                      (contains-target-definition? trimmed target-fn)
                      true))))
           true

           :else false))))))

;; =============================================================================
;; 5. Prompt Formatting & CliffCompaction History Compaction
;; =============================================================================

(defn sha256-str
  "Computes lowercase hexadecimal SHA-256 hash string of s."
  [s]
  (cas/sha256-str (or s "")))

(defn conversation-hash-chain
  "Computes a cumulative SHA-256 hash vector across conversation turns."
  [history]
  (reduce
   (fn [acc {:keys [role content]}]
     (let [prev-hash (or (last acc) "0000000000000000000000000000000000000000000000000000000000000000")
           payload (str prev-hash ":" (name (or role :unknown)) ":" (or content ""))
           h (sha256-str payload)]
       (conj acc h)))
   []
   history))

(defn compact-agent-history
  "Applies CliffCompaction to conversation history to stabilize prefix and prune bulky intermediate tool outputs."
  ([history]
   (compact-agent-history history nil))
  ([history opts]
   (let [head-count (long (get opts :head-turns 2))
         recent-count (long (get opts :recent-turns 3))
         max-chars (long (get opts :tool-result-max-chars 500))
         n (count history)]
     (if (<= n (+ head-count recent-count))
       (vec history)
       (let [tail-start (- n recent-count)]
         (mapv
          (fn [idx turn]
            (if (or (< idx head-count) (>= idx tail-start))
              turn
              (if (and (= (:role turn) :tool)
                       (> (count (or (:content turn) "")) max-chars))
                (let [orig-str (or (:content turn) "")
                      h-prefix (subs (sha256-str orig-str) 0 8)
                      truncated-content (str "[output truncated: " h-prefix " | " (count orig-str) " chars]")]
                  (assoc turn :content truncated-content))
                turn)))
          (range n)
          history))))))

(defn common-prefix-len
  "Returns the number of leading items shared by sequences xs and ys."
  [xs ys]
  (let [n (min (count xs) (count ys))]
    (loop [i 0]
      (if (and (< i n) (= (nth xs i) (nth ys i)))
        (recur (inc i))
        i))))

(defn format-agent-chat-prompt
  "Formats conversation history into Gemma 4 Turn syntax."
  ([system-prompt history]
   (format-agent-chat-prompt system-prompt history 8 false nil :native))
  ([system-prompt history opts-or-max-turns]
   (cond
     (map? opts-or-max-turns)
     (format-agent-chat-prompt system-prompt history
                               (long (get opts-or-max-turns :max-recent-turns 8))
                               (boolean (or (:thinking opts-or-max-turns) (:thinking? opts-or-max-turns)))
                               (get opts-or-max-turns :tool-declaration)
                               (keyword (or (:tool-syntax opts-or-max-turns) :native)))

     (boolean? opts-or-max-turns)
     (format-agent-chat-prompt system-prompt history 8 opts-or-max-turns nil :native)

     :else
     (format-agent-chat-prompt system-prompt history (long opts-or-max-turns) false nil :native)))
  ([system-prompt history max-recent-turns thinking?]
   (format-agent-chat-prompt system-prompt history max-recent-turns thinking? nil :native))
  ([system-prompt history max-recent-turns thinking? tool-declaration]
   (format-agent-chat-prompt system-prompt history max-recent-turns thinking? tool-declaration :native))
  ([system-prompt history max-recent-turns thinking? tool-declaration tool-syntax]
   (let [syntax (keyword (or tool-syntax :native))
         history-vec (vec history)
         max-turns (long (or max-recent-turns 8))
         trimmed (if (<= (count history-vec) (inc max-turns))
                   history-vec
                   (let [initial (first history-vec)
                         tail-candidates (take-last max-turns (rest history-vec))
                         clean-tail (if (= (:role (first tail-candidates)) :user)
                                      (vec (rest tail-candidates))
                                      (vec tail-candidates))]
                     (into [initial] clean-tail)))
         has-system? (boolean (seq system-prompt))
         clean-system (when has-system? (str/trim system-prompt))
         tool-decl-str (when (and (seq tool-declaration) (not= syntax :xml) (not= syntax :fenced))
                         (str (str/trim tool-declaration)))
         already-has-think? (and has-system? (str/includes? clean-system "<|think|>"))
         thinking-needed? (and thinking? (not already-has-think?))
         base-system (cond
                       (and has-system? thinking-needed?)
                       (str "<|think|>\n" clean-system)

                       has-system?
                       clean-system

                       thinking-needed?
                       "<|think|>"

                       :else nil)
         system-content (cond
                          (and base-system (seq tool-decl-str))
                          (str base-system "\n" tool-decl-str)

                          base-system
                          base-system

                          (seq tool-decl-str)
                          tool-decl-str

                          :else nil)
         system-turn (when system-content
                       (str "<|turn>system\n" system-content "<turn|>\n"))
         last-role (:role (last trimmed))
         turns-str (loop [idx 0
                          acc []]
                     (if (>= idx (count trimmed))
                       (str/join "" acc)
                       (let [{:keys [role content]} (nth trimmed idx)
                             prev-role (when (pos? idx) (:role (nth trimmed (dec idx))))
                             next-role (when (< (inc idx) (count trimmed))
                                         (:role (nth trimmed (inc idx))))
                             clean-content (if (= role :model)
                                             (let [stripped (strip-thinking-trace (or content ""))]
                                               (if (seq (str/trim stripped))
                                                 (str/trim stripped)
                                                 "[Incomplete generation]"))
                                             (str/trim (or content "")))]
                         (cond
                           (= role :user)
                           (recur (inc idx) (conj acc (str "<|turn>user\n" clean-content "<turn|>\n")))

                           (= role :model)
                           (if (or (= syntax :xml) (= syntax :fenced))
                             (recur (inc idx) (conj acc (str "<|turn>model\n" clean-content "<turn|>\n")))
                             (let [prefix (if (= prev-role :tool) "" "<|turn>model\n")
                                   suffix (if (= next-role :tool) "" "<turn|>\n")]
                               (recur (inc idx) (conj acc (str prefix clean-content suffix)))))

                           (= role :tool)
                           (if (or (= syntax :xml) (= syntax :fenced))
                             (recur (inc idx) (conj acc (str "<|turn>user\n" clean-content "<turn|>\n")))
                             (recur (inc idx) (conj acc clean-content)))

                           :else
                           (recur (inc idx) (conj acc (str "<|turn>" (name role) "\n" clean-content "<turn|>\n")))))))
         model-prefix (if (and (= last-role :tool) (not= syntax :xml) (not= syntax :fenced))
                        ""
                        "<|turn>model\n")]
     (str "<bos>" system-turn turns-str model-prefix))))

;; =============================================================================
;; 6. SCI Evaluation Sandboxes
;; =============================================================================

(defn create-benchmark-sci-ctx
  "Creates a hermetic, deterministic SCI sandbox context for benchmarking and grading."
  []
  (sci/init
   {:classes #?(:clj {'Math Math
                      'Character Character
                      'Integer Integer
                      'Long Long
                      'Double Double
                      'Float Float
                      'Short Short
                      'Byte Byte
                      'Boolean Boolean
                      'String String}
                :cljs {'Math js/Math})
    :bindings {'println println
               'print print
               'prn prn
               'str str}}))

(defn create-agent-sci-ctx
  "Creates a safe SCI sandbox context for the general coding agent."
  []
  (sci/init
   {:classes #?(:clj {'Math Math
                      'Character Character
                      'Integer Integer
                      'Long Long
                      'Double Double
                      'Float Float
                      'Short Short
                      'Byte Byte
                      'Boolean Boolean
                      'String String}
                :cljs {'Math js/Math})
    :bindings (merge
               {'println println
                'print print
                'prn prn
                'str str}
               #?(:clj
                  {'slurp (fn [f] (try (slurp f) (catch Exception e (str "Error reading file: " (.getMessage e)))))
                   'spit (fn [f c] (try (spit f c) (str "Successfully wrote to " f) (catch Exception e (str "Error writing file: " (.getMessage e)))))
                   'list-files (fn [dir]
                                 (try
                                   (let [d (io/file dir)]
                                     (mapv (fn [^java.io.File f]
                                             {:name (.getName f)
                                              :dir? (.isDirectory f)
                                              :size (.length f)})
                                           (.listFiles d)))
                                   (catch Exception e (str "Error listing files: " (.getMessage e)))))
                   'system-info (fn []
                                  {:os (System/getProperty "os.name")
                                   :arch (System/getProperty "os.arch")
                                   :java (System/getProperty "java.version")
                                   :cpus (.availableProcessors (Runtime/getRuntime))
                                   :free-mem (.freeMemory (Runtime/getRuntime))})}
                  :cljs
                  {'system-info (fn [] {:os "cljs" :arch "wasm-webgpu"})}))}))

(defn eval-tool-code
  "Evaluates `code-str` in the SCI sandbox with an execution timeout guard and returns formatted execution result."
  ([sci-ctx code-str]
   (eval-tool-code sci-ctx code-str 5000))
  ([sci-ctx code-str timeout-ms]
   (let [limit (long (or timeout-ms 5000))]
     #?(:clj
        (try
          (let [clean-code (str/trim code-str)
                out-writer (java.io.StringWriter.)
                eval-fn (fn []
                          (binding [*out* out-writer]
                            (sci/eval-string* sci-ctx clean-code)))
                f (future (try (eval-fn) (catch Throwable t t)))
                res (deref f limit :timeout)]
            (if (= res :timeout)
              (do
                (future-cancel f)
                {:status :error
                 :output (str "Execution Exception: Tool evaluation timed out after " limit " ms (potential infinite loop).")})
              (if (instance? Throwable res)
                (throw res)
                (let [printed (str out-writer)
                      formatted-res (if (seq printed)
                                      (str printed "\n=> " (pr-str res))
                                      (pr-str res))]
                  {:status :success :output formatted-res}))))
          (catch Throwable e
            {:status :error :output (str "Execution Exception: " (.getMessage e) " -- Please output valid Clojure s-expressions.")}))
        :cljs
        (try
          (let [_ limit
                clean-code (str/trim code-str)
                res (sci/eval-string* sci-ctx clean-code)]
            {:status :success :output (pr-str res)})
          (catch :default e
            {:status :error :output (str "Execution Exception: " (ex-message e) " -- Please output valid Clojure s-expressions.")}))))))

;; =============================================================================
;; 7. Telemetry & Autonomous Loop Helpers
;; =============================================================================

(defn print-and-save-telemetry!
  "Prints multi-turn telemetry report and writes summary EDN to `profile-out` on JVM if specified."
  [turn-telemetry loop-start-t quiet? profile-out]
  (let [telemetry-vec @turn-telemetry
        total-loop-ms (/ (- (nano-time) loop-start-t) 1e6)
        total-model-ms (reduce + 0.0 (map #(double (or (:model-ms %) 0.0)) telemetry-vec))
        total-tool-ms (reduce + 0.0 (map #(double (or (:tool-ms %) 0.0)) telemetry-vec))
        total-prompt-tokens (reduce + 0 (map #(long (or (:prompt-tokens %) 0)) telemetry-vec))
        total-new-tokens (reduce + 0 (map #(long (or (:new-tokens %) 0)) telemetry-vec))
        avg-tok-per-sec (if (pos? total-model-ms)
                          (/ (* total-new-tokens 1000.0) total-model-ms)
                          0.0)
        summary {:turns telemetry-vec
                 :total-turns (count telemetry-vec)
                 :total-prompt-tokens total-prompt-tokens
                 :total-new-tokens total-new-tokens
                 :avg-tok-per-sec avg-tok-per-sec
                 :total-model-ms total-model-ms
                 :total-tool-ms total-tool-ms
                 :total-session-ms total-loop-ms}]
    (when-not quiet?
      (println "\n=== Mealy Agent Multi-Turn Telemetry Report ===")
      (println "  Total Turns           :" (:total-turns summary))
      (println "  Total Prompt Tokens   :" (:total-prompt-tokens summary))
      (println "  Total Generated Tokens:" (:total-new-tokens summary)))
    (when (seq profile-out)
      #?(:clj (spit profile-out (pr-str summary))
         :cljs nil))
    summary))

(defn nudge-needed?
  "Determines whether the blind nudge for Turn 2 should be emitted."
  [{:keys [turn max-turns new-tokens opts history consecutive-errors has-candidate?
           nudged? nudge-on-blind-solution? clean-reply tool-code]}]
  (let [nudge-enabled? (if (some? nudge-on-blind-solution?)
                         (boolean nudge-on-blind-solution?)
                         (boolean (get opts :nudge-on-no-tool false)))
        already-nudged? (or (boolean nudged?)
                            (some #(and (= (:role %) :user)
                                        (str/includes? (or (:content %) "") "test your Clojure implementation"))
                                  (or history [])))
        candidate? (or (boolean has-candidate?)
                       (and (string? clean-reply)
                            (or (str/includes? clean-reply "(defn ")
                                (str/includes? clean-reply "(def "))))]
    (and (< (or turn 1) (or max-turns 5))
         (pos? (or new-tokens 10))
         (nil? tool-code)
         nudge-enabled?
         (not already-nudged?)
         (not candidate?)
         (not (some #(= (:role %) :tool) (or history [])))
         (zero? (or consecutive-errors 0)))))
