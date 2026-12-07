(ns mealy.cljs-runner
  (:require [cljs.test :as test :include-macros true]
            [mealy.agent.graph-test]
            [mealy.graph.runtime-test]
            [mealy.intelligence.adapters.openrouter-test]
            [mealy.intelligence.mcp-test]
            [mealy.lab.phase0-scenarios-test]))

(defmethod test/report [::test/default :end-run-tests] [m]
  (let [failed? (or (pos? (long (or (:fail m) 0)))
                    (pos? (long (or (:error m) 0))))]
    (when (exists? js/process)
      (.exit js/process (if failed? 1 0)))))

(defn -main
  "Run ClojureScript test suite on Node.js."
  [& _args]
  (test/run-tests
   'mealy.agent.graph-test
   'mealy.graph.runtime-test
   'mealy.intelligence.adapters.openrouter-test
   'mealy.intelligence.mcp-test
   'mealy.lab.phase0-scenarios-test))

(set! *main-cli-fn* -main)
