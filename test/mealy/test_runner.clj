(ns mealy.test-runner
  (:require [clojure.test :refer [run-all-tests]]
            [mealy.action.core-test]
            [mealy.action.spec-test]
            [mealy.agent.graph-test]
            [mealy.cell.core-test]
            [mealy.cell.mitosis-test]
            [mealy.cell.reducer-test]
            [mealy.graph.runtime-test]
            [mealy.intelligence.adapters.agy-test]
            [mealy.intelligence.adapters.gemini-test]
            [mealy.intelligence.adapters.hatch-test]
            [mealy.intelligence.adapters.llama-test]
            [mealy.intelligence.core-test]
            [mealy.intelligence.llm-test]
            [mealy.lab.phase0-scenarios-test]
            [mealy.ooda.prompt-test]
            [mealy.runtime.jvm.bus-test]
            [mealy.runtime.jvm.core-test]
            [mealy.runtime.jvm.http-test]
            [mealy.runtime.jvm.ipc-test]
            [mealy.runtime.jvm.process-test]
            [mealy.runtime.jvm.store-test]
            [mealy.runtime.protocols-test]
            [mealy.sandbox-test]
            [mealy.sociocracy-integration-test]
            [mealy.subscription.core-test]))

(defn -main
  "Run all tests."
  []
  (let [results (run-all-tests)]
    (System/exit (+ (:fail results) (:error results)))))
