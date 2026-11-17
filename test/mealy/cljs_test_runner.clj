(ns mealy.cljs-test-runner
  (:require [cljs.main :as cljs-main]))

(defn -main
  "Compile ClojureScript test runner and execute on Node.js."
  [& _args]
  (cljs-main/-main "-t" "nodejs" "-o" "target/cljs-tests.js" "-c" "mealy.cljs-runner")
  (let [pb (doto (ProcessBuilder. ^java.util.List ["node" "target/cljs-tests.js"])
             (.inheritIO))
        proc (.start pb)
        code (.waitFor proc)]
    (System/exit code)))
