(ns dev.build-webgpu-cljs
  "ClojureScript build script for the Mealy browser WebGPU inference PoC.
   Compiles dev.webgpu-client into a self-contained JS bundle."
  (:require [cljs.build.api :as cljs]))

(defn -main
  "Compiles dev.webgpu-client into dev/resources/public/js/webgpu.js."
  [& _args]
  (println "[build-webgpu-cljs] Compiling dev.webgpu-client...")
  (cljs/build "dev/dev/webgpu_client.cljs"
              {:main 'dev.webgpu-client
               :output-to "dev/resources/public/js/webgpu.js"
               :output-dir "dev/resources/public/js/webgpu-out"
               :asset-path "/js/webgpu-out"
               :optimizations :simple
               :pretty-print false})
  (println "[build-webgpu-cljs] Done -> dev/resources/public/js/webgpu.js"))
