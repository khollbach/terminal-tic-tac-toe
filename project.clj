(defproject ttt "0.0.1"
  :dependencies [[org.clojure/clojure "1.12.0"]]

  :main ttt.core

  :profiles {:dev {:source-paths ["dev-src"]
                   :dependencies  [[com.hyperfiddle/rcf "20220926-202227"]]}})
