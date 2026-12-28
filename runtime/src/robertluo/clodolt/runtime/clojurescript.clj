(ns robertluo.clodolt.runtime.clojurescript
  "The ClojureScript of a graph, running in Node (docs/ai.md, section 10): `node`, of
  the PATH. A JVM compiles it with the project's own ClojureScript, and Node loads
  what that made; both are new each time, so nothing is kept, or to be brought to
  another graph. What libraries compile to ClojureScript keeps itself.

  This runs the project's code, macros on this machine's JVM: callers opt in."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.one-shot :as one-shot]
            [robertluo.clodolt.runtime.written :as written]))

(defn- compile-it
  "What the compiler answers, in directory `out`."
  [{:keys [dir work cp ms request]} out]
  (let [[from to] (map #(io/file work %) ["request" "compiled"])]
    (spit from (pr-str (assoc request :out (str out))))
    (one-shot/answer [(io/file (System/getProperty "java.home") "bin" "java") "-XX:TieredStopAtLevel=1" "-XX:+UseSerialGC"
                      "-cp" cp "clojure.main" "-m" "clodolt-loader.cljs" from to]
                     {:dir dir :to to :ms ms})))

(defn- run-it
  "What Node answers, given what was `compiled` to `out`."
  [{:keys [dir work request]} out compiled ms]
  (let [[from to] (map #(io/file work %) ["request.js" "answer"])]
    (spit from (written/for-node compiled request))
    (one-shot/answer ["node" "--enable-source-maps" (io/file work "clodolt_loader" "node.js") out from to] {:dir dir :to to :ms ms})))

(defn- ask [{:keys [work ms] :as there}]
  (let [out (io/file work "out"), start (System/currentTimeMillis), compiled (compile-it there out)]
    (written/in-two compiled #(run-it there out compiled (written/left ms start (System/currentTimeMillis))))))

(def ^:private clojurescript
  {:loader {"robertluo/clodolt/runtime/loader/cljs.clj" "cljs.clj", "robertluo/clodolt/runtime/loader/rules.clj" "rules.clj"
            "robertluo/clodolt/runtime/loader/node.js" "node.js"}
   :ask-classpath (constantly clodolt/classpath)
   :ask ask})

(defn evaluate
  "As `robertluo.clodolt.runtime.process/evaluate`, in Node. `:again` is always
  empty, and nothing is `:restarted`; `fresh` has the classpath worked out again."
  [db rev opts]
  (one-shot/evaluate :cljs clojurescript db rev opts))
