(ns robertluo.clodolt.runtime.clojurescript
  "The ClojureScript of a graph, running in Node (docs/ai.md, section 10): `node`, of
  the PATH. A JVM compiles it with the project's own ClojureScript, and Node loads
  what that made; both are new each time, so nothing is kept, or to be brought to
  another graph. What libraries compile to ClojureScript keeps itself.

  This runs the project's code, macros on this machine's JVM: callers opt in."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.one-shot :as one-shot]
            [robertluo.clodolt.runtime.process :as process]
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
  "What Node answers, given request `js`, of what was compiled to `out`."
  [{:keys [dir work]} out js ms]
  (let [[from to] (map #(io/file work %) ["request.js" "answer"])]
    (spit from js)
    (one-shot/answer ["node" "--enable-source-maps" (io/file work "clodolt_loader" "node.js") out from to] {:dir dir :to to :ms ms})))

(defn- ask [{:keys [work ms request] :as there}]
  (let [out (io/file work "out"), start (System/currentTimeMillis), compiled (compile-it there out)]
    (written/in-two compiled (:most request) #(run-it there out (written/for-node compiled request) (written/left ms start (System/currentTimeMillis))))))

(def ^:private clojurescript
  {:loader {"robertluo/clodolt/runtime/loader/cljs.clj" "cljs.clj", "robertluo/clodolt/runtime/loader/rules.clj" "rules.clj"
            "robertluo/clodolt/runtime/loader/tell.cljc" "tell.cljc", "robertluo/clodolt/runtime/loader/node_tests.cljs" "node_tests.cljs"
            "robertluo/clodolt/runtime/loader/examples.cljc" "examples.cljc", "robertluo/clodolt/runtime/loader/pull.cljc" "pull.cljc", "sg/flybot/lasagna/pattern/impl.cljc" "lasagna/impl.cljc"
            "sg/flybot/lasagna/pattern/schema.cljc" "lasagna/schema.cljc", "sg/flybot/lasagna/pattern/util.cljc" "lasagna/util.cljc"
            "robertluo/clodolt/runtime/loader/node.js" "node.js"}
   :ask-classpath (constantly clodolt/classpath)
   :ask ask})

(defn evaluate
  "As `robertluo.clodolt.runtime.process/evaluate`, in Node. `:again` is always
  empty, and nothing is `:restarted`; `fresh` has the classpath worked out again."
  [db rev opts]
  (one-shot/evaluate :cljs clojurescript db rev opts))

(defn run-tests
  "Calls `f` with what runs tests, of `tests`, of the change at `rev` of `db`, as
  `robertluo.clodolt.runtime.process/run-tests` does, in Node: they are compiled once,
  and a process runs them each time."
  [db rev _ {:keys [tests limit] :as opts} f]
  (one-shot/with-code :cljs clojurescript db rev opts
    (fn [{:keys [all work] :as there} told]
      (let [out (io/file work "out")
            request (written/tests-asked all tests limit)
            compiled (compile-it (assoc there :ms process/default-timeout-ms :request request) out)]
        (f (fn [ts] (told (written/tests-in-two compiled #(run-it there out (written/tests-for-node % ts request) (process/time-for ts limit))))))))))

(defn version "The version of the `node` there is, nil for none." [] (one-shot/version "node"))
