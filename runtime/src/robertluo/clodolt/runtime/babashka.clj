(ns robertluo.clodolt.runtime.babashka
  "The code of a graph, running in babashka (docs/ai.md, section 10): `bb`, of the
  PATH. It starts at once, so each evaluation has a process of its own: nothing is
  kept, or to be brought to another graph. The code is written to a directory, as
  babashka loads it: a `.bb` file before a `.clj`, and that before a `.cljc`.

  This runs the project's code: callers opt in."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.one-shot :as one-shot]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.written :as written]))

(defn- own-classpath
  "What `bb` makes of the bb.edn in `dir`."
  [dir]
  (let [{:keys [exit out err]} (shell/sh "bb" "--config" "bb.edn" "-e" "(print (babashka.classpath/get-classpath))" :dir dir)]
    (if (zero? exit)
      (code/entries out)
      (throw (ex-info (str "The classpath of bb.edn is not to be had: " (str/trim err)) {:type :invalid-mutation})))))

(defn- ask [{:keys [dir work cp ms request]}]
  (let [[from to config] (map #(io/file work %) ["request" "answer" "bb.edn"])]
    (spit from (pr-str request))
    ;; its classpath is known: bb is not to work it out again
    (spit config "{}")
    ;; the loader's name in the process is not one a project has
    (one-shot/answer ["bb" "--config" config "--classpath" cp "-m" "clodolt-loader.bb" from to] {:dir dir :to to :ms ms})))

(def ^:private babashka
  {:loader {"robertluo/clodolt/runtime/loader/bb.clj" "bb.clj", "robertluo/clodolt/runtime/loader/rules.clj" "rules.clj"
            "robertluo/clodolt/runtime/loader/tell.cljc" "tell.cljc"
            "robertluo/clodolt/runtime/loader/examples.cljc" "examples.cljc", "robertluo/clodolt/runtime/loader/pull.cljc" "pull.cljc", "sg/flybot/lasagna/pattern/impl.cljc" "lasagna/impl.cljc"
            "sg/flybot/lasagna/pattern/schema.cljc" "lasagna/schema.cljc", "sg/flybot/lasagna/pattern/util.cljc" "lasagna/util.cljc"}
   :ask-classpath #(if (code/own-classpath? %) own-classpath clodolt/classpath)
   :ask ask})

(defn evaluate
  "As `robertluo.clodolt.runtime.process/evaluate`, in babashka. `:again` is always
  empty, and nothing is `:restarted`; `fresh` has the classpath worked out again."
  [db rev opts]
  (one-shot/evaluate :bb babashka db rev opts))

(defn run-tests
  "Calls `f` with what runs tests of the change at `rev` of `db`, as
  `robertluo.clodolt.runtime.process/run-tests` does, in babashka: a process each time."
  [db rev _ {:keys [limit] :as opts} f]
  (one-shot/with-code :bb babashka db rev opts
    (fn [{:keys [all] :as there} told]
      (f #(told (ask (assoc there :ms (process/time-for % limit) :request (written/tests-asked all % limit))))))))

(defn version "The version of the `bb` there is, nil for none." [] (one-shot/version "bb"))
