(ns robertluo.clodolt.runtime.babashka
  "The code of a graph, running in babashka (docs/ai.md, section 10): `bb`, of the
  PATH. It starts at once, so each evaluation has a process of its own: nothing is
  kept, or to be brought to another graph. The code is written to a directory, as
  babashka loads it: a `.bb` file before a `.clj`, and that before a `.cljc`.

  This runs the project's code: callers opt in."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.classpath :as classpath]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.directory :as directory]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.turn :as turn]
            [robertluo.clodolt.runtime.written :as written])
  (:import (java.io File IOException)
           (java.util.concurrent TimeUnit)))

(def ^:private loader-ns "The loader's name in the process: not one a project has." "clodolt-loader.bb")

(def ^:private loader-files
  {"robertluo/clodolt/runtime/loader/bb.clj" "bb.clj", "robertluo/clodolt/runtime/loader/rules.clj" "rules.clj"})

(defn- own-classpath
  "What `bb` makes of the bb.edn in `dir`."
  [dir]
  (let [{:keys [exit out err]} (shell/sh "bb" "--config" "bb.edn" "-e" "(print (babashka.classpath/get-classpath))" :dir dir)]
    (if (zero? exit)
      (code/entries out)
      (throw (ex-info (str "The classpath of bb.edn is not to be had: " (str/trim err)) {:type :invalid-mutation})))))

(defn- ask-loader
  "What the loader in `work` answers to `request`, in `dir` with classpath `cp`."
  [^File dir ^File work cp request ms]
  (let [[from to log config] (map #(io/file work %) ["request" "answer" "log" "bb.edn"])
        _ (spit from (pr-str request))
        ;; its classpath is known: bb is not to work it out again
        _ (spit config "{}")
        process (-> (ProcessBuilder. ^java.util.List ["bb" "--config" (str config) "--classpath" (str/join File/pathSeparator (cons (str work) cp))
                                                      "-m" loader-ns (str from) (str to)])
                    (.directory dir) (.redirectErrorStream true) (.redirectOutput ^File log)
                    (.redirectInput (io/file "/dev/null"))
                    (.start))
        over? (try (.waitFor process ms TimeUnit/MILLISECONDS) (finally (.destroyForcibly process)))]
    (cond (not over?) (turn/late ms)
          (.exists ^File to) (edn/read-string {:default tagged-literal} (slurp to))
          :else (turn/ended (slurp log)))))

(defn- evaluated [db rev {:keys [ns fresh timeout-ms] text :code :or {timeout-ms process/default-timeout-ms}}]
  (let [home (:directory (clodolt/settings db))
        base (code/base (clodolt/graph db rev))
        {:keys [files places]} (written/written (clodolt/sources db rev code/clojure?))
        beside (clodolt/files db rev (code/beside base))
        dir (directory/write! (merge files beside) home)
        work (directory/temp "clodolt-loader-")]
    (try
      (run! (fn [[from to]] (directory/write-loader! work "robertluo.clodolt.runtime.loader" "clodolt-loader" from to)) loader-files)
      (let [cp (classpath/of :bb dir {:home home :base base :fresh fresh}
                             (if (code/own-classpath? (get-in beside ["bb.edn" :text])) own-classpath clodolt/classpath))
            all (code/all-in (code/by-path (classpath/roots dir cp) (clodolt/sources db rev (partial code/wanted? (classpath/roots dir cp)))) ns)]
        (written/told places [(.getCanonicalPath dir) (str dir)]
                      (ask-loader dir work cp {:nses (if ns [ns] all) :ns ns :text text :ours all} timeout-ms)))
      (catch IOException e
        (throw (ex-info (str "babashka does not start: is `bb` on the server's PATH? " (ex-message e)) {:type :not-found} e)))
      (finally (run! directory/delete! [dir work])))))

(defn evaluate
  "As `robertluo.clodolt.runtime.process/evaluate`, in babashka. `:again` is always
  empty, and nothing is `:restarted`; `fresh` has the classpath worked out again."
  [db rev opts]
  (process/in-turn #(evaluated db rev opts)))
