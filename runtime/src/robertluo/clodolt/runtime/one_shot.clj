(ns robertluo.clodolt.runtime.one-shot
  "A process that answers one request and ends, in a run directory with the code
  written to it: what the platforms that keep no process have in common."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.classpath :as classpath]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.directory :as directory]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.running :as running]
            [robertluo.clodolt.runtime.turn :as turn]
            [robertluo.clodolt.runtime.written :as written])
  (:import (java.io File IOException)
           (java.util.concurrent TimeUnit)))

(defn answer
  "What `command` answers in file `to` within `ms`, run in `dir`; what it prints is
  told when it ends without."
  [command {:keys [^File dir ^File to ms]}]
  (.delete to) ; what one before answered
  (let [log (io/file (str to ".log"))
        process (try (-> (ProcessBuilder. ^java.util.List (mapv str command))
                         (.directory dir) (.redirectErrorStream true) (.redirectOutput log) (.redirectInput (io/file "/dev/null"))
                         (running/process!))
                     (catch IOException e
                       (throw (ex-info (str "Is `" (first command) "` on the server's PATH? " (ex-message e)) {:type :not-found} e))))
        over? (try (.waitFor process ms TimeUnit/MILLISECONDS) (finally (running/end! process)))]
    (cond (not over?) (turn/late ms)
          (.exists to) (edn/read-string {:default tagged-literal} (slurp to))
          :else (turn/ended (slurp log)))))

(def ^:private names
  "What the loaders are called in a process: not what a project has."
  {"robertluo.clodolt.runtime.loader" "clodolt-loader", "sg.flybot.lasagna.pattern" "clodolt-loader.lasagna"})

(defn with-code
  "Calls `f` where the code of the change at `rev` of `db` is written down for
  `platform`: with {:dir :work :cp :all}, the directories, the classpath and the
  namespaces there are (or `ns`), and what tells an answer by definition instead of by
  file and line (`written/told`). `loader` are the files of the platform's loader,
  {resource name}, written to `:work`; `ask-classpath` answers what asks for the
  classpath, given the text of the bb.edn there is. It runs in the directory `at` of
  the project, nil for its own."
  [platform {:keys [loader ask-classpath]} db rev {:keys [ns fresh at]} f]
  (let [home (:directory (clodolt/settings db))
        base (code/base (clodolt/graph db rev))
        sources (clodolt/sources db rev)
        {:keys [files places]} (written/written sources)
        beside (clodolt/files db rev (code/beside base))
        dir (directory/write! (merge files beside) home)
        work (directory/temp "clodolt-loader-")]
    (try
      (run! (fn [[from to]] (directory/write-loader! work names from to)) loader)
      (let [cp (classpath/of platform dir {:home home :base base :at at :fresh fresh} (ask-classpath (get-in beside [(code/within at "bb.edn") :text])))
            roots (classpath/roots dir at cp)
            tops (written/tops [(.getCanonicalPath dir) (str dir)] roots [(.getCanonicalPath work) (str work)])]
        (f {:dir (directory/in dir at) :work work :cp (str/join File/pathSeparator (cons (str work) cp))
            :all (code/all-in (code/by-path roots (filter #(code/wanted? platform roots (:path %)) sources)) ns)}
           (partial written/told (written/under roots places) tops)))
      (finally (running/end! dir work)))))

(defn evaluate
  "Has the code of the change at `rev` of `db` run for `platform`, with options as
  `robertluo.clodolt.runtime.process/evaluate`: `ask`, of what the platform is (see
  `with-code`), is called with what there is and {:ms :request}, for the answer."
  [platform {:keys [ask] :as with} db rev {:keys [ns pattern timeout-ms] text :code :or {timeout-ms process/default-timeout-ms} :as opts}]
  (with-code platform with db rev opts
    (fn [{:keys [all] :as there} told]
      (told (ask (assoc there :ms timeout-ms :request {:nses (if ns [ns] all) :ns ns :text text :pattern pattern :ours all}))))))

(defn version
  "The version `command`, of the PATH, says it is; nil when there is none."
  [command]
  (try (str/trim (:out (shell/sh command "--version"))) (catch IOException _ nil)))
