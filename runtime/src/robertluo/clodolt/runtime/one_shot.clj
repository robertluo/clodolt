(ns robertluo.clodolt.runtime.one-shot
  "A process that answers one request and ends, in a run directory with the code
  written to it: what the platforms that keep no process have in common."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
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

(defn answer
  "What `command` answers in file `to` within `ms`, run in `dir`; what it prints is
  told when it ends without."
  [command {:keys [^File dir ^File to ms]}]
  (let [log (io/file (str to ".log"))
        process (try (-> (ProcessBuilder. ^java.util.List (mapv str command))
                         (.directory dir) (.redirectErrorStream true) (.redirectOutput log) (.redirectInput (io/file "/dev/null"))
                         (.start))
                     (catch IOException e
                       (throw (ex-info (str "Is `" (first command) "` on the server's PATH? " (ex-message e)) {:type :not-found} e))))
        over? (try (.waitFor process ms TimeUnit/MILLISECONDS) (finally (.destroyForcibly process)))]
    (cond (not over?) (turn/late ms)
          (.exists to) (edn/read-string {:default tagged-literal} (slurp to))
          :else (turn/ended (slurp log)))))

(def ^:private names
  "What the loaders are called in a process: not what a project has."
  {"robertluo.clodolt.runtime.loader" "clodolt-loader", "sg.flybot.lasagna.pattern" "clodolt-loader.lasagna"})

(defn evaluate
  "Has the code of the change at `rev` of `db` run for `platform`, with options as
  `robertluo.clodolt.runtime.process/evaluate`; or, given `tests`, those, each for
  `limit` ms at most, in the directory `at` of the project: {:results}, as
  `robertluo.clodolt.runtime.process/run-tests`. `loader` are the files of its loader,
  {resource name}; `ask-classpath` answers what asks for the classpath, given the
  text of the bb.edn there is; and `ask` is called with what there is, {:dir :work :cp
  :ms :request}, for the answer, told by file and line (`written/told`)."
  [platform {:keys [loader ask-classpath ask]} db rev {:keys [ns fresh timeout-ms tests limit at] text :code :or {timeout-ms process/default-timeout-ms}}]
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
            all (code/all-in (code/by-path roots (filter #(code/wanted? platform roots (:path %)) sources)) ns)
            places (written/under roots places)]
        (written/told places (written/tops [(.getCanonicalPath dir) (str dir)] roots [(.getCanonicalPath work) (str work)])
                      (ask {:dir (directory/in dir at) :work work :cp (str/join File/pathSeparator (cons (str work) cp)) :ms timeout-ms
                            :request {:nses (cond ns [ns] tests [] :else all) :ns ns :text text :ours all :limit limit
                                      :tests (some->> tests (mapv #(select-keys % [:name :examples?])))}})))
      (finally (run! directory/delete! [dir work])))))
