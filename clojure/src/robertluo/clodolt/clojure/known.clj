(ns robertluo.clodolt.clojure.known
  "What is known of code outside a project: what its libraries define, and what macro
  expansion finds. This runs `clojure` in the project's folder and reads the jars it
  names; what to ask, and what the answers say, is `libraries`'."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt.clojure.analysis :as analysis]
            [robertluo.clodolt.clojure.expansion :as expansion]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.libraries :as libraries])
  (:import (java.io File)
           (java.util.zip ZipEntry ZipFile)))

(defn- deps-edn [root]
  (let [f (io/file root "deps.edn")]
    (when (.isFile f) (edn/read-string (slurp f)))))

(defn- asked "What `clojure` answers, run in `dir` of `root`." [root {:keys [dir command]}]
  (apply shell/sh (concat command [:dir (str (if dir (io/file root dir) root))])))

(defn classpath
  "The project's classpath entries (`libraries/classpath-command`); nil
  without a deps.edn."
  [root]
  (when-let [deps (deps-edn root)]
    (let [ask {:command (libraries/classpath-command deps) :own? true}]
      (mapv second (:entries (libraries/answered [(merge ask (asked root ask))] File/pathSeparator))))))

(defn- classpaths
  "`libraries/answered` of the project at `root`: a few are asked at a time,
  each being a JVM of its own the first time."
  [root sources]
  (libraries/answered (into [] (mapcat (fn [asks] (mapv deref (mapv #(future (merge % (asked root %))) asks))))
                            (partition-all 4 (libraries/asks sources)))
                      File/pathSeparator))

(defn- files-in "The paths of the files in jar `f`." [^File f]
  (with-open [jar (ZipFile. f)] (mapv #(.getName ^ZipEntry %) (enumeration-seq (.entries jar)))))

(defn- outside
  "What is on the classpath, `entries` [[dir entry]], of the project at
  `root`, that `sources` may name something of and that is not its own:
  directories under `root` are, those of the components of a monorepo too."
  [root entries sources]
  (let [resolve (fn [[dir p]] (let [f (io/file p)] (.getCanonicalFile (if (.isAbsolute f) f (io/file root (or dir "") p)))))
        top (.toPath (.getCanonicalFile (io/file root)))
        own? (fn [^File f] (.startsWith (.toPath f) top))
        words (libraries/words (map :text sources))
        used? (fn [^File f] (or (.isDirectory f) (not (str/ends-with? (.getName f) ".jar")) (libraries/used? words (files-in f))))]
    (->> entries (map resolve) distinct (remove #(and (.isDirectory ^File %) (own? %))) (filter #(and (.exists ^File %) (used? %))) (mapv str))))

(defn- externals
  "What is known about code outside a project: clojure.core and clojure.test,
  and the vars defined in `paths`."
  [paths]
  (merge @graph/default-externals (when (seq paths) (analysis/external-vars paths))))

(defn- expansion
  "What macro expansion finds in the project's `sources`, run in an ephemeral
  JVM on its `classpath`. This loads the project's namespaces: it runs its
  code."
  [root classpath sources]
  (when (empty? classpath)
    (throw (ex-info "Macro expansion needs the project's classpath (a deps.edn)" {:root (str root)})))
  (expansion/expand root classpath sources
                    (into {} (keep (fn [src] (when-let [n (graph/source-ns src)] [(:path src) n]))) sources)))

(defn known
  "What is known for the code of `sources` [{:path :text}] of the project at
  `root`: {:externals :expansion}, as `graph/build` takes them, and :unread,
  [text], where libraries could not be told. With `expand?` macros are
  expanded, which runs the project's code.

  `was` is an earlier answer for the same folder, its files being others by
  now: what it took of the libraries is not read again where the same are
  asked for."
  [root sources expand? was]
  (let [deps (into {} (for [{:keys [path text]} sources :when (str/ends-with? path "deps.edn")] [path text]))
        {:keys [entries unread] :as answered} (if (= deps (:deps was)) (:answered was) (classpaths root sources))
        paths (outside root entries sources)]
    {:externals (if (= paths (:paths was)) (:externals was) (externals paths)) :unread unread
     :deps deps :answered answered :paths paths
     :expansion (when expand? (expansion root (classpath root) sources))}))
