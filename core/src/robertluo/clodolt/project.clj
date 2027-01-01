(ns robertluo.clodolt.project
  "Project directories on this machine: their files read and written, and what
  is known of the code they need. What the files say is `robertluo.clodolt.layout`'s.

  What is imported: the project's files, as what else keeps the folder tells
  them (`robertluo.clodolt.folder`: with git-interop, those git tracks or
  would track), or else every file outside hidden directories. Every Clojure
  file (.clj .cljc .cljs .edn), where ever it is, goes into the graph; every
  other file is stored whole, as an asset. Paths are relative to the root.

  What is known about dependencies (which of their vars are macros) comes from
  analyzing what the project's code uses of its classpaths, `clojure -Spath`: that of
  each deps.edn it has (`robertluo.clodolt.clojure.libraries`)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt.clojure.analysis :as analysis]
            [robertluo.clodolt.clojure.expansion :as expansion]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.clojure.libraries :as libraries])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.zip ZipEntry ZipFile)))

;; ---------------------------------------------------------------------------
;; Files

(defn- walked
  "Paths of the files under directory `at` of `root` (\"\" for it), entering and
  taking what is `shown?`."
  [root at shown?]
  (->> (sort (.list (io/file root at)))
       (map #(if (= "" at) % (str at "/" %)))
       (filter shown?)
       (mapcat #(if (.isDirectory (io/file root %)) (walked root % shown?) [%]))))

(defn project-files
  "Paths of the project's files under `root`, sorted. A view's own records
  (.clodolt/) and the Clojure CLI's cache (.cpcache/) are not among them.
  When `files-of`, a function of `root`, does not tell them, hidden files are
  left out, but for those in `keep-hidden` (a view keeps the hidden files of
  its branch)."
  ([root] (project-files root #{} nil))
  ([root keep-hidden files-of]
   (->> (or (when files-of (files-of (io/file root))) (walked root "" (layout/shown? keep-hidden)))
        (filter #(.isFile (io/file root %)))
        layout/projects)))

(defn read-files
  "What is at those of `paths` under `root` where something is: {path {:text} or
  {:content :executable?}}, {:directory? true} for a directory."
  [root paths]
  (into {} (for [path paths, :let [f (io/file root path)], :when (.exists f)]
             [path (cond (.isDirectory f) {:directory? true}
                         (layout/graph-file? path) {:text (slurp f)}
                         :else {:content (Files/readAllBytes (.toPath f)) :executable? (.canExecute f)})])))

(defn write-file!
  "Writes `file` ({:text} or {:content :executable?}) at `path` under `dir`, or
  with nil removes what is there."
  [dir path {:keys [text content executable?] :as file}]
  (let [f (io/file dir path)]
    (cond
      (nil? file) (.delete f)
      text (do (io/make-parents f) (spit f text))
      :else (do (io/make-parents f)
                (io/copy ^bytes content f)
                (when (not= (boolean executable?) (.canExecute f)) (.setExecutable f (boolean executable?)))))
    path))

;; ---------------------------------------------------------------------------
;; What is known of code

(defn- deps-edn [root]
  (let [f (io/file root "deps.edn")]
    (when (.isFile f) (edn/read-string (slurp f)))))

(defn- asked "What `clojure` answers, run in `dir` of `root`." [root {:keys [dir command]}]
  (apply shell/sh (concat command [:dir (str (if dir (io/file root dir) root))])))

(defn classpath
  "The project's classpath entries (`libraries/classpath-command`); nil without a
  deps.edn."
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

(defn externals
  "What is known about code outside the project at `root`: clojure.core and
  clojure.test, and the vars that `sources` may name of those on the
  classpath, `entries` [[dir entry]], outside its own files: directories
  under `root` are its own, those of the components of a monorepo too."
  [root entries sources]
  (let [resolve (fn [[dir p]] (let [f (io/file p)] (.getCanonicalFile (if (.isAbsolute f) f (io/file root (or dir "") p)))))
        top (.toPath (.getCanonicalFile (io/file root)))
        own? (fn [^File f] (.startsWith (.toPath f) top))
        words (libraries/words (map :text sources))
        used? (fn [^File f] (or (.isDirectory f) (not (str/ends-with? (.getName f) ".jar")) (libraries/used? words (files-in f))))
        outside (->> entries (map resolve) distinct (remove #(and (.isDirectory ^File %) (own? %))) (filter #(and (.exists ^File %) (used? %))))]
    (merge @graph/default-externals
           (when (seq outside)
             (analysis/external-vars (map str outside))))))

(defn expansion
  "What macro expansion finds in the project's `sources`, run in an ephemeral
  JVM on its `classpath`. This loads the project's namespaces: it runs its
  code."
  [root classpath sources]
  (when (empty? classpath)
    (throw (ex-info "Macro expansion needs the project's classpath (a deps.edn)" {:root (str root)})))
  (expansion/expand root classpath sources
                    (into {} (keep (fn [src] (when-let [n (graph/source-ns src)] [(:path src) n]))) sources)))

(defn known
  "The `known` (`robertluo.clodolt.layout`) of the project at `root`."
  [root]
  (fn [sources expand?]
    (let [{:keys [entries unread]} (classpaths root sources)]
      {:externals (externals root entries sources) :unread unread
       :expansion (when expand? (expansion root (classpath root) sources))})))

(defn known-of
  "The `known` of files on no disk, `disk`: they are written to a directory
  for it."
  [disk]
  (let [dir (.toFile (Files/createTempDirectory "clodolt-merge" (make-array FileAttribute 0)))]
    (run! (fn [[path file]] (write-file! dir path file)) disk)
    (known dir)))
