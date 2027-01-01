(ns robertluo.clodolt.project
  "Project directories on this machine: their files read and written, and what
  is known of the code they need. What the files say is `robertluo.clodolt.layout`'s.

  What is imported: the project's files, as what else keeps the folder tells
  them (`robertluo.clodolt.folder`: with git-interop, those git tracks or
  would track), or else every file outside hidden directories. Every Clojure
  file (.clj .cljc .cljs .edn), where ever it is, goes into the graph; every
  other file is stored whole, as an asset. Paths are relative to the root.

  What is known about dependencies (which of their vars are macros) comes from
  analyzing what the project's code uses of its classpaths
  (`robertluo.clodolt.clojure.known`)."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.clojure.known :as known]
            [robertluo.clodolt.layout :as layout])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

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

(defn known
  "The `known` (`robertluo.clodolt.layout`) of the project at `root`."
  [root]
  (partial known/known root))

(defn known-of
  "The `known` of files on no disk, `disk`: they are written to a directory
  for it."
  [disk]
  (let [dir (.toFile (Files/createTempDirectory "clodolt-merge" (make-array FileAttribute 0)))]
    (run! (fn [[path file]] (write-file! dir path file)) disk)
    (known dir)))
