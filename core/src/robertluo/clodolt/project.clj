(ns robertluo.clodolt.project
  "Project directories on this machine: their files read and written, and what
  is known of the code they need. What the files say is `robertluo.clodolt.layout`'s.

  What is imported: the project's files, as what else keeps the folder tells
  them (`robertluo.clodolt.folder`: with git-interop, those git tracks or
  would track), or else every file outside hidden directories. Every Clojure
  file (.clj .cljc .cljs .edn), where ever it is, goes into the graph; every
  other file is stored whole, as an asset. Paths are relative to the root.

  What is known about dependencies (which of their vars are macros) comes from
  analyzing the project's classpath, `clojure -Spath`, when it has a deps.edn."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt.analysis :as analysis]
            [robertluo.clodolt.expansion :as expansion]
            [robertluo.clodolt.folder :as folder]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.layout :as layout])
  (:import (java.io File)
           (java.nio.file Files)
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
  When nothing else tells them, hidden files are left out, but for those in
  `keep-hidden` (a view keeps the hidden files of its branch)."
  ([root] (project-files root #{}))
  ([root keep-hidden]
   (->> (or (folder/files (io/file root)) (walked root "" (layout/shown? keep-hidden)))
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

(defn classpath
  "The project's classpath entries (`layout/classpath-command`); nil without a
  deps.edn."
  [root]
  (when-let [deps (deps-edn root)]
    (let [{:keys [exit out err]} (apply shell/sh (concat (layout/classpath-command deps) [:dir (str root)]))]
      (when-not (zero? exit)
        (throw (ex-info (str "clojure -Spath failed: " err) {:root (str root) :exit exit})))
      (str/split (str/trim out) (re-pattern File/pathSeparator)))))

(defn externals
  "What is known about code outside the project at `root`: clojure.core and
  clojure.test, and the vars defined on its `classpath` outside its own
  files: directories under `root` are its own, those of the components of a
  monorepo too."
  ([root] (externals root (classpath root)))
  ([root classpath]
  (let [resolve (fn [p] (let [f (io/file p)] (.getCanonicalFile (if (.isAbsolute f) f (io/file root p)))))
        top (.toPath (.getCanonicalFile (io/file root)))
        own? (fn [^File f] (and (.isDirectory f) (.startsWith (.toPath f) top)))
        outside (->> classpath (map resolve) (remove own?) (filter #(.exists ^File %)))]
    (merge @graph/default-externals
           (when (seq outside)
             (analysis/external-vars (map str outside)))))))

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
    (let [cp (classpath root)]
      {:externals (externals root cp) :expansion (when expand? (expansion root cp sources))})))

(defn known-of
  "The `known` of files on no disk, `disk`: they are written to a directory for it."
  [disk]
  (let [dir (.toFile (Files/createTempDirectory "clodolt-merge" (make-array FileAttribute 0)))]
    (run! (fn [[path file]] (write-file! dir path file)) disk)
    (known dir)))
