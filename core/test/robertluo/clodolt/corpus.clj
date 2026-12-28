(ns robertluo.clodolt.corpus
  "Source files people wrote, for round-trip tests: what `gen` does not think
  of. `all-sources`, many, for what prints code: there a file that is changed is
  damage. `sources`, few and picked for their syntax, for the rest."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.graph :as graph])
  (:import (java.util.jar JarFile)))

(defn sources
  "Seq of [path text]: whole namespaces, no part of one (`in-ns`)."
  []
  (for [path ["clojure/core/reducers.clj" "clojure/test.clj"
              "rewrite_clj/node.cljc" "zprint/zutil.cljc"]]
    [(str "src/" path) (slurp (io/resource path))]))

(def graph
  "The graph of `sources`, made once."
  (delay (graph/build (for [[path text] (sources)] {:path path :text text}))))

(def ^:private jar-pattern #"/(clojure-1\.|spec\.alpha-|rewrite-clj-|zprint-)[^/]*\.jar$")
(def ^:private source-pattern #".*\.clj[cs]?$")

(defn- jar-sources [path]
  (with-open [jar (JarFile. ^String path)]
    (->> (enumeration-seq (.entries jar))
         (map #(.getName %))
         (filter #(re-matches source-pattern %))
         (mapv (fn [entry] [(str (.getName (io/file path)) "!" entry)
                            (slurp (.getInputStream jar (.getEntry jar entry)))])))))

(def ^:private not-ours
  "Directories holding what tools made."
  #{"target" ".clj-kondo" ".cpcache" ".git" ".jj" ".devenv" ".direnv" ".shadow-cljs" ".cache" ".lsp" "js"})

(defn root
  "This repository, found from this file: the tests run in any directory. Not
  looked for as this loads: where code runs from the graph there is no file."
  []
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/corpus.clj"))) 5))

(defn project-sources
  "This repository's Clojure files, EDN too, of every component, as
  [{:path :text}], paths from its root."
  []
  (let [top (root)]
    (->> (tree-seq #(.isDirectory %) #(remove (comp not-ours (fn [f] (.getName f))) (.listFiles %)) top)
         (filter #(and (.isFile %) (re-matches #".*\.(clj[cs]?|edn)$" (.getName %))))
         (map (fn [f] {:path (str (.relativize (.toPath top) (.toPath f))) :text (slurp f)}))
         (sort-by :path)
         vec)))

(defn- repo-sources []
  (for [{:keys [path text]} (project-sources)
        :when (and (re-matches source-pattern path) (not (str/starts-with? path ".")))]
    [path text]))

(defn all-sources
  "Seq of [name text]: this repository's, and all of a few libraries'."
  []
  (concat (repo-sources)
          (->> (str/split (System/getProperty "java.class.path") #":")
               (filter #(re-find jar-pattern %))
               (mapcat jar-sources))))

(defn without-requires
  "Top-level nodes with the :require clauses of ns forms removed: the one part
  of a file the view prints normalized."
  [nodes]
  (mapv (fn [n]
          (if (= "ns" (:value (first (:children n))))
            (update n :children #(vec (remove (fn [c] (and (= :list (:tag c))
                                                           (= ":require" (:value (first (:children c))))))
                                              %)))
            n))
        nodes))
