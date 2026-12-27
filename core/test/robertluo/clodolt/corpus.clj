(ns robertluo.clodolt.corpus
  "Real-world source files for round-trip tests: this repo plus the Clojure
  sources inside a few dependency jars."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.util.jar JarFile)))

(def ^:private jar-pattern #"/(clojure-1\.|rewrite-clj-|zprint-)[^/]*\.jar$")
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

(def root
  "This repository, found from this file: the tests run in any directory."
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/corpus.clj"))) 5))

(defn project-sources
  "This repository's Clojure files, EDN too, of every component, as
  [{:path :text}], paths from its root."
  []
  (let [top root]
    (->> (tree-seq #(.isDirectory %) #(remove (comp not-ours (fn [f] (.getName f))) (.listFiles %)) top)
         (filter #(and (.isFile %) (re-matches #".*\.(clj[cs]?|edn)$" (.getName %))))
         (map (fn [f] {:path (str (.relativize (.toPath top) (.toPath f))) :text (slurp f)}))
         (sort-by :path)
         vec)))

(defn- repo-sources []
  (for [{:keys [path text]} (project-sources)
        :when (and (re-matches source-pattern path) (not (str/starts-with? path ".")))]
    [path text]))

(defn sources
  "Seq of [name text]."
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
