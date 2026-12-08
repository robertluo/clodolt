(ns robertluo.clodolt.corpus
  "Real-world source files for round-trip tests: this repo plus the Clojure
  sources inside a few dependency jars."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.util.jar JarFile)))

(def ^:private jar-pattern #"/(clojure-1\.|rewrite-clj-|zprint-|next\.jdbc-)[^/]*\.jar$")
(def ^:private source-pattern #".*\.clj[cs]?$")

(defn- jar-sources [path]
  (with-open [jar (JarFile. ^String path)]
    (->> (enumeration-seq (.entries jar))
         (map #(.getName %))
         (filter #(re-matches source-pattern %))
         (mapv (fn [entry] [(str (.getName (io/file path)) "!" entry)
                            (slurp (.getInputStream jar (.getEntry jar entry)))])))))

(defn- repo-sources []
  (for [dir ["src" "test" "dev"]
        f (file-seq (io/file dir))
        :when (re-matches source-pattern (.getName f))]
    [(str f) (slurp f)]))

(defn sources
  "Seq of [name text]."
  []
  (concat (repo-sources)
          (->> (str/split (System/getProperty "java.class.path") #":")
               (filter #(re-find jar-pattern %))
               (mapcat jar-sources))))
