(ns robertluo.clodolt.clojure.corpus
  "Source files people wrote, for round-trip tests: what `gen` does not think
  of. `all-sources`, many, for what prints code: there a file that is changed is
  damage. `sources`, few and picked for their syntax, for the rest."
  (:require [clojure.tools.reader :as reader]
            [clojure.tools.reader.reader-types :as readers]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.clojure.graph :as graph])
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
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/clojure/corpus.clj"))) 6))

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
  "Top-level nodes with the :require clauses of ns forms removed, and conditional
  ones, which may have some: the one part of a file the view prints normalized
  (`ns-on` tells what those say)."
  [nodes]
  (mapv (fn [n]
          (if (= "ns" (:value (first (:children n))))
            (update n :children #(vec (remove (fn [c] (or (= :reader-macro (:tag c))
                                                          (and (= :list (:tag c))
                                                               (= ":require" (:value (first (:children c)))))))
                                              %)))
            n))
        nodes))

(defn forms-on
  "The forms of `text` as a reader with `features` reads them, not one of CloDolt's."
  [features text]
  (let [in (readers/string-push-back-reader text)]
    (binding [reader/*alias-map* identity]
      (vec (take-while #(not= ::end %) (repeatedly #(reader/read {:read-cond :allow :features features :eof ::end} in)))))))

(defn ns-on
  "What the ns form of `text` says to a reader with `features`, not one of
  CloDolt's: {:requires {namespace #{options}} :macros :empty? :else
  other clauses}; nil without one. `:empty?`: a :require of nothing, which Clojure refuses."
  [features text]
  (let [in (readers/string-push-back-reader text)
        form (binding [reader/*alias-map* identity]
               (first (filter #(or (= ::end %) (and (seq? %) (= 'ns (first %))))
                              (repeatedly #(reader/read {:read-cond :allow :features features :eof ::end} in)))))
        spec (fn spec [prefix x]
               (cond (symbol? x) [[(str prefix x) nil]]
                     (and (sequential? x) (or (keyword? (second x)) (nil? (next x))) (symbol? (first x))) [[(str prefix (first x)) (partition 2 (rest x))]]
                     (and (sequential? x) (symbol? (first x))) (mapcat #(spec (str (first x) ".") %) (rest x))
                     :else [[(pr-str x) nil]]))
        ;; an empty :refer says nothing
        options (fn [os] (for [[k v] os, o (if (and (= :refer k) (sequential? v)) (map #(vector k %) v) [[k v]])] o))
        clause? (fn [k] #(and (seq? %) (= k (first %))))
        said (fn [k] (reduce (fn [m [n os]] (update m n (fnil into #{}) (options os))) {}
                             (mapcat #(spec "" %) (mapcat rest (filter (clause? k) form)))))]
    (when (seq? form)
      {:requires (said :require) :macros (said :require-macros)
       :empty? (boolean (some #(and ((clause? :require) %) (nil? (next %))) form))
       :else (remove (some-fn (clause? :require) (clause? :require-macros)) form)})))
