(ns robertluo.clodolt.clojure.unit-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.unit :as unit]))

(defn- defn-anchor
  "Stands in for the graph: a top-level defn anchors a unit named by it."
  [node]
  (let [[h a] (:children node)]
    (when (and (= :list (:tag node)) (= "defn" (:value h)))
      {:name (:value a)})))

(defn- grouped [source]
  (mapv (fn [u] [(:identity u) (:anchor u) (mapv syntax/node->str (:items u))])
        (unit/group (syntax/parse source) defn-anchor)))

(deftest grouping
  (is (= [[nil nil ["#!/bin/bb" "(set! *warn-on-reflection* true)"]]
          [{:name "f"} 1 [";; f doc" "(defn f [])" "; trailing" "(comment (f))"]]
          [{:name "g"} 0 ["(defn g [])" ";; end of file"]]]
         (grouped (str "#!/bin/bb\n(set! *warn-on-reflection* true)\n"
                       ";; f doc\n(defn f []) ; trailing\n(comment (f))\n"
                       "(defn g [])\n;; end of file\n")))))

(deftest no-anchor-is-one-head-unit
  (is (= [[nil nil ["{:deps {}}"]]] (grouped "{:deps {}}"))))
