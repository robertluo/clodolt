(ns robertluo.clodolt.unit-test
  (:require [clojure.test :refer [deftest is are]]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.unit :as unit]))

(defn- ids [source]
  (mapv (juxt :kind :name :ordinal) (unit/parse source)))

(defn- item-strs [u] (mapv syntax/node->str (:items u)))

(deftest naming
  (are [src id] (= id (unit/form-identity "a.b" (first (syntax/parse src))))
    "(ns x.y)" {:kind "ns" :name "x.y"}
    "(in-ns 'x.y)" {:kind "ns" :name "x.y"}
    "(defn f [])" {:kind "defn" :name "a.b/f"}
    "(defn- ^:private ^String f [])" {:kind "defn-" :name "a.b/f"}
    "(def ^{:doc \"d\"} x 1)" {:kind "def" :name "a.b/x"}
    "(s/defn g [])" {:kind "s/defn" :name "a.b/g"}
    "(s/def ::k int?)" {:kind "s/def" :name ":a.b/k"}
    "(s/def :x/k int?)" {:kind "s/def" :name ":x/k"}
    "(defmethod area :circle [c])" {:kind "defmethod" :name "a.b/area :circle"}
    "(extend-protocol P String)" {:kind "extend-protocol" :name "P"}
    "(extend-type T P)" {:kind "extend-type" :name "T"}
    "(comment 1)" nil
    "(declare f)" nil
    "#?(:clj (defn f []))" nil
    "[1 2]" nil))

(deftest grouping
  (let [[head ns f g :as units]
        (unit/parse (str "#!/bin/bb\n(set! *warn-on-reflection* true)\n"
                         ";; ns doc\n(ns a.b)\n(require 'x)\n"
                         ";; f doc\n(defn f []) ; trailing\n(comment (f))\n"
                         "(defn g [])\n;; end of file\n"))]
    (is (= 4 (count units)))
    (is (= ["#!/bin/bb" "(set! *warn-on-reflection* true)"] (item-strs head)))
    (is (= [";; ns doc" "(ns a.b)" "(require 'x)"] (item-strs ns)))
    (is (= 1 (:anchor ns)))
    (is (= [";; f doc" "(defn f [])" "; trailing" "(comment (f))"] (item-strs f)))
    (is (= ["(defn g [])" ";; end of file"] (item-strs g)))))

(deftest ordinals
  (is (= [["ns" "a" 0] ["defn" "a/f" 0] ["def" "a/x" 0] ["defn" "a/f" 1]]
         (ids "(ns a) (defn f []) (def x 1) (defn f [])"))))

(deftest edn-is-one-head-unit
  (is (= [["head" nil 0]] (ids "{:deps {a/b {:mvn/version \"1\"}}}"))))
