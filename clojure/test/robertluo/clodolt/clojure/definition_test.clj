(ns robertluo.clodolt.clojure.definition-test
  "What a definition says of itself."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.graphs :as graphs]))

(deftest what-is-private
  (let [privates (fn [files] (let [g (graphs/graph files)] (set (map #(get-in g [:vars % :name]) (definition/privates g)))))]
    (is (= #{"inner" "secret" "hidden"}
           (privates {"src/a/util.clj" "(ns a.util)\n(defn helper [x] (inc x))\n(defn- inner [x] x)\n(def ^:private secret 1)\n(def ^{:private true} hidden 2)\n(def ^{:private false} open 3)\n"})))
    (is (= #{"f" "h" "i"} (privates {"a/b.cljc" "(ns a.b)\n(defn- f [] 1)\n#?(:clj (defn g [] 1) :cljs (defn- h [] 2))\n#?(:clj (def ^:private i 1))\n"}))
        "in a conditional, each for itself")))
