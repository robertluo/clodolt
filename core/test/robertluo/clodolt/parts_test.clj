(ns robertluo.clodolt.parts-test
  "What both sides of a merge wrote in data, merged by its parts."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as generators]
            [clojure.test.check.properties :as properties]
            [robertluo.clodolt.parts :as parts]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.parts)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

;; few values, so that the sides often agree, and meet
(def ^:private leaves (generators/elements [1 2 3 :a :b nil "x"]))
(def ^:private data
  (generators/recursive-gen #(generators/one-of [(generators/vector % 0 5) (generators/set % {:max-elements 4}) (generators/map (generators/elements [:a :b :c nil]) %)]) leaves))
(def ^:private lists (generators/vector (generators/choose 0 4) 0 9))

(defn- of [b o t side] (parts/merged b o t side))

(defspec what-one-side-wrote-is-there 300
  (properties/for-all [b data, o data]
                      (= {:value o :paths []} (of b o b :ours) (of b b o :ours) (of b o o :ours))))

(defspec the-sides-are-alike 500
  (properties/for-all [b data, o data, t data]
                      (let [[x y] [(of b o t :ours) (of b t o :theirs)]]
                        (= (count (:paths x)) (count (:paths y))))))

(defspec a-conflict-is-where-it-says 500
  (properties/for-all [b data, o data, t data]
                      (let [{:keys [value paths]} (of b o t :ours)]
                        (every? (fn [p] (not= ::none (reduce (fn [x k] (if (coll? x) (get x k ::none) ::none)) value p))) paths))))

(defspec nothing-new-is-lost-or-made-up 500
  (properties/for-all [b lists, o lists, t lists]
                      (let [{:keys [value paths]} (of b o t :ours), in? (fn [xs x] (some #{x} xs))]
                        (and (every? #(or (in? o %) (in? t %)) value)
                             (or (seq paths) (every? #(in? value %) (remove (partial in? b) (concat o t))))))))

(defspec far-apart-is-no-conflict 300
  (properties/for-all [b (generators/vector-distinct (generators/choose 0 99) {:min-elements 4 :max-elements 12}), x lists, y lists]
                      (let [[start end] (split-at 2 b), x (mapv #(+ 100 %) x), y (mapv #(+ 200 %) y)]
                        (= {:value (vec (concat (take 1 start) x (drop 1 start) (butlast end) y)) :paths []}
                           (of b (vec (concat (take 1 start) x (drop 1 start) end)) (vec (concat start (butlast end) y)) :ours)))))
