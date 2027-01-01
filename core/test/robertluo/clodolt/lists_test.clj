(ns robertluo.clodolt.lists-test
  "Lists whose order counts, merged."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.lists :as lists]
            [robertluo.clodolt.clojure.graph]
            [robertluo.clodolt.merge]
            [robertluo.clodolt.things]))

(deftest the-examples-hold
  (doseq [n '[robertluo.clodolt.lists robertluo.clodolt.clojure.graph robertluo.clodolt.merge robertluo.clodolt.things], v (vals (ns-interns n)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(defn- pick [^java.util.Random r n] (.nextInt r (int n)))
(defn- shuffled [^java.util.Random r xs] (let [l (java.util.ArrayList. ^java.util.Collection xs)] (java.util.Collections/shuffle l r) (vec l)))
(defn- side
  "List `xs` with up to three things done to it: one taken out, moved, or added, as from `more` on."
  [r xs more]
  (reduce (fn [xs i]
            (let [n (count xs), at (when (pos? n) (pick r n)), without (when at (into (subvec xs 0 at) (subvec xs (inc at))))
                  into-place (fn [xs x] (let [k (pick r (inc (count xs)))] (into (conj (subvec xs 0 k) x) (subvec xs k))))]
              (case (pick r 3)
                0 (or without xs)
                1 (if at (into-place without (xs at)) xs)
                2 (into-place xs (+ more i)))))
          xs (range (pick r 4))))

(defn- in-order? [xs ys] (let [both (filter (set xs) ys)] (= both (filter (set ys) xs))))

(deftest made-up-ones
  (let [r (java.util.Random. 7)]
    (dotimes [_ 3000]
      (let [b (shuffled r (range (pick r 7))), o (side r b 100), t (side r b 200)
            [m clash?] (lists/merged b o t), [b? o? t?] (map set [b o t])
            all (set (concat (filter #(or (t? %) (not (b? %))) o) (filter #(or (o? %) (not (b? %))) t)))]
        (assert (= [[o false] [t false]] [(lists/merged b o b) (lists/merged b b t)]) (pr-str b o t))
        (assert (= [o false] (lists/merged b o o)) (pr-str b o))
        (assert (= [(count m) all] [(count (distinct m)) (set m)]) (pr-str b o t m))
        ;; what one side left in place is as the other has it
        (assert (or clash? (not (in-order? b t)) (in-order? o m)) (pr-str b o t m))
        (assert (= clash? (second (lists/merged b t o))) (pr-str b o t))))
    (is true)))
