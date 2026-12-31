(ns robertluo.clodolt.parts
  "Data that both sides of a merge wrote, merged by its parts
  (docs/data-attributes.md, 4): maps key by key, vectors by the stretches that
  were written, sets by what was added and taken out. Pure."
  (:require [clojure.set :as set]
            [robertluo.clodolt.data :as data]))

(declare merged*)

(defn- kept-of
  "The places of `b` and `s`, [i j] in order, whose elements are the same: as many
  as there can be. Where telling would take too long, none."
  {:examples {[[1 2 3] [2 9 3]] [[1 0] [2 2]], [[] [1]] [], [[1] [2]] []}}
  [b s]
  (let [n (count b), m (count s)]
    (if (< 1000000 (* n m))
      []
      (let [;; per place, how many are the same from there on
            same (reduce (fn [rows i]
                           (let [below (first rows), x (nth b i)]
                             (cons (reduce (fn [row j]
                                             (assoc row j (if (= x (nth s j)) (inc (nth below (inc j))) (max (nth below j) (nth row (inc j))))))
                                           (vec (repeat (inc m) 0)) (range (dec m) -1 -1))
                                   rows)))
                         (list (vec (repeat (inc m) 0))) (range (dec n) -1 -1))
            rows (vec same)]
        (loop [i 0, j 0, out []]
          (cond (or (= i n) (= j m)) out
                (= (nth b i) (nth s j)) (recur (inc i) (inc j) (conj out [i j]))
                (<= (get-in rows [i (inc j)]) (get-in rows [(inc i) j])) (recur (inc i) j out)
                :else (recur i (inc j) out)))))))

(defn- edits
  "What side `s` made of vector `b`: [{:from :to :put}], in order, elements `:put`
  being where `b` has those from `:from` to `:to`."
  {:examples {[[1 2 3] [1 9 3 4]] [{:from 1 :to 2 :put [9]} {:from 3 :to 3 :put [4]}]
              [[1 2 3] [1 3]] [{:from 1 :to 2 :put []}], [[1] [1]] []}}
  [b s]
  (let [alike (fn [xs ys] (count (take-while true? (map = xs ys))))
        p (alike b s)
        q (min (alike (rseq b) (rseq s)) (- (min (count b) (count s)) p))
        [n m] (map #(- (count %) q) [b s])
        places (concat (for [[i j] (kept-of (subvec b p n) (subvec s p m))] [(+ p i) (+ p j)]) [[n m]])]
    (vec (for [[[i j] [i2 j2]] (map vector (cons [(dec p) (dec p)] places) places)
               :let [from (inc i), at (inc j)]
               :when (or (< from i2) (< at j2))]
           {:from from :to i2 :put (subvec s at j2)}))))

(defn- meet?
  "Whether two edits, of the two sides, are of one place."
  {:examples {[{:from 1 :to 2} {:from 2 :to 3}] false, [{:from 1 :to 3} {:from 2 :to 3}] true
              [{:from 2 :to 2} {:from 2 :to 2}] true, [{:from 2 :to 2} {:from 2 :to 3}] false, [{:from 1 :to 3} {:from 2 :to 2}] true}}
  [a b]
  (let [from (max (:from a) (:from b)), to (min (:to a) (:to b))]
    (if (some #(= (:from %) (:to %)) [a b])
      (or (= (:from a) (:to a) (:from b) (:to b)) (and (<= from to) (< (min (:from a) (:from b)) from) (< to (max (:to a) (:to b)))))
      (< from to))))

(defn- stretches
  "The edits of both sides, [side edit] each, in those that are of one place."
  [o t]
  (reduce (fn [out [_ e :as x]]
            (if (some (fn [[_ e2]] (meet? e e2)) (peek out)) (conj (pop out) (conj (peek out) x)) (conj out [x])))
          [] (sort-by (fn [[side {:keys [from to]}]] [from to side]) (concat (map (partial vector 0) o) (map (partial vector 1) t)))))

(defn- part
  "Elements `from` to `to` of `b` with edits `es`, which are all in there."
  [b from to es]
  (let [[at out] (reduce (fn [[at out] {:keys [from to put]}] [to (-> out (into (subvec b at from)) (into put))]) [from []] es)]
    (into out (subvec b at to))))

(defn- of-stretch
  "What both sides made of one stretch of a vector: {:value :paths}."
  [b o t side]
  (let [but (fn [xs ys] (vec (remove (set ys) xs)))]
    (cond (= o t) {:value o}
          (empty? b) {:value (into o (but t o))}
          ;; taken out on one side: what the other wrote there stays
          (empty? o) {:value (but t b)}
          (empty? t) {:value (but o b)}
          (= (count b) (count o) (count t))
          (let [all (map #(merged* %1 %2 %3 side) b o t)]
            {:value (mapv :value all) :paths (for [[i {:keys [paths]}] (map-indexed vector all), p paths] (into [i] p))})
          :else {:value (case side :ours o :theirs t :base b) :paths [[0]]})))

(defn- of-vectors [b o t side]
  (let [[at out paths]
        (reduce (fn [[at out paths] es]
                  (let [from (apply min (map (comp :from second) es)), to (apply max (map (comp :to second) es))
                        out (into out (subvec b at from))
                        by (update-vals (group-by first es) #(map second %))
                        side-of (fn [n] (part b from to (by n)))
                        {:keys [value] more :paths} (if (= 1 (count by)) {:value (side-of (key (first by)))} (of-stretch (subvec b from to) (side-of 0) (side-of 1) side))]
                    [to (into out value) (into paths (map #(update % 0 + (count out))) more)]))
                [0 [] []] (stretches (edits b o) (edits b t)))]
    {:value (into out (subvec b at)) :paths paths}))

(defn- of-maps [b o t side]
  (let [none (fn [m k] (get m k ::none))
        all (for [k (distinct (mapcat keys [o t]))] [k (merged* (none b k) (none o k) (none t k) side)])]
    {:value (into {} (for [[k {:keys [value]}] all :when (not= ::none value)] [k value]))
     :paths (vec (sort-by data/printed (for [[k {:keys [paths]}] all, p paths] (into [k] p))))}))

(defn- merged* [b o t side]
  (let [was (fn [is? none] (if (is? b) b none))]
    (cond (or (= o t) (= t b)) {:value o}
          (= o b) {:value t}
          ;; taken out here, changed there: it stays
          (= ::none o) {:value t}
          (= ::none t) {:value o}
          (and (map? o) (map? t)) (of-maps (was map? {}) o t side)
          (and (set? o) (set? t)) (let [b (was set? #{})]
                                    {:value (set/union (set/intersection b o t) (set/difference (set/union o t) b))})
          (and (vector? o) (vector? t)) (of-vectors (was vector? []) o t side)
          :else {:value (case side :ours o :theirs t :base b) :paths [[]]})))

(defn merged
  "Data `b` as sides `o` and `t` made it, together: {:value v :paths [path]}. `:paths`
  are where in `v` both wrote something differently; what `side` has, `:ours`,
  `:theirs` or `:base`, stands there."
  {:examples {[{:a 1 :b 1} {:a 2 :b 1} {:a 1 :b 3 :c 4} :ours] {:value {:a 2 :b 3 :c 4} :paths []}
              [{:a 1 :b 1} {:a 2} {:a 3 :b 1} :ours] {:value {:a 2} :paths [[:a]]}
              [{:a 1} {:a 2} {:a 3} :theirs] {:value {:a 3} :paths [[:a]]}
              [{} {:a 2} {:a 3} :base] {:value {} :paths [[:a]]}
              [{:a 1} {} {:a 2} :ours] {:value {:a 2} :paths []}
              [{} {:a nil} {:b nil} :ours] {:value {:a nil :b nil} :paths []}
              [#{1 2} #{1 3} #{2 4} :ours] {:value #{3 4} :paths []}
              [[1 2 3] [0 1 2 3] [1 2 4] :ours] {:value [0 1 2 4] :paths []}
              [[1] [1 2] [1 3 2] :ours] {:value [1 2 3] :paths []}
              [[1 2 3] [1 3] [1 2 3 4] :ours] {:value [1 3 4] :paths []}
              [[1 2 3] [3] [1 5 3] :ours] {:value [5 3] :paths []}
              [[{:a 1 :b 1}] [{:a 2 :b 1}] [{:a 1 :b 2}] :ours] {:value [{:a 2 :b 2}] :paths []}
              [[0 {:a 1}] [9 0 {:a 2}] [0 {:a 3}] :ours] {:value [9 0 {:a 2}] :paths [[2 :a]]}
              [[1] [2 3] [4] :theirs] {:value [4] :paths [[0]]}
              [1 2 3 :ours] {:value 2 :paths [[]]}
              ["a" {:a 1} {:b 1} :ours] {:value {:a 1 :b 1} :paths []}}}
  [b o t side]
  (update (merged* b o t side) :paths vec))
