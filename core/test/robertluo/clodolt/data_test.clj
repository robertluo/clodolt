(ns robertluo.clodolt.data-test
  "Values that are plain data: what they may be, read back equal, equal ones written alike."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as generators]
            [clojure.test.check.properties :as properties]
            [robertluo.clodolt.data :as data]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.data)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private leaves
  (generators/one-of [generators/small-integer generators/large-integer (generators/double* {:infinite? false :NaN? false}) generators/boolean
                      generators/string generators/keyword-ns generators/symbol-ns generators/uuid (generators/return nil)
                      (generators/fmap char (generators/choose 0 0xd7ff))
                      (generators/fmap #(java.util.Date. (long %)) generators/large-integer)]))
(def ^:private anything
  (generators/recursive-gen #(generators/one-of [(generators/vector %) (generators/list %) (generators/set %) (generators/map % %)]) leaves))
(def ^:private data (generators/such-that (complement data/stranger) anything 100))

(defn- shuffled "`x` made again in another order." [x]
  (cond (map? x) (into (array-map) (reverse (map (fn [[k v]] [(shuffled k) (shuffled v)]) x)))
        (set? x) (into #{} (reverse (map shuffled x)))
        (sequential? x) (map shuffled x)
        :else x))

(defspec what-is-written-is-read-back 300
  (properties/for-all [x data]
                      (let [x (data/made x)]
                        (and (= x (edn/read-string (data/printed (data/ordered x))))
                             (= x (edn/read-string (data/laid x 7)))
                             (= x (data/made x))))))

(defspec equal-data-is-written-alike 300
  (properties/for-all [x data]
                      (= (data/printed (data/ordered (data/made x))) (data/printed (data/ordered (data/made (shuffled x)))))))

(defrecord Thing [a])
(deftest what-is-no-data
  (is (= [[:a 0] [:a] [0] [:b :c] [:d]] (map (comp :at data/stranger) [{:a [inc]} {:a (->Thing 1)} [(Object.)] {:b {:c (keyword "a b")}} {:d (java.util.Date. 999999999999999)}]))
      "is told by its place"))

(deftest keys-no-order-is-known-of
  (is (= "{1 :a, 1.0 :b}" (data/printed (data/ordered {1.0 :b 1 :a}))) "none is lost")
  (is (= "{\"a\" 1, :b 2, nil 3}" (data/printed (data/ordered {:b 2 nil 3 "a" 1})))))

(deftest laid-out-by-its-parts
  (is (= (str "{:checks [{:expr \"" (str/join (repeat 60 "x")) "\", :is \"1\"}\n"
              "          {:expr \"b\", :is \"2\"}]\n"
              " :owner \"a.b\"}")
         (data/laid {:owner "a.b" :checks [{:expr (str/join (repeat 60 "x")) :is "1"} {:is "2" :expr "b"}]} 0))))

(def ^:private within "Data with maps and vectors to go into."
  (generators/recursive-gen #(generators/one-of [(generators/vector % 0 4) (generators/map (generators/elements [:a :b]) %)]) generators/small-integer))
(defn- paths "Where something is in `x`, all of it aside." [x]
  (for [[k v] (cond (map? x) x (vector? x) (map-indexed vector x)), p (cons [] (paths v))] (into [k] p)))

(defspec a-part-is-where-it-was-put 300
  (properties/for-all [x (generators/such-that (comp seq paths) within 100), n generators/nat, v generators/small-integer]
                      (let [p (nth (paths x) (mod n (count (paths x)))), y (data/with-parts x {p v})]
                        (and (= v (data/at y p))
                             (= x (data/with-parts y {p (data/at x p)}))
                             (= (assoc-in x p v) y)))))

(defspec many-parts-are-written-at-once 300
  (properties/for-all [xs (generators/vector generators/small-integer 1 8), gone (generators/set (generators/choose 0 7)), new (generators/map (generators/choose 0 7) generators/small-integer)]
                      (let [n (count xs), gone (filter #(< % n) gone), new (into {} (filter #(< (key %) n)) (apply dissoc new gone))]
                        (= (vec (keep-indexed (fn [i x] (when-not (some #{i} gone) (get new i x))) xs))
                           (data/with-parts xs (into (update-keys new vector) (map (fn [i] [[i] nil])) gone))))))
