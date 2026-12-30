(ns robertluo.clodolt.web.compared-test
  "Two values and what differs in them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.compared :as compared]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.compared)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(defn- text [xs] (apply str (map #(if (vector? %) (apply str (rest %)) %) xs)))
(defn- marked [xs] (vec (for [x xs :when (and (vector? x) (not= :span.same (first x)))] (second x))))

(deftest what-is-large
  (let [m (into {} (for [i (range 60)] [(keyword (str "key" i)) {:n i :said (str "value " i)}]))
        [a b] (compared/shown (pr-str m) (pr-str (-> m (assoc-in [:key7 :n] 8) (dissoc :key9) (assoc :new [1]))))]
    (is (= [#{"7" ":key9 {:n 9, :said \"value 9\"}"} #{"8" ":new [1]"}] [(set (marked a)) (set (marked b))]))
    (is (every? compared/shortened? [a b]))
    (is (every? #(< (count (str/split-lines (text %))) 12) [a b]) "what is the same is left out")
    (is (= m (read-string (compared/whole (pr-str m)))) "but not of the whole"))
  (testing "in time"
    (let [xs (vec (range 4000)), start (System/nanoTime)]
      (is (= [["-1"] ["-2"]] (map marked (compared/shown (pr-str (assoc xs 2000 -1)) (pr-str (assoc xs 2000 -2))))))
      (is (some? (compared/shown (pr-str xs) (pr-str (vec (reverse xs))))))
      (is (< (/ (- (System/nanoTime) start) 1e9) 5)))))

(deftest two-of-anything
  (let [r (java.util.Random. 11)
        pick (fn [xs] (nth xs (.nextInt r (count xs))))
        value (fn value [depth]
                (let [n (.nextInt r 5), some-of #(repeatedly n (fn [] (value (dec depth))))]
                  (case (if (zero? depth) 0 (.nextInt r 6))
                    (0 1) (pick [1 1.0 1/2 \a "a" "b \" c" 'x :k :p/k nil true (java.util.UUID. 0 1)])
                    2 (vec (some-of)) 3 (apply list (some-of)) 4 (set (some-of))
                    5 (zipmap (some-of) (some-of)))))
        pairs (repeatedly 5000 #(let [a (value 3)] [a (if (.nextBoolean r) (value 3) a)]))]
    (doseq [[a b] pairs, :let [[x y :as told] (compared/shown (pr-str a) (pr-str b))]]
      (is (= a (read-string (compared/whole (pr-str a)))))
      (when told
        (is (not= a b))
        (is (seq (concat (marked x) (marked y))) (pr-str a b))
        (when-not (some compared/shortened? told)
          (is (= [a b] [(read-string (text x)) (read-string (text y))])))))))
