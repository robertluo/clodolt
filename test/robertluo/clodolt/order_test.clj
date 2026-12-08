(ns robertluo.clodolt.order-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.order :as order]))

(defn- valid? [k] (and (seq k) (re-matches #"[0-9A-Za-z]+" k) (not (str/ends-with? k "0"))))
(defn- ascending? [ks] (every? (fn [[a b]] (neg? (compare a b))) (partition 2 1 ks)))

(deftest spread
  (doseq [n [0 1 2 61 62 63 1000 5000]]
    (let [ks (order/spread n)]
      (is (= n (count ks)))
      (is (every? valid? ks))
      (is (ascending? ks))))
  (is (= 1 (count (first (order/spread 30)))) "few keys are one digit"))

(deftest between
  (testing "between any two keys, and at either end"
    (let [ks (order/spread 70)]
      (doseq [[a b] (partition 2 1 (concat [nil] ks [nil]))
              :let [k (order/between a b)]]
        (is (valid? k))
        (is (ascending? (remove nil? [a k b]))))))
  (testing "repeated insertion at the same place stays ordered"
    (doseq [[a b] [["V" "W"] ["1" "11"] [nil "1"] ["z" nil] ["0z" "1"]]]
      (let [ks (loop [ks [a b], i 0]
                 (if (= i 60) ks (recur (let [[x y] (take-last 2 ks)] (conj (pop ks) (order/between x y) y)) (inc i))))]
        (is (ascending? (remove nil? ks)))
        (is (every? valid? (remove nil? ks))))))
  (is (thrown? Exception (order/between "b" "a"))))

(deftest keep-or-fill
  (let [ks (order/spread 5)]
    (is (= ks (order/keep-or-fill ks)) "unchanged order keeps every key")
    (is (= (order/spread 3) (order/keep-or-fill [nil nil nil])) "all new: spread")
    (let [inserted (order/keep-or-fill (concat (take 2 ks) [nil nil] (drop 2 ks)))]
      (is (ascending? inserted))
      (is (every? valid? inserted))
      (is (= (concat (take 2 ks) (drop 2 ks)) (concat (take 2 inserted) (drop 4 inserted))) "existing keys stay"))
    (let [moved (order/keep-or-fill [(nth ks 3) (nth ks 0) (nth ks 1)])]
      (is (ascending? moved) "a key out of order is replaced")
      (is (= (nth ks 3) (first moved))))))
