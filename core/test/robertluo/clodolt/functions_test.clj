(ns robertluo.clodolt.functions-test
  "A function that is data: what it may be, and that it can only answer."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.functions :as functions]
            [robertluo.clodolt.toy :refer [refused]]))

(def ^:private many (vec (range 50)))
(defn- run [body & [x]] (functions/answer (functions/made (functions/text (list 'fn '[x] body)) 1) (or x {:a/n 1 :a/s #{"x"} :many many})))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.functions)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest it-answers
  (doseq [[body value] '[[(let [{:a/keys [n] :keys [b] :or {b 3}} x, [p & q] [1 2 3]] {:n (+ n b) :p p :q (vec q)}) {:n 4 :p 1 :q [2 3]}]
                         [(-> x (dissoc :many) (update :a/n inc) (assoc :c (case (:a/n x) 1 :one :other))) {:a/n 2 :a/s #{"x"} :c :one}]
                         [(map (fn [i] (* i i)) (filter odd? [1 2 3])) [1 9]]
                         [(loop [i 0] (if (< i 10) (recur (inc i)) i)) 10]
                         [(cond-> #{} (contains? (:a/s x) "x") (union #{1 2}) true (difference #{2})) #{1}]
                         [(apply str (interpose ", " (sort ["b" "a"]))) "a, b"]
                         [(->> (:many x) (map-indexed (fn [i y] (- y i))) (reduce +)) 0]
                         [((fn f [n] (if (zero? n) :done (f (dec n)))) 100) :done]
                         [#inst "2027-01-01" #inst "2027-01-01"]]]
    (is (= {:value value} (run body)) (pr-str body))))

(deftest what-fails-says-so
  (is (= {:error "Divide by zero"} (run '(/ 1 0))))
  (is (= {:error "It calls itself without end"} (run '((fn f [] (f))))))
  (doseq [body '[(loop [] (recur))
                 (reduce (fn [s _] (str s s)) "ab" (:many x))
                 (count (reduce (fn [s _] (concat s s)) [1] (:many x)))
                 (= (reduce (fn [s _] [s s]) [1] (:many x)) 1)
                 (reduce (fn [s _] {s s}) [1] (:many x))
                 ((fn f [[a & r]] (when a (f r) (f r))) (:many x))]]
    (is (= {:error "It does too much"} (run body)) (pr-str body)))
  (testing "each time it has all it may do"
    (let [f (functions/made "(fn [n] (loop [i 0] (if (< i n) (recur (inc i)) i)))" 1)]
      (is (= (repeat 5 {:value 40000}) (repeatedly 5 #(functions/answer f 40000)))))))

(deftest what-is-none-is-refused
  (doseq [body '[(.getBytes "x") (. "x" length) (.-a x) (String. "x") (new String) (Integer/parseInt "3") (System/exit 1) java.lang.System (rand) (slurp "f")
                 (clojure.core/slurp "f") (clojure.core/inc 1) (eval 1) (def y 1) (quote y) *ns* *out* (var inc) (try 1 (catch Exception e 1)) (throw 1) (set! y 1)
                 (import java.io.File) (require 1) (atom 1) (range) (repeat 1) (iterate inc 1) (with-meta {} {}) (resolve 1) (println 1) (for [i x] i) nope]]
    (refused #"Not a function that may be here" (run body)))
  (is (= {:value {}} (functions/answer (functions/made "(fn [x] ^{:tag (slurp \"f\")} {})" 1) 1)) "what is said of a form is not looked at")
  (doseq [text ["(fn [x] 1)" "(fn [a & b] 1)" "(fn ([a b] 1))" "inc" "(defn f [a b] 1)" ""]] (refused #"Not a function of 2" (functions/made text 2)))
  (doseq [text ["#(1)" "(fn [a b"]] (refused #"does not read" (functions/made text 2))))
