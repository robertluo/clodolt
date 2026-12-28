(ns robertluo.clodolt.runtime.loader.examples-test
  (:require [clojure.test :refer [are deftest is]]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [sg.flybot.lasagna.pattern :refer [match-fn]]))

(defrecord Point [x])

(defn- result [f examples] (examples/result f (fn [t] {:type (.getName (class t)) :message (ex-message t)}) examples))
(defn- holds? "Whether what is `expected` is matched by `value`." [expected value] (:passed? (result (constantly value) {[] expected})))

#_{:clj-kondo/ignore [:unresolved-symbol]}
(deftest what-matches
  (are [expected value] (holds? expected value)
    1 1, nil nil, 'x 'x, :a :a, #{1} #{1}, '(?x) '(?x), "a" "a"
    odd? 1, #(= 2 (count %)) [1 2], #"b+" "abbc"
    [1 odd?] [1 3], [1 [odd?]] '(1 (3)), (list 1 odd?) [1 3], [] []
    {:a odd?} {:a 1 :b 2}, {:a {:b [nil? string?]}} {:a {:b [nil "x"]}}, {} {}
    {'?x 1} '{?x 1}, {[1 '?y] 1} '{[1 ?y] 1}, {:a nil} {}
    (->Point 1) (->Point 1), {:x 1} (->Point 1)
    (match-fn {:a ?x :b ?x} true) {:a 1 :b 1})
  (are [expected value] (not (holds? expected value))
    1 2, 1 1.0, nil false, #{1} #{1 2}, #{1} 1, :a {:a 1}
    odd? 2, #(.foo %) 1, odd? nil, #"b" "ac", #"b" :b, #"b" nil
    [1 odd?] [1 2], [1] [1 2], [1 2] [1], [1] #{1}, [] #{}, [] nil, [] [1], [1] {1 2}, [\a] "a"
    {:a odd?} {:a 2}, {:a odd?} {}, {} {:a 1}, {} nil, {:a nil?} nil, {:a 1} [[:a 1]], {0 1} [1], {'?x 1} '{?x 2}, {'?x 1} {}, {:a 1} (sorted-map "a" 1)
    (->Point 1) (->Point 2), (->Point 1) {:x 1}
    ;; what it answers for no match is no nil
    (match-fn {:a ?x :b ?x} true) {:a 1 :b 2}, {:c (match-fn {:a 1} true)} {:c {:a 2}}))

(deftest what-is-told
  (is (= {:passed? true :assertions 2 :failures []} (result inc {[1] 2, [2] odd?})))
  (is (= {:passed? true :assertions 0 :failures []} (result inc {})))
  (is (= {:passed? false :assertions 3
          :failures [{:arguments "[1 [2]]" :expected "[1 {:a clojure.core/odd?}]" :actual "[1 {:a 2, :b 3}]" :path "[1 :a]" :found "2"}
                     {:arguments "[0]" :expected "0" :actual "[1 {:a 2, :b 3}]"}]}
         (result (constantly [1 {:a 2 :b 3}]) (array-map [1 [2]] [1 {:a odd?}], [0] 0, [2] vector?))))
  (is (= ["Arguments are given in a vector"] (map :message (:failures (result inc {1 2}))))))

(deftest what-is-thrown
  (let [divide (fn [n] (/ 1 n)), thrown {:type "java.lang.ArithmeticException" :message "Divide by zero"}]
    (is (= {:passed? true :assertions 1 :failures [] :threw [(assoc thrown :arguments "[0]")]} (result divide {[0] #(instance? ArithmeticException %)})))
    (is (= {:passed? true :assertions 1 :failures [] :threw [(assoc thrown :arguments "[0]")]} (result divide {[0] some?})) "a loose predicate, which is told")
    (doseq [expected [nil 1 {} {:message "Divide by zero"} [] #"Divide" #(instance? NullPointerException %)]]
      (is (= [{:arguments "[0]" :thrown thrown}] (map #(dissoc % :expected) (:failures (result divide {[0] expected})))) (pr-str expected)))
    (is (= [[:thrown "[0 1]"]] (map (juxt (comp first keys #(select-keys % [:thrown])) :arguments) (:failures (result divide {[0 1] 1})))) "it does not take these")))
