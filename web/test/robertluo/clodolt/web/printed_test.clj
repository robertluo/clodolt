(ns robertluo.clodolt.web.printed-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.printed :as printed]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.printed)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " (pr-str args)))))

(def ^:private long-line (str/join " " (repeat 40 "word")))

(deftest what-is-big-is-in-parts
  (let [inner (pr-str {:cases [{:expr "((match-fn [?a]) [1])" :about long-line}]})
        {:keys [brief items text]} (printed/of-text (pr-str (array-map :owner "a.b" :evidence {:witness inner})))
        part (fn [items label] (printed/of-part (some (fn [[l x]] (when (= label l) x)) items)))]
    (is (= ["{:owner :evidence}" nil] [brief text]) "data printed, by its keys")
    (is (= {:text "a.b"} (part items ":owner")))
    (testing "and data printed within it"
      (let [witness (part (:items (part items ":evidence")) ":witness")
            case-1 (part (:items (part (:items witness) ":cases")) "1")]
        (is (= "{:cases}" (:brief witness)))
        (is (= {:text "((match-fn [?a]) [1])"} (part (:items case-1) ":expr")))
        (is (= {:text long-line} (part (:items case-1) ":about")) "prose is as it was written"))))
  (testing "code is not taken apart"
    (let [code (str "(let [x 1]\n  (str \"" long-line "\"))")]
      (is (= {:code code} (printed/of-text code)))))
  (testing "a text of pages is known by its first line"
    (let [pages (str "\nWhy\n" (str/join "\n" (repeat 20 long-line)))]
      (is (= {:brief "Why …" :text pages} (printed/of-text pages)))
      (is (= {:text long-line} (printed/of-text long-line)))))
  (is (= {:text (str "{:a " long-line)} (printed/of-text (str "{:a " long-line))) "what is not whole is text"))
