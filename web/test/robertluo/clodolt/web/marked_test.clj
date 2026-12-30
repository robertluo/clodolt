(ns robertluo.clodolt.web.marked-test
  "Markdown as it is shown."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.web.marked :as marked]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.marked)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(defn- said "The words of hiccup `x`, in order." [x]
  (cond (string? x) (re-seq #"[a-z]+" x) (map? x) nil (coll? x) (mapcat said (if (keyword? (first x)) (rest x) x))))

(deftest nothing-written-is-lost
  (let [r (java.util.Random. 7)
        pieces ["a" "b c" "word" "*" "**" "_" "`" "``" "\n" "\n" "\n\n" "- " "1. " "2) " "  " "    " "> " "# " "```\n" "|" "|-|-|\n" "\\" "[x](" "https://y.z/" ")" "<" "---\n" "   - "]
        texts (repeatedly 20000 #(apply str (repeatedly (inc (.nextInt r 14)) (fn [] (nth pieces (.nextInt r (count pieces)))))))
        ;; the word after a fence names a language, a link's address is no text
        plain (fn [t] (not (re-find #"```|~~~|\]\(" t)))]
    (is (= [] (take 3 (remove (fn [t] (= (vec (said t)) (vec (said (marked/blocks t))))) (filter plain texts)))))
    (is (every? vector? (map marked/blocks texts)))
    (is (vector? (marked/blocks (str/join (repeat 20000 "*a `b_ ")))) "a long line of marks that mark nothing")))
