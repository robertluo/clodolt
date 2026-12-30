(ns robertluo.clodolt.paragraphs-test
  "Two sides of a text, merged by its blocks."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.paragraphs :as paragraphs]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.paragraphs)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest what-is-in-a-text
  (let [text "Intro:\n- one\n- two\n\n```clj\n(a)\n\n(b)\n```\n\n| x | y |\n|---|---|\n| 1 | 2 |\n\nEnd.\n"
        as #(reduce (fn [s [a b]] (str/replace s a b)) text %)
        both (fn [o t] (paragraphs/merged text (as o) (as t)))]
    (testing "items, rows, and paragraphs beside each other"
      (is (= (as {"one" "1" "two" "2"}) (both {"one" "1"} {"two" "2"})))
      (is (= (as {"| 1 | 2 |" "| 1 | 3 |\n| 4 | 5 |"}) (both {"| 1 | 2 |" "| 1 | 3 |"} {"| 1 | 2 |\n" "| 1 | 2 |\n| 4 | 5 |\n"})))
      (is (= (as {"| 1 | 2 |" "| 1 | 2 |\n| 3 | 4 |\n| 5 | 6 |"}) (both {"| 1 | 2 |" "| 1 | 2 |\n| 3 | 4 |"} {"| 1 | 2 |" "| 1 | 2 |\n| 5 | 6 |"}))
          "a table stays one"))
    (testing "what is fenced is one"
      (is (nil? (both {"(a)" "(a 1)"} {"(b)" "(b 1)"})))
      (is (= (as {"(a)" "(a 1)" "End." "The end."}) (both {"(a)" "(a 1)"} {"End." "The end."}))))
    (testing "one taken out and written is for someone to say"
      (is (nil? (both {"- one\n" ""} {"one" "1"})))
      (is (nil? (both {"- one\n- two\n" ""} {"- two" "- more\n- two"})) "or added to"))))

(defn- pick [^java.util.Random r n] (.nextInt r (int n)))
(defn- one-of [r xs] (nth xs (pick r (count xs))))
(defn- made-up
  "Blocks `xs` with up to three things done: one taken out, written anew, moved, or added."
  [r xs tag]
  (reduce (fn [xs i]
            (let [n (count xs), at (when (pos? n) (pick r n)), without #(into (subvec xs 0 at) (subvec xs (inc at)))
                  put (fn [xs x] (let [k (pick r (inc (count xs)))] (into (conj (subvec xs 0 k) x) (subvec xs k))))
                  new-one (str (one-of r ["" "- " "| " "```\n"]) tag i)
                  new-one (cond-> new-one (str/starts-with? new-one "```") (str "\n\n```"))]
              (case (if at (pick r 4) 3) 0 (without) 1 (assoc xs at new-one) 2 (put (without) (xs at)) 3 (put xs new-one))))
          xs (range (pick r 4))))

(deftest made-up-ones
  (let [r (java.util.Random. 7), merged paragraphs/merged, seen (volatile! {})]
    (dotimes [_ 5000]
      (let [bs (mapv #(str (one-of r ["" "- " "| "]) "b" %) (range (inc (pick r 6))))
            [os ts] [(made-up r bs "o") (made-up r bs "t")]
            text (fn [xs] (str (str/join (one-of r ["\n\n" "\n\n\n"]) xs) "\n"))
            [b o t] (map text [bs os ts]), m (merged b o t)
            of (fn [s] (:blocks (#'paragraphs/blocks s))), [b? o? t?] (map set [bs os ts])]
        (vswap! seen update (some? m) (fnil inc 0))
        (assert (= [o t] [(merged b o b) (merged b b t)]) (pr-str b o t))
        (assert (= o (merged b o o)) (pr-str b o))
        (assert (= (some? m) (some? (merged b t o))) (pr-str b o t))
        ;; what either added is there, what either took out is not, and nothing twice
        (when m
          (assert (= (set (concat (filter #(or (t? %) (not (b? %))) os) (filter #(or (o? %) (not (b? %))) ts))) (set (of m))) (pr-str b o t m))
          (assert (apply distinct? nil (of m)) (pr-str b o t m)))))
    (is (every? #(< 500 (get @seen % 0)) [true false]) "both are met")))
