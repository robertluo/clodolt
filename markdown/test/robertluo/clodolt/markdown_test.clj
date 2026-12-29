(ns robertluo.clodolt.markdown-test
  "Markdown files as sections, and back."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.markdown :as markdown]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.markdown)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private lines
  "What a made-up file is of: all that is, or looks like, a heading or a fence."
  ["# A" "## B" "### On `f`" "## A ##" "##  C" " # D" "#" "Title\n===" "```" "```clj" "````" "~~~" "    ```" "text" "" "  " "# E\r" "- # F" "``` `a`" "<!-- # G -->"])

(defn- made-up [^java.util.Random r]
  (let [pick (fn [xs] (nth xs (.nextInt r (count xs))))]
    (str (apply str (repeatedly (.nextInt r 12) #(str (pick lines) "\n"))) (pick ["" "# Z" "end" "\n"]))))

(deftest a-file-comes-back
  (let [r (java.util.Random. 11), files (repeatedly 4000 #(made-up r)), read-ones (keep (juxt identity markdown/read-text) files)]
    (is (= [] (remove (fn [[text sections]] (or (nil? sections) (= text (markdown/write-text sections)))) read-ones)))
    (testing "what stands before a heading has none, and is first or not at all"
      (is (every? (fn [[_ sections]] (every? #(= (pos? (:section/level %)) (contains? % :section/title)) sections)) read-ones))
      (is (every? (fn [[_ sections]] (every? (comp pos? :section/level) (rest sections))) read-ones)))
    (testing "in another order the sections are the same, each on its own lines"
      (let [whole (fn [s] (update s :section/text #(let [t (or % "")] (if (or (= "" t) (= \newline (last t))) t (str t "\n")))))]
        (is (= [] (for [[_ sections] read-ones
                        :let [[head & more] (when (seq sections) (if (zero? (:section/level (first sections))) sections (cons nil sections)))
                              turned (vec (remove nil? (cons head (reverse more))))]
                        :when (not= (map whole turned) (map whole (markdown/read-text (markdown/write-text turned))))]
                    turned)))))))
