(ns robertluo.clodolt.git.commits-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.git.commits :as commits]))

(deftest examples
  (doseq [v (vals (ns-interns 'robertluo.clodolt.git.commits)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v args))))

(deftest what-no-project-holds
  (doseq [entry ["120000 blob 1\tl" "160000 commit 1\tsub" "100644 blob 1\t../x" "100644 blob 1\ta/.GIT/hooks/x"]]
    (is (= :unreadable (:type (try (commits/tree (str entry "\u0000")) (catch Exception e (ex-data e))))) entry)))

(defn- bring
  "`brought` of a history told as [[sha parents]], `start` being there as 0; those in
  `bad` do not read, and `torn` stops. A commit here is told by what it sits on."
  [history start bad & [torn]]
  (commits/brought (fn [{:keys [sha parents description]}]
                     (cond (bad sha) {:unreadable "bad"} (= torn sha) {:stop "torn"} :else {:commit [sha parents description]}))
                   {start 0} (into {} history) (for [[sha] history] {:sha sha :description sha})))

(deftest libraries-that-could-not-be-told
  (is (= #{"deps.edn: no"} (:unread (commits/brought (fn [{:keys [sha]}] {:commit sha :unread ["deps.edn: no"]})
                                                     {"0" 0} {"a" ["0"] "b" ["a"]} [{:sha "a"} {:sha "b"}])))))

(deftest which-become-what
  (testing "one after the other"
    (is (= {"0" 0 "a" ["a" [0] "a"] "b" ["b" [["a" [0] "a"]] "b"]} (:at (bring [["a" ["0"]] ["b" ["a"]]] "0" #{})))))
  (testing "a merge sits on both, one of a line from before the start on what is here"
    (let [{:keys [at]} (bring [["a" ["0"]] ["b" ["0"]] ["2" ["3"]] ["f" ["a" "b"]] ["1" ["f" "2"]]] "0" #{})]
      (is (= [(at "a") (at "b")] (second (at "f"))))
      (is (= [(at "f")] (second (at "1"))))
      (is (not (contains? at "2")))))
  (testing "what does not read is stood for by who comes after, on what is before it"
    (let [{:keys [at passed]} (bring [["a" ["0"]] ["d" ["a"]] ["e" ["d"]] ["b" ["e"]] ["c" ["b"]]] "0" #{"d" "e"})]
      (is (= {"d" "bad" "e" "bad"} passed))
      (is (= [(at "a")] (second (at "b"))))
      (is (re-find #"^b\n\nStands for Git's \w too, .*\n\nStands for Git's \w too" (peek (at "b"))))
      (is (= "c" (peek (at "c"))) "once")))
  (testing "one that stopped holds up who is after it, and no other branch"
    (let [history [["a" ["0"]] ["b" ["a"]] ["c" ["b"]] ["e" ["a"]] ["2" ["3"]]]
          {:keys [at stopped] :as r} (bring history "0" #{} "b")
          there {"main" "c" "other" "e" "old" "2"}, tips (commits/tips r (into {} history) there), failing (commits/failing r there {} 1)]
      (is (= {"b" ["b" "torn"] "c" ["b" "torn"]} stopped))
      (is (= {"main" (at "a") "other" (at "e")} tips) "a branch is at the last that is here")
      (is (= {"main" {:commit "b" :why "torn" :since 1}} failing))
      (is (= ["old"] (keys (commits/older tips there failing)))))))
