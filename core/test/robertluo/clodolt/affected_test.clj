(ns robertluo.clodolt.affected-test
  "What a change affects, with what is no code. What is told of the code is the
  clojure component's; decisions, platforms and things of a project's own kinds
  have tests where they are."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.graphs :as graphs]))

(deftest what-a-change-affects
  (let [s (graphs/start {"NOTES" "notes\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"
                         "test/a/core_test.clj" "(ns a.core-test\n  (:require [a.core :as c]\n            [clojure.test :refer [deftest is]]))\n\n(deftest runs (is (= 2 (c/run 1))))\n"})
        g (graphs/at s "main"), helper (graphs/unit-id g "a.util" "helper")
        after (fn [& edits]
                (let [[s {:keys [x]}] (graphs/does s (into [[:changes nil {:change/id :x :change/parents ["main"]}]] edits))]
                  (affected/affected g (graphs/at s x))))]
    (is (= {:changed [] :direct [] :reached [] :tests [] :decisions [] :entities []} (after) (affected/affected g g)) "nothing, when nothing is done")
    (testing "a definition written"
      (is (= {:changed [{:in {:definition/id helper} :name "a.util/helper" :file "src/a/util.clj" :how #{:body}}]
              :direct [{:in {:definition/id (graphs/unit-id g "a.core" "run")} :name "a.core/run" :file "src/a/core.clj" :uses ["a.util/helper"]}]
              :reached ["a.core-test/runs"] :tests ["a.core-test"] :decisions [] :entities []}
             (update (after (graphs/code :x helper "(defn helper [x] (+ 1 x))")) :reached (partial map :name)))))
    (testing "a var renamed"
      (is (= [[#{:renamed}] [] []] (let [r (after [:vars {:change/id :x :var/id (graphs/var-id g "a.util" "helper")} {:var/name "assist"}])] [(map :how (:changed r)) (:direct r) (:tests r)]))))
    (testing "another file"
      (is (= [{:in {:asset/path "NOTES"} :name "NOTES" :file "NOTES" :how #{:body}}]
             (:changed (after [:assets {:change/id :x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}])))))))
