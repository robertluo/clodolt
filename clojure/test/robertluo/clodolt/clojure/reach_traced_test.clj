(ns robertluo.clodolt.clojure.reach-traced-test
  "That tests run nothing that is not said to be reached: some of this component's
  are run, each function telling when it is called. A result kept for code that is not all of
  what ran would be wrong unseen."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.traced :as traced]))

(def ^:private tests
  '[robertluo.clodolt.clojure.affected-test robertluo.clodolt.clojure.excerpt-test robertluo.clodolt.clojure.branches-test robertluo.clodolt.clojure.move-test
    robertluo.clodolt.clojure.regroup-test robertluo.clodolt.clojure.twins-test robertluo.clodolt.clojure.unused-test])

(deftest nothing-runs-that-is-not-reached
  (let [{:keys [untold calls]} (traced/traced ["src" "test" "samples"] tests)]
    (is (= {} untold))
    (is (< 300 calls) "they did run")))
