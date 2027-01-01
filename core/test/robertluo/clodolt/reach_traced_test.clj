(ns robertluo.clodolt.reach-traced-test
  "That tests run nothing that is not said to be reached: some of this component's
  are run, each function telling when it is called. A result kept for code that is not all of
  what ran would be wrong unseen."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.traced :as traced]))

(def ^:private tests
  '[robertluo.clodolt.affected-test robertluo.clodolt.api.edits-test robertluo.clodolt.api.reads-test robertluo.clodolt.api.views-test
    robertluo.clodolt.changes-test robertluo.clodolt.checkout-test robertluo.clodolt.exchange-test robertluo.clodolt.findings-test
    robertluo.clodolt.layout-test robertluo.clodolt.merge-test robertluo.clodolt.move-test robertluo.clodolt.roles-test
    robertluo.clodolt.rules-test robertluo.clodolt.things-test robertluo.clodolt.writes-test])

(deftest nothing-runs-that-is-not-reached
  (let [{:keys [untold calls]} (traced/traced ["src" "test" "../clojure/src" "../clojure/samples"] tests)]
    (is (= {} untold))
    (is (< 1000 calls) "they did run")))
