(ns robertluo.clodolt.db-test
  "How a database is kept, as far as that is logic."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.db]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.db)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))
