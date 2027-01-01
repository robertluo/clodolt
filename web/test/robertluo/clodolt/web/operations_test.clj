(ns robertluo.clodolt.web.operations-test
  "What the operation log says."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.web.operations]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.operations)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))
