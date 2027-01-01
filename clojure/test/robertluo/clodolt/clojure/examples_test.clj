(ns robertluo.clodolt.clojure.examples-test
  "The examples that functions of this component give of themselves."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.layout]
            [robertluo.clodolt.clojure.libraries]
            [robertluo.clodolt.clojure.merge]
            [robertluo.clodolt.clojure.move]
            [robertluo.clodolt.clojure.unused]
            [robertluo.clodolt.clojure.excerpt]
            [robertluo.clodolt.clojure.sync]))

(deftest the-examples-hold
  (doseq [n '[robertluo.clodolt.clojure.branches robertluo.clodolt.clojure.edit robertluo.clodolt.clojure.text robertluo.clodolt.clojure.graph robertluo.clodolt.clojure.idle robertluo.clodolt.clojure.layout robertluo.clodolt.clojure.libraries robertluo.clodolt.clojure.lists
              robertluo.clodolt.clojure.merge
              robertluo.clodolt.clojure.platforms robertluo.clodolt.clojure.reach robertluo.clodolt.clojure.requires robertluo.clodolt.clojure.sync
              robertluo.clodolt.clojure.twins]
          v (vals (ns-interns n)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))
