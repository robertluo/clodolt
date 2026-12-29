(ns robertluo.clodolt.db-test
  "How databases are kept, as far as that is logic."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]))

(deftest the-examples-hold
  (doseq [n '[robertluo.clodolt.db robertluo.clodolt.registry], v (vals (ns-interns n)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest what-is-refused
  (is (thrown-with-msg? Exception #"There is a database b already" (db/free ["a" "b"] ["b" "c"])))
  (is (thrown-with-msg? Exception #"not a server" (registry/parts "r" {:commit 1 :files {}}))))
