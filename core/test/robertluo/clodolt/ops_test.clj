(ns robertluo.clodolt.ops-test
  "That operations are connected to a database: stored, read back, one at a time.
  What they do is tested in `changes-test`."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]))

(deftest operations-are-stored
  (let [dbname "clodolt_ops_test"
        repo {:conn (do (db/drop! dbname) (ops/open dbname)) :immutable #{"main"}}
        told (fn [] (let [s (ops/state (:conn repo))]
                      [(changes/heads s) (changes/log s #{"main"}) (map #(dissoc % :time) (force (:ops s)))]))
        {:keys [change]} (history/new! repo ["main"] {:description "A change"})]
    (run! deref (mapv #(future (history/set-branch! repo (str "b" %) change)) (range 4)))
    (history/describe! repo change "Described")
    (let [before (told)]
      (.clear ^java.util.Map @#'ops/stored)
      (is (= before (told)) "read from the database, it is what it was")
      (is (= #{"main" "b0" "b1" "b2" "b3"} (set (keys (first before)))) "none was lost to another")
      (is (= [:describe :branch :branch :branch :branch :new :init] (map :kind (last before)))))))
