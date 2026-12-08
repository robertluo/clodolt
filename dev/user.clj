(ns user
  (:require [robertluo.clodolt.db :as db]
            [robertluo.clodolt.unit :as unit]
            [robertluo.clodolt.view :as view]))

(comment
  (-> (slurp "src/clodolt/unit.clj") unit/parse view/render println)
  ;; requires `devenv up` running
  (def ds (db/datasource))
  (db/dolt-version ds))
