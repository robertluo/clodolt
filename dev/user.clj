(ns user
  (:require [robertluo.clodolt.db :as db]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.view :as view]))

(comment
  (def g (graph/build [{:path "src/robertluo/clodolt/unit.clj"
                        :text (slurp "src/robertluo/clodolt/unit.clj")}]))
  (println (view/render g (key (first (:files g)))))
  ;; requires `devenv up` running
  (def ds (db/datasource))
  (db/dolt-version ds))
