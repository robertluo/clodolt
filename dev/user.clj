(ns user
  (:require [datahike.api :as d]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.view :as view]))

(comment
  (def g (graph/build [{:path "core/src/robertluo/clodolt/unit.clj"
                        :text (slurp "core/src/robertluo/clodolt/unit.clj")}]))
  (println (view/render g (key (first (:files g)))))
  ;; the code of a change is a database value
  (def repo (clodolt/repo))
  (d/q '[:find ?ns ?name
         :where [?v :var/name "load-graph"] [?u :unit/uses ?v] [?u :unit/var ?w]
         [?w :var/name ?name] [?w :var/ns ?n] [?n :ns/name ?ns]]
       (clodolt/database repo "main")))
