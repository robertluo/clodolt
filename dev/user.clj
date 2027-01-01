(ns user
  (:require [datahike.api :as d]
            [robertluo.clodolt :as clodolt]))

(comment
  (def conn (clodolt/connect))
  (def db (clodolt/db conn))
  (clodolt/pull db '{:changes ?cs})
  (println ('t (clodolt/pull db {:files/text {{:change/id (:change/id (clodolt/change db "main"))
                                               :file/path "clojure/src/robertluo/clodolt/clojure/unit.clj"} '?t}})))
  ;; the code of a change is a database value
  (d/q '[:find ?ns ?name
         :where [?v :var/name "load-graph"] [?u :unit/uses ?v] [?u :unit/var ?w]
         [?w :var/name ?name] [?w :var/ns ?n] [?n :ns/name ?ns]]
       (clodolt/code db "main")))
