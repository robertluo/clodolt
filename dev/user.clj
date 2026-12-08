(ns user
  (:require [clodolt.db :as db]))

(comment
  ;; requires `devenv up` running
  (def ds (db/datasource))
  (db/dolt-version ds))
