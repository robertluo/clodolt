(ns robertluo.clodolt.db
  "Connection to the Dolt sql-server started by `devenv up`."
  (:require [next.jdbc :as jdbc]))

(defn- env [k default]
  (or (System/getenv k) default))

(defn db-spec []
  {:dbtype   "mysql"
   :host     (env "DOLT_HOST" "127.0.0.1")
   :port     (parse-long (env "DOLT_PORT" "3307"))
   :dbname   (env "DOLT_DATABASE" "clodolt")
   :user     (env "DOLT_USER" "root")
   :password ""
   :useSSL   false
   :allowPublicKeyRetrieval true})

(defn datasource []
  (jdbc/get-datasource (db-spec)))

(defn dolt-version
  "Returns the version string reported by the Dolt server."
  [ds]
  (-> (jdbc/execute-one! ds ["SELECT dolt_version() AS v"]) vals first))
