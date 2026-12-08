(ns robertluo.clodolt.db
  "Connection to the Dolt sql-server started by `devenv up`."
  (:require [clojure.string]
            [next.jdbc :as jdbc]))

(defn- env [k default]
  (or (System/getenv k) default))

(defn database-name
  "The configured database. `name/branch` addresses one of its branches."
  []
  (env "DOLT_DATABASE" "clodolt"))

(defn db-spec
  "Connection spec for database `dbname` (the configured one by default; nil
  for the server without a database). `dbname/branch` connects to a branch."
  ([] (db-spec (database-name)))
  ([dbname]
   (cond-> {:dbtype   "mysql"
            :host     (env "DOLT_HOST" "127.0.0.1")
            :port     (parse-long (env "DOLT_PORT" "3307"))
            :user     (env "DOLT_USER" "root")
            :password ""
            :useSSL   false
            :allowPublicKeyRetrieval true
            ;; batched inserts become multi-row inserts
            :rewriteBatchedStatements true}
     dbname (assoc :dbname dbname))))

(defn datasource
  ([] (jdbc/get-datasource (db-spec)))
  ([dbname] (jdbc/get-datasource (db-spec dbname))))

(defn root-name
  "The name of the database `ds` connects to, without a branch or revision."
  [ds]
  (-> (jdbc/execute-one! ds ["SELECT DATABASE() AS d"]) :d str (clojure.string/split #"/") first))

(defn recreate-database!
  "Drops database `dbname`, and its operation log, if they exist and creates
  it empty. For tests."
  [dbname]
  (let [ds (datasource nil)]
    (jdbc/execute! ds [(str "DROP DATABASE IF EXISTS `" dbname "_ops`")])
    (jdbc/execute! ds [(str "DROP DATABASE IF EXISTS `" dbname "`")])
    (jdbc/execute! ds [(str "CREATE DATABASE `" dbname "`")])))

(defn dolt-version
  "Returns the version string reported by the Dolt server."
  [ds]
  (-> (jdbc/execute-one! ds ["SELECT dolt_version() AS v"]) vals first))
