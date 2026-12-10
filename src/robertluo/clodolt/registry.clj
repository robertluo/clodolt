(ns robertluo.clodolt.registry
  "The projects a CloDolt server serves, and who may do what in each: a
  Dolt database of its own (`clodolt_registry` by default, or
  CLODOLT_REGISTRY), so every change to it is a commit.

  A project is one database: its code, its files and its history. Its
  operation log is `<database>_ops`. People hold a role in a project, a
  grant: :reader, :member or :admin. Server admins create projects; a
  project's admin manages its grants and may delete it. Deleting hides a
  project, grants and all, until a server admin restores it or purges it,
  which drops its databases.

  Users are names: who a request is from is the application's to say."
  (:require [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]))

(def ^:private tables
  ["CREATE TABLE IF NOT EXISTS projects (
      name VARCHAR(64) PRIMARY KEY,
      db VARCHAR(64) NOT NULL UNIQUE,
      description TEXT NOT NULL,
      created DATETIME(6) NOT NULL,
      deleted DATETIME(6) NULL)"
   "CREATE TABLE IF NOT EXISTS grants (
      project VARCHAR(64) NOT NULL,
      user VARCHAR(255) NOT NULL,
      role VARCHAR(16) NOT NULL,
      PRIMARY KEY (project, user))"
   "CREATE TABLE IF NOT EXISTS server_admins (user VARCHAR(255) PRIMARY KEY)"])

(defn open
  "A handle on the registry in database `:db` (CLODOLT_REGISTRY, or
  clodolt_registry), made if missing. `:immutable` is given to every
  project's repo (see `robertluo.clodolt/repo`)."
  ([] (open {}))
  ([{:keys [db immutable] :or {immutable #{"main"}}}]
   (let [db (or db (System/getenv "CLODOLT_REGISTRY") "clodolt_registry")
         server (db/datasource nil)]
     (jdbc/execute! server [(str "CREATE DATABASE IF NOT EXISTS `" db "`")])
     (let [ds (db/datasource db)]
       (doseq [t tables] (jdbc/execute! ds [t]))
       (when (seq (jdbc/execute! ds ["SELECT 1 FROM dolt_status LIMIT 1"]))
         (jdbc/execute! ds ["CALL DOLT_COMMIT('-Am', 'CloDolt registry')"]))
       {:db db :ds ds :server server :immutable (set immutable) :repos (atom {})}))))

(defn- q [reg sql-params]
  (jdbc/execute! (:ds reg) sql-params {:builder-fn rs/as-unqualified-lower-maps}))

(defn- write!
  "Runs `statements` ([sql & params] each) in one transaction, committed
  to the registry's history as `message`."
  [reg message statements]
  (jdbc/with-transaction [tx (:ds reg)]
    (doseq [s statements] (jdbc/execute! tx s))
    (jdbc/execute! tx ["CALL DOLT_COMMIT('-Am', ?, '--allow-empty')" message])))

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

;; ---------------------------------------------------------------------------
;; Reading

(defn- date [^java.time.LocalDateTime t]
  (some-> t (.toInstant java.time.ZoneOffset/UTC) java.util.Date/from))

(defn- project-of [r]
  {:name (:name r) :db (:db r) :description (:description r)
   :created (date (:created r)) :deleted? (some? (:deleted r))})

(defn projects
  "Every project, deleted ones too: [{:name :db :description :created
  :deleted?}], by name."
  [reg]
  (mapv project-of (q reg ["SELECT * FROM projects ORDER BY name"])))

(defn project
  "Project `name`, deleted or not, or nil."
  [reg name]
  (some-> (first (q reg ["SELECT * FROM projects WHERE name = ?" name])) project-of))

(defn server-admins [reg]
  (mapv :user (q reg ["SELECT user FROM server_admins ORDER BY user"])))

(defn server-admin? [reg user]
  (boolean (and user (seq (q reg ["SELECT 1 FROM server_admins WHERE user = ?" user])))))

(defn visible
  "The projects `user` holds a role in, deleted ones aside: {name role}."
  [reg user]
  (if-not user
    {}
    (into {} (for [r (q reg ["SELECT g.project, g.role FROM grants g JOIN projects p ON p.name = g.project
                              WHERE g.user = ? AND p.deleted IS NULL" user])]
               [(:project r) (keyword (:role r))]))))

(defn role-of
  "The role `user` holds in project `name`, or nil."
  [reg user name]
  (get (visible reg user) name))

(defn grants
  "Who holds a role in project `name`: [{:user :role}], by user."
  [reg name]
  (mapv (fn [r] {:user (:user r) :role (keyword (:role r))})
        (q reg ["SELECT user, role FROM grants WHERE project = ? ORDER BY user" name])))

(defn repo
  "The repo of live project `name` (as `robertluo.clodolt/repo` makes
  one), or nil."
  [reg name]
  (when-let [{:keys [db deleted?]} (project reg name)]
    (when-not deleted?
      (or (get @(:repos reg) db)
          (get (swap! (:repos reg) assoc db {:db db :ds (db/datasource db) :immutable (:immutable reg)}) db)))))

;; ---------------------------------------------------------------------------
;; Server admins

(defn add-server-admin! [reg user]
  (when-not (server-admin? reg user)
    (write! reg (str "Server admin " user) [["INSERT INTO server_admins (user) VALUES (?)" user]])))

(defn remove-server-admin! [reg user]
  (when (server-admin? reg user)
    (write! reg (str "No longer server admin: " user) [["DELETE FROM server_admins WHERE user = ?" user]])))

;; ---------------------------------------------------------------------------
;; Projects

(defn- database-exists? [reg db]
  (seq (jdbc/execute! (:server reg) ["SELECT 1 FROM information_schema.schemata WHERE schema_name = ?" db])))

(defn- holds-graph?
  "Whether database `db` has a CloDolt graph's tables: an empty project's
  graph holds no rows yet."
  [db]
  (try (jdbc/execute! (db/datasource db) ["SELECT 1 FROM files, units LIMIT 0"]) true
       (catch java.sql.SQLException _ false)))

(defn- valid-name? [s] (boolean (and (string? s) (re-matches #"[a-z][a-z0-9_-]{0,47}" s))))

(defn create!
  "Creates project `name` in database `database` (`name` by default),
  `admin` its first admin, on behalf of `by`. A database that exists is
  taken as it is when it holds a CloDolt graph; one that does not is
  made, with the graph's tables. Answers the project."
  [reg {:keys [name database description admin]} by]
  (let [db (or database name)]
    (cond
      (not (valid-name? name)) (refuse :invalid-mutation (str "Not a project name: " (pr-str name)))
      (not (valid-name? db)) (refuse :invalid-mutation (str "Not a database name: " (pr-str db)))
      (or (str/ends-with? db "_ops") (= db (:db reg)))
      (refuse :invalid-mutation (str "Database " db " is CloDolt's own"))
      (project reg name) (refuse :invalid-mutation (str "Project " name " exists"))
      (seq (q reg ["SELECT 1 FROM projects WHERE db = ?" db]))
      (refuse :invalid-mutation (str "Database " db " is another project's"))
      (and (database-exists? reg db) (not (holds-graph? db)))
      (refuse :invalid-mutation (str "Database " db " exists and holds no CloDolt graph")))
    (when-not (database-exists? reg db)
      (jdbc/execute! (:server reg) [(str "CREATE DATABASE `" db "`")])
      (store/migrate! (db/datasource db)))
    (write! reg (str "Create project " name " (" by ")")
            [["INSERT INTO projects (name, db, description, created) VALUES (?, ?, ?, UTC_TIMESTAMP(6))"
              name db (or description "")]
             ["INSERT INTO grants (project, user, role) VALUES (?, ?, 'admin')" name (or admin by)]])
    (project reg name)))

(defn- the-project [reg name]
  (or (project reg name) (refuse :not-found (str "No project " name))))

(defn describe!
  "Sets project `name`'s description."
  [reg name description by]
  (the-project reg name)
  (write! reg (str "Describe project " name " (" by ")")
          [["UPDATE projects SET description = ? WHERE name = ?" description name]])
  (project reg name))

(defn delete!
  "Deletes project `name`: it is no one's to see, until a server admin
  restores or purges it."
  [reg name by]
  (when-not (:deleted? (the-project reg name))
    (write! reg (str "Delete project " name " (" by ")")
            [["UPDATE projects SET deleted = UTC_TIMESTAMP(6) WHERE name = ?" name]])
    (swap! (:repos reg) dissoc (:db (project reg name))))
  true)

(defn restore!
  "Restores deleted project `name`, grants and all."
  [reg name by]
  (when (:deleted? (the-project reg name))
    (write! reg (str "Restore project " name " (" by ")")
            [["UPDATE projects SET deleted = NULL WHERE name = ?" name]]))
  (project reg name))

(defn purge!
  "Drops deleted project `name`'s databases and forgets it."
  [reg name by]
  (let [{:keys [db deleted?]} (the-project reg name)]
    (when-not deleted? (refuse :invalid-mutation (str "Project " name " is not deleted: delete it first")))
    (jdbc/execute! (:server reg) [(str "DROP DATABASE IF EXISTS `" (ops/ops-name db) "`")])
    (jdbc/execute! (:server reg) [(str "DROP DATABASE IF EXISTS `" db "`")])
    (write! reg (str "Purge project " name " (" by ")")
            [["DELETE FROM grants WHERE project = ?" name]
             ["DELETE FROM projects WHERE name = ?" name]])
    true))

;; ---------------------------------------------------------------------------
;; Grants

(defn- admins-after [reg name user role]
  (count (filter #(= :admin (:role %))
                 (cond-> (remove #(= user (:user %)) (grants reg name))
                   role (conj {:user user :role role})))))

(defn grant!
  "Gives `user` `role` in project `name`, in place of any it held."
  [reg name user role by]
  (the-project reg name)
  (when-not (#{:reader :member :admin} role) (refuse :invalid-mutation (str "No role " role)))
  (when (zero? (admins-after reg name user role))
    (refuse :invalid-mutation (str "Project " name " needs an admin")))
  (write! reg (str "Grant " user " " (clojure.core/name role) " in " name " (" by ")")
          [["REPLACE INTO grants (project, user, role) VALUES (?, ?, ?)" name user (clojure.core/name role)]])
  {:user user :role role})

(defn revoke!
  "Takes `user`'s role in project `name` away."
  [reg name user by]
  (the-project reg name)
  (when (zero? (admins-after reg name user nil))
    (refuse :invalid-mutation (str "Project " name " needs an admin")))
  (write! reg (str "Revoke " user " in " name " (" by ")")
          [["DELETE FROM grants WHERE project = ? AND user = ?" name user]])
  true)
