(ns robertluo.clodolt.registry
  "The projects a CloDolt server serves, and who may do what in each: a
  database of its own (`clodolt_registry` by default, or CLODOLT_REGISTRY);
  what changed it, and when, is kept with every transaction.

  A project is one database: its code, its files, its history and its
  operation log. People hold a role in a project, a grant: :reader, :member
  or :admin. Server admins create projects; a project's admin manages its
  grants and may delete it. Deleting hides a project, grants and all, until
  a server admin restores it or purges it, which drops its database.

  Users are names: who a request is from is the application's to say."
  (:require [datahike.api :as d]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops])
  (:import (java.util Date)))

(def ^:private schema
  (for [[ident type & [unique?]]
        [[:project/name :string true] [:project/db :string true] [:project/description :string]
         [:project/created :instant] [:project/deleted :instant]
         [:grant/id :string true]        ; "project user": one role each
         [:grant/project :ref] [:grant/user :string] [:grant/role :keyword]
         [:admin/user :string true]
         [:change/message :string]]]     ; on the transaction: what it did
    (cond-> {:db/ident ident :db/valueType (keyword "db.type" (name type)) :db/cardinality :db.cardinality/one}
      unique? (assoc :db/unique :db.unique/identity))))

(defn open
  "A handle on the registry in database `:db` (CLODOLT_REGISTRY, or
  clodolt_registry), made if missing. `:immutable` is given to every
  project's repo (see `robertluo.clodolt/repo`)."
  ([] (open {}))
  ([{:keys [db immutable] :or {immutable #{"main"}}}]
   (let [db (or db (System/getenv "CLODOLT_REGISTRY") "clodolt_registry")]
     {:conn (db/ensure! db #(d/transact % (vec schema)))
      :db db :immutable (set immutable)})))

(defn- write!
  "Writes `tx-data` in one transaction, `message` on it."
  [reg message tx-data]
  (d/transact (:conn reg) {:tx-data (vec tx-data) :tx-meta {:change/message message}}))

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

;; ---------------------------------------------------------------------------
;; Reading

(defn- project-of [p]
  {:name (:project/name p) :db (:project/db p) :description (:project/description p)
   :created (:project/created p) :deleted? (some? (:project/deleted p))})

(defn projects
  "Every project, deleted ones too: [{:name :db :description :created
  :deleted?}], by name."
  [reg]
  (->> (d/q '[:find [(pull ?p [*]) ...] :where [?p :project/name]] @(:conn reg))
       (map project-of) (sort-by :name) vec))

(defn project
  "Project `name`, deleted or not, or nil."
  [reg name]
  (some-> (d/q '[:find (pull ?p [*]) . :in $ ?n :where [?p :project/name ?n]] @(:conn reg) (str name)) project-of))

(defn server-admins [reg]
  (vec (sort (d/q '[:find [?u ...] :where [_ :admin/user ?u]] @(:conn reg)))))

(defn server-admin? [reg user]
  (boolean (and user (some #{user} (server-admins reg)))))

(defn visible
  "The projects `user` holds a role in, deleted ones aside: {name role}."
  [reg user]
  (if-not user
    {}
    (into {} (d/q '[:find ?n ?r :in $ ?u
                    :where [?g :grant/user ?u] [?g :grant/role ?r] [?g :grant/project ?p] [?p :project/name ?n]
                    (not [?p :project/deleted _])]
                  @(:conn reg) user))))

(defn role-of
  "The role `user` holds in project `name`, or nil."
  [reg user name]
  (get (visible reg user) name))

(defn grants
  "Who holds a role in project `name`: [{:user :role}], by user."
  [reg name]
  (->> (d/q '[:find ?u ?r :in $ ?n
              :where [?p :project/name ?n] [?g :grant/project ?p] [?g :grant/user ?u] [?g :grant/role ?r]]
            @(:conn reg) name)
       (map (fn [[u r]] {:user u :role r})) (sort-by :user) vec))

(defn repo
  "The repo of live project `name` (as `robertluo.clodolt/repo` makes
  one), or nil."
  [reg name]
  (when-let [{:keys [db deleted?]} (project reg name)]
    (when-not deleted?
      {:db db :conn (db/connect db) :immutable (:immutable reg)})))

;; ---------------------------------------------------------------------------
;; Server admins

(defn add-server-admin! [reg user]
  (when-not (server-admin? reg user)
    (write! reg (str "Server admin " user) [{:admin/user user}])))

(defn remove-server-admin! [reg user]
  (when (server-admin? reg user)
    (write! reg (str "No longer server admin: " user) [[:db/retractEntity [:admin/user user]]])))

;; ---------------------------------------------------------------------------
;; Projects

(defn- grant-of [project name user role]
  {:grant/id (str name " " user) :grant/project project :grant/user user :grant/role role})

(defn- valid-name? [s] (boolean (and (string? s) (re-matches #"[a-z][a-z0-9_-]{0,47}" s))))

(defn create!
  "Creates project `name` in database `database` (`name` by default),
  `admin` its first admin, on behalf of `by`. A database that exists is
  taken as it is when it holds a CloDolt graph; one that does not is
  made. Answers the project."
  [reg {:keys [name database description admin]} by]
  (let [db (or database name)]
    (cond
      (not (valid-name? name)) (refuse :invalid-mutation (str "Not a project name: " (pr-str name)))
      (not (valid-name? db)) (refuse :invalid-mutation (str "Not a database name: " (pr-str db)))
      (= db (:db reg))
      (refuse :invalid-mutation (str "Database " db " is CloDolt's own"))
      (project reg name) (refuse :invalid-mutation (str "Project " name " exists"))
      (some #(= db (:db %)) (projects reg))
      (refuse :invalid-mutation (str "Database " db " is another project's"))
      (and (db/exists? db) (not (ops/project-database? (db/connect db))))
      (refuse :invalid-mutation (str "Database " db " exists and holds no CloDolt graph")))
    (ops/open db)
    (write! reg (str "Create project " name " (" by ")")
            [{:db/id "project" :project/name name :project/db db :project/description (or description "")
              :project/created (Date.)}
             (grant-of "project" name (or admin by) :admin)])
    (project reg name)))

(defn- the-project [reg name]
  (or (project reg name) (refuse :not-found (str "No project " name))))

(defn describe!
  "Sets project `name`'s description."
  [reg name description by]
  (the-project reg name)
  (write! reg (str "Describe project " name " (" by ")")
          [{:project/name name :project/description description}])
  (project reg name))

(defn delete!
  "Deletes project `name`: it is no one's to see, until a server admin
  restores or purges it."
  [reg name by]
  (when-not (:deleted? (the-project reg name))
    (write! reg (str "Delete project " name " (" by ")")
            [{:project/name name :project/deleted (Date.)}]))
  true)

(defn restore!
  "Restores deleted project `name`, grants and all."
  [reg name by]
  (when (:deleted? (the-project reg name))
    (write! reg (str "Restore project " name " (" by ")")
            [[:db/retract [:project/name name] :project/deleted]]))
  (project reg name))

(defn purge!
  "Drops deleted project `name`'s database and forgets it."
  [reg name by]
  (let [{:keys [db deleted?]} (the-project reg name)]
    (when-not deleted? (refuse :invalid-mutation (str "Project " name " is not deleted: delete it first")))
    (db/drop! db)
    (write! reg (str "Purge project " name " (" by ")")
            (conj (mapv #(vector :db/retractEntity [:grant/id (str name " " (:user %))]) (grants reg name))
                  [:db/retractEntity [:project/name name]]))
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
          [(grant-of [:project/name name] name user role)])
  {:user user :role role})

(defn revoke!
  "Takes `user`'s role in project `name` away."
  [reg name user by]
  (the-project reg name)
  (when (zero? (admins-after reg name user nil))
    (refuse :invalid-mutation (str "Project " name " needs an admin")))
  (write! reg (str "Revoke " user " in " name " (" by ")")
          (when (some #(= user (:user %)) (grants reg name)) [[:db/retractEntity [:grant/id (str name " " user)]]]))
  true)
