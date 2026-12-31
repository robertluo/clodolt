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
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.roles :as roles])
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

(defn database "The configured registry's: CLODOLT_REGISTRY, or clodolt_registry." []
  (or (System/getenv "CLODOLT_REGISTRY") "clodolt_registry"))

(defn open
  "A handle on the registry in database `:db` (CLODOLT_REGISTRY, or
  clodolt_registry), made if missing. `:immutable` is given to every
  project's repo (see `robertluo.clodolt/repo`)."
  ([] (open {}))
  ([{:keys [db immutable] :or {immutable #{"main"}}}]
   (let [db (or db (database))]
     {:conn (db/ensure! db #(d/transact % (vec schema)))
      :db db :immutable (set immutable)})))

(defn- project-of [p]
  {:name (:project/name p) :db (:project/db p) :description (:project/description p)
   :created (:project/created p) :deleted? (some? (:project/deleted p))})

(defn- value
  "The registry now, as `robertluo.clodolt.roles` has it."
  [{:keys [conn db]}]
  (let [now @conn]
    {:db db
     :projects (into (sorted-map) (map (juxt :project/name project-of)) (d/q '[:find [(pull ?p [*]) ...] :where [?p :project/name]] now))
     :grants (reduce (fn [m [n u r]] (assoc-in m [n u] r)) {}
                     (d/q '[:find ?n ?u ?r :where [?g :grant/project ?p] [?p :project/name ?n] [?g :grant/user ?u] [?g :grant/role ?r]] now))
     :admins (set (d/q '[:find [?u ...] :where [_ :admin/user ?u]] now))}))

(defn- ^:impure write!
  "Writes what `change` of `roles` says, unless it is nil."
  [reg {:keys [message tx]}]
  (when tx (d/transact (:conn reg) {:tx-data tx :tx-meta {:change/message message}})))

;; ---------------------------------------------------------------------------
;; Reading

(defn projects
  "Every project, deleted ones too: [{:name :db :description :created
  :deleted?}], by name."
  [reg]
  (vec (vals (:projects (value reg)))))

(defn project
  "Project `name`, deleted or not, or nil."
  [reg name]
  (get-in (value reg) [:projects (str name)]))

(defn server-admins [reg] (vec (sort (:admins (value reg)))))

(defn server-admin? [reg user] (contains? (:admins (value reg)) user))

(defn visible
  "The projects `user` holds a role in, deleted ones aside: {name role}."
  [reg user]
  (roles/visible (value reg) user))

(defn role-of
  "The role `user` holds in project `name`, or nil."
  [reg user name]
  (get (visible reg user) name))

(defn grants
  "Who holds a role in project `name`: [{:user :role}], by user."
  [reg name]
  (roles/grants-in (value reg) name))

(defn stored
  "Where the registry and all its projects, deleted ones too, are kept:
  `db/kept` of the registry with its `:database`, `:projects` {database
  kept}, each with the `:project` it is, and `:besides`, the databases there
  are that no project is in."
  [{:keys [conn db] :as reg}]
  (let [now (db/kept @conn), ps (projects reg)] ; first: a project made meanwhile is not in it
    (assoc now :database db
           :projects (into (sorted-map) (for [p ps] [(:db p) (assoc (db/kept @(db/connect (:db p))) :project (:name p))]))
           :besides (vec (remove (into #{db} (map :db) ps) (db/databases))))))

(defn parts
  "[[database source]]: what a server is restored as, `source` being what
  `stored` answers of one, its registry in database `db`. That is last: it
  says what is there."
  {:examples {["r" {:id 1 :projects {"a" {:id 2}}}] [["a" {:id 2}] ["r" {:id 1 :projects {"a" {:id 2}}}]]}}
  [db {:keys [projects] :as source}]
  (when-not projects (throw (ex-info "What is to be restored is a project, not a server" {:type :invalid-mutation})))
  (conj (vec projects) [db source]))

(defn repo
  "The repo of live project `name` (as `robertluo.clodolt/repo` makes
  one), or nil."
  [reg name]
  (when-let [{:keys [db deleted?]} (project reg name)]
    (when-not deleted?
      {:db db :conn (db/connect db) :immutable (:immutable reg)})))

;; ---------------------------------------------------------------------------
;; Writing

(defn- change!
  "Writes what `f` of `roles` makes of the registry as it is, with no other
  change between."
  [reg f & args]
  (db/with-lock (:db reg) #(write! reg (apply f (value reg) args))))

(defn add-server-admin!
  "Makes `user` a server admin, on behalf of `by`, itself by default."
  ([reg user] (add-server-admin! reg user user))
  ([reg user by] (change! reg roles/add-admin user by)))

(defn remove-server-admin! "Takes that from `user`: not from the last one." [reg user by]
  (change! reg roles/remove-admin user by))

(defn- holds [db]
  (when (db/exists? db) (if (ops/project-database? (db/connect db)) :project :other)))

(defn create!
  "Creates project `name` in database `database` (`name` by default),
  `admin` its first admin, on behalf of `by`. A database that exists is
  taken as it is when it holds a CloDolt graph; one that does not is
  made. Answers the project."
  [reg {:keys [name database] :as spec} by]
  (let [change (roles/create (value reg) spec by holds (Date.))]
    (ops/open (or database name))
    (write! reg change)
    (project reg name)))

(defn describe!
  "Sets project `name`'s description."
  [reg name description by]
  (write! reg (roles/describe (value reg) name description by))
  (project reg name))

(defn delete!
  "Deletes project `name`: it is no one's to see, until a server admin
  restores or purges it."
  [reg name by]
  (write! reg (roles/delete (value reg) name by (Date.)))
  true)

(defn restore!
  "Restores deleted project `name`, grants and all."
  [reg name by]
  (write! reg (roles/restore (value reg) name by))
  (project reg name))

(defn purge!
  "Drops deleted project `name`'s database and forgets it."
  [reg name by]
  (let [r (value reg), change (roles/purge r name by)]
    (db/drop! (get-in r [:projects name :db]))
    (write! reg change)
    true))

(defn grant!
  "Gives `user` `role` in project `name`, in place of any it held."
  [reg name user role by]
  (change! reg roles/grant name user role by)
  {:user user :role role})

(defn revoke!
  "Takes `user`'s role in project `name` away."
  [reg name user by]
  (change! reg roles/revoke name user by)
  true)
