(ns robertluo.clodolt.roles
  "The projects a server serves and who may do what in each, as a value, and
  what changes it: pure. A registry is {:db its own database, :projects {name
  {:name :db :description :created :deleted?}} :grants {name {user role}} :admins
  #{user}}. What changes one answers {:message :tx}, to be written by
  `robertluo.clodolt.registry`, or nil when there is nothing to do, or throws.")

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

(defn visible
  "The projects `user` holds a role in, deleted ones aside: {name role}."
  [{:keys [projects grants]} user]
  (into {} (for [[name roles] grants
                 :let [role (get roles user)]
                 :when (and user role (not (:deleted? (projects name))))]
             [name role])))

(defn grants-in
  "Who holds a role in project `name`: [{:user :role}], by user."
  [r name]
  (mapv (fn [[u role]] {:user u :role role}) (sort-by key (get-in r [:grants name]))))

;; ---------------------------------------------------------------------------
;; What changes it

(defn- grant-of [project name user role]
  {:grant/id (str name " " user) :grant/project project :grant/user user :grant/role role})

(defn- valid-name? [s] (boolean (and (string? s) (re-matches #"[a-z][a-z0-9_-]{0,47}" s))))

(defn- the-project [r name]
  (or (get-in r [:projects name]) (refuse :not-found (str "No project " name))))

(defn create
  "Project `name` in database `database` (`name` by default), `admin` its first
  admin, made by `by` at `now`. `(holds db)` answers what database `db` holds now:
  :project, :other, or nil when there is none."
  [{:keys [projects] :as r} {:keys [name database description admin]} by holds now]
  (let [db (or database name)]
    (cond
      (not (valid-name? name)) (refuse :invalid-mutation (str "Not a project name: " (pr-str name)))
      (not (valid-name? db)) (refuse :invalid-mutation (str "Not a database name: " (pr-str db)))
      (= db (:db r)) (refuse :invalid-mutation (str "Database " db " is CloDolt's own"))
      (projects name) (refuse :invalid-mutation (str "Project " name " exists"))
      (some #(= db (:db %)) (vals projects)) (refuse :invalid-mutation (str "Database " db " is another project's"))
      (= :other (holds db)) (refuse :invalid-mutation (str "Database " db " exists and holds no CloDolt graph")))
    {:message (str "Create project " name " (" by ")")
     :tx [{:db/id "project" :project/name name :project/db db :project/description (or description "") :project/created now}
          (grant-of "project" name (or admin by) :admin)]}))

(defn describe [r name description by]
  (the-project r name)
  {:message (str "Describe project " name " (" by ")") :tx [{:project/name name :project/description description}]})

(defn delete [r name by now]
  (when-not (:deleted? (the-project r name))
    {:message (str "Delete project " name " (" by ")") :tx [{:project/name name :project/deleted now}]}))

(defn restore [r name by]
  (when (:deleted? (the-project r name))
    {:message (str "Restore project " name " (" by ")") :tx [[:db/retract [:project/name name] :project/deleted]]}))

(defn purge [r name by]
  (when-not (:deleted? (the-project r name)) (refuse :invalid-mutation (str "Project " name " is not deleted: delete it first")))
  {:message (str "Purge project " name " (" by ")")
   :tx (conj (mapv #(vector :db/retractEntity [:grant/id (str name " " (:user %))]) (grants-in r name))
             [:db/retractEntity [:project/name name]])})

(defn- keep-an-admin
  "Throws unless project `name` has an admin still when its roles are `roles`."
  [name roles]
  (when-not (some #{:admin} (vals roles)) (refuse :invalid-mutation (str "Project " name " needs an admin"))))

(defn grant [r name user role by]
  (the-project r name)
  (when-not (#{:reader :member :admin} role) (refuse :invalid-mutation (str "No role " role)))
  (keep-an-admin name (assoc (get-in r [:grants name]) user role))
  {:message (str "Grant " user " " (clojure.core/name role) " in " name " (" by ")")
   :tx [(grant-of [:project/name name] name user role)]})

(defn revoke [r name user by]
  (the-project r name)
  (let [roles (get-in r [:grants name])]
    (keep-an-admin name (dissoc roles user))
    (when (roles user)
      {:message (str "Revoke " user " in " name " (" by ")") :tx [[:db/retractEntity [:grant/id (str name " " user)]]]})))

(defn add-admin [r user by]
  (when-not ((:admins r) user) {:message (str "Server admin " user " (" by ")") :tx [{:admin/user user}]}))

(defn remove-admin
  "A server keeps one: with none, the next to found it would be."
  [{:keys [admins]} user by]
  (when (admins user)
    (when (= #{user} admins) (refuse :invalid-mutation "The server needs an admin"))
    {:message (str "No longer server admin: " user " (" by ")") :tx [[:db/retractEntity [:admin/user user]]]}))
