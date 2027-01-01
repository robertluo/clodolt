(ns robertluo.clodolt.api.projects
  "Projects, and who holds roles in them, as the API has them, and what writing
  them takes: steps, each [what & arguments], that `robertluo.clodolt.api` does
  in order. Pure. What may not be is refused, an ex-info with a `:type`."
  (:require [robertluo.clodolt.writes :as writes]))

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

(defn entity
  "A project of the registry with its settings, as its roles see it. Settings
  that could not be read are {:unreadable why}: whether its code may run is
  not known then, so it may not."
  {:examples {[{:name "p" :description "" :created 1} {}]
              {:project/name "p" :project/description "" :project/created 1 :project/trusted? true}
              [{:name "p" :description "" :created 1} {:unreadable "Torn"}]
              {:project/name "p" :project/description "" :project/created 1 :project/trusted? false :project/unreadable "Torn"}}}
  [{:keys [name description created]} {:keys [directory test-command remotes trusted? unreadable]}]
  (cond-> {:project/name name :project/description description :project/created created
           :project/trusted? (not (or unreadable (false? trusted?)))}
    unreadable (assoc :project/unreadable unreadable)
    directory (assoc :project/directory directory)
    test-command (assoc :project/test-command test-command)
    remotes (assoc :project/remotes remotes)))

(defn registered
  "The same, as a server admin sees it."
  [{:keys [name db description created deleted?]} {:keys [directory unreadable]}]
  (cond-> {:project/name name :project/description description :project/created created
           :project/database db :project/deleted? deleted?}
    unreadable (assoc :project/unreadable unreadable)
    directory (assoc :project/directory directory)))

(defn grant [{:keys [user role]}] {:grant/user user :grant/role role})

(defn project-steps
  "Describe project `name`, set where it lives, how its tests run and whether it
  is trusted (a server admin: code runs by that), or delete it."
  [name server-admin? q v]
  (cond
    (nil? q) (refuse :invalid-mutation "Projects are created in the registry")
    (not= name (:project/name q)) (refuse :not-found (str "No project " (:project/name q)))
    (nil? v) [[:delete name]]
    (and (some writes/settings (keys v)) (not server-admin?))
    (refuse :forbidden writes/not-yours)
    :else (cond-> (mapv (fn [[k x]] [:set name k x]) (writes/kept v))
            (contains? v :project/description) (conj [:describe name (:project/description v)]))))

(defn grant-steps
  "Grant a role in project `name`, whose roles are `held`, {user role}; change
  it, revoke it."
  [name held q v]
  (let [who (:grant/user (or q v))]
    (cond
      (and (nil? q) (held who)) (refuse :invalid-mutation (str who " holds a role in " name))
      (and q (not (held who))) (refuse :not-found (str who " holds no role in " name))
      v [[:grant name who (:grant/role v)]]
      :else [[:revoke name who]])))

(defn admin [user] {:admin/user user})

(defn admin-steps
  "Name a server admin, `admins` being those there are, or take that away."
  [admins q v]
  (let [who (:admin/user (or q v))]
    (cond
      (and q v) (refuse :invalid-mutation "A server admin is added or removed")
      (and v (admins who)) (refuse :invalid-mutation (str who " is a server admin"))
      (and q (not (admins who))) (refuse :not-found (str who " is no server admin"))
      v [[:add-admin who]]
      :else [[:remove-admin who]])))

(defn registry-steps
  "Create a project, describe or restore one, purge a deleted one. `known?` says
  whether there is one of a name."
  [known? {:project/keys [name] :as q} v]
  (cond
    (nil? q) [[:create {:name (:project/name v) :database (:project/database v)
                        :description (:project/description v) :admin (:project/admin v)}]]
    (not (known? name)) (refuse :not-found (str "No project " name))
    (nil? v) [[:purge name]]
    :else (cond-> []
            (contains? v :project/description) (conj [:describe name (:project/description v)])
            (false? (:project/deleted? v)) (conj [:restore name]))))
