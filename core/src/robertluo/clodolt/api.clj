(ns robertluo.clodolt.api
  "The API (docs/api.md): a lasagna-pattern data tree over the projects of
  a registry, read and written with pull patterns. Each caller has its
  own tree and schema: the projects it holds a role in, each as that role
  has it.

    (def api (api/api-fn reg))
    (remote/execute api '{:projects {:alpha {:changes ?cs}}}
                    {:context {:user {:user/name \"ann\" :user/email \"ann@example.com\"}}})

  or `pull`, which does that. Serving it, over HTTP say, is another component's,
  the user then coming from the request. `watch` tells where a project's data changed,
  from its operation log, as lasagna-sync's `notify` takes it."
  (:require [malli.core :as m]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.projects :as projects]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.writes :as writes]
            [sg.flybot.lasagna.collection :as coll]
            ;; for `execute` alone, what runs a pattern: nothing here is over HTTP
            [sg.flybot.lasagna.remote :as remote]))

;; ---------------------------------------------------------------------------
;; Collections
(defn- lookup
  "A collection that is looked up, never listed: `(f query)`."
  [f]
  (reify
    clojure.lang.ILookup
    (valAt [this q] (.valAt this q nil))
    (valAt [_ q nf] (if (map? q) (or (f q) nf) nf))
    coll/Wireable
    (->wire [_] nil)))

(defn- listed
  "A collection that is listed, `(all)`, and looked up, `(f query)`."
  [all f]
  (reify
    clojure.lang.ILookup
    (valAt [this q] (.valAt this q nil))
    (valAt [_ q nf] (if (map? q) (or (f q) nf) nf))
    clojure.lang.Seqable
    (seq [_] (seq (all)))
    coll/Wireable
    (->wire [_] (vec (all)))))

;; ---------------------------------------------------------------------------
;; Reading

(def ^:private kept-of
  "How many answers of a kind are remembered."
  {:entities 32 :texts 8192 :diffs 128 :text-diffs 64 :affected 64 :dead-names 64 :untested 64 :unused 64 :touched 4096})

(defonce ^:private memory (atom {}))

(defn- remembered
  "`(f)`, asked once for `key`: a commit never changes."
  [db what key f]
  (let [k [db key]]
    (or (get-in @memory [what k])
        (let [x (f)]
          (swap! memory update what #(assoc (if (> (count %) (kept-of what)) {} %) k x))
          x))))

(defn- reader
  "What `reads` reads `repo` by, as it is now."
  [{:keys [conn db immutable] :as repo}]
  {:state (ops/state conn)
   :remotes (delay (ops/remotes conn))
   :immutable (set immutable)
   :graph-at (partial history/graph-at repo)
   :conflicted? #(store/conflicts? conn (history/snapshot-of repo %))
   :packed (partial history/packed repo)
   :stale-uses (partial history/stale-uses repo)
   :stale-uses-in (partial history/stale-uses-in repo)
   :violations (partial history/violations repo)
   :violations-in (partial history/violations-in repo)
   :ask-checks! (partial history/ask-checks! repo)
   :may-touch? (partial history/may-touch? repo (partial remembered db))
   :remembered (partial remembered db)})

(defn- own-kinds
  "The kinds project `repo` declares, in any of its changes."
  [repo]
  (reads/kinds-in (ops/state (:conn repo))))

(defn- guarded
  "Calls `f`; a refusal (ex-info) is answered as an error value, as lasagna
  expects."
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (coll/error (writes/error-type e) (ex-message e)))))

(defn- tree
  "A project's own collections, as they are read: each time as it is then."
  [repo]
  (update-vals (reads/collections-with (own-kinds repo))
               (fn [{:keys [all one]}]
                 (let [find (fn [q] (guarded #(one (reader repo) q)))]
                   (if all (listed #(all (reader repo)) find) (lookup find))))))

(defn last-operation "The last operation of `repo`, as the API has it." [repo]
  (first (reads/list-operations (reader repo))))

(defn code-entities
  "`reads/code-entities` of `repo`, as of now."
  [repo change k]
  (reads/code-entities (reader repo) change k))

;; ---------------------------------------------------------------------------
;; Writes
(defn env
  "What `writes` needs of the world, for `repo`, whose database is `db`."
  [{:keys [name server-admin?] :as repo} db]
  (assoc (history/env repo db)
         :edit (formats/editing (:formats repo) edits/edited)
         :left-out edits/left-out
         :unpack (fn [s commit pack code]
                   (let [v (value/->Value db s)
                         [s id] (store/unpacked v (history/snapshot-of (assoc repo :conn v) commit) pack code)]
                     [s (store/told (value/->Value db s) id)]))
         :taken (keys (:collections repo))
         :synced views/synced
         :new-id random-uuid
         :project name
         :server-admin? (boolean (when server-admin? (server-admin?)))))

(defn receive!
  "Stores the commit made elsewhere that `v` tells of (docs/api.md, Commits), on
  no branch yet. Answers whether it was new."
  [repo v]
  (ops/keep-commits! (:conn repo) (fn [db s] (writes/receive (env repo db) s v))))

(defmulti operate!
  "Does operation `v`, created in `repo` by one of `role`, where that takes more
  than this namespace has: of kind `:transact`, `robertluo.clodolt.effects`.
  Answers the operation."
  (fn [_repo _role v] (:op/kind v)))

(defn- writer
  "Writes on collection `k` of `repo`, by one of `role`."
  [repo role k]
  (fn [_ q v]
    (guarded
     #(cond
        (and (= :commits k) (nil? q)) (do (receive! repo v) (dissoc v :commit/pack))
        (and (= :operations k) (nil? q) (= :transact (:op/kind v))) (operate! repo role v)
        :else (let [r (ops/op! (:conn repo) (get-in repo [:author :user/name])
                                (fn [db s] (writes/write (env repo db) s role [k q v])))]
                (reads/written (reader repo) [k q v] r))))))

;; ---------------------------------------------------------------------------
;; Projects

(defn- opened
  "The project that `(conn)` connects to: {:kinds :settings}, those it
  declares and has; or, where it cannot be read, `:unreadable`, why, and no
  kinds."
  [conn]
  (try
    (let [conn (conn)] {:kinds (own-kinds {:conn conn}) :settings (ops/settings conn)})
    (catch Exception e
      (let [why (or (ex-message e) (str (class e)))] {:unreadable why :settings {:unreadable why}}))))

(defn- project-entity [reg name]
  (projects/entity (registry/project reg name) (:settings (opened #(:conn (registry/repo reg name))))))

(defn- registered-entity [{:keys [db] :as project}]
  (projects/registered project (:settings (opened #(db/connect db)))))

(defn- project-collection
  "The project itself, a collection like any other: listed, it is its one
  entity; looked up by `{:project/name n}`."
  [reg name]
  (let [one #(project-entity reg name)]
    (listed #(vector (one)) (fn [q] (when (= name (:project/name q)) (one))))))

(defn- find-grant [reg name {:grant/keys [user]}]
  (some #(when (= user (:user %)) (projects/grant %)) (registry/grants reg name)))

(defn- project-grants [reg name]
  (listed #(map projects/grant (registry/grants reg name)) (partial find-grant reg name)))

(defn- do-step!
  "Does step `[what & arguments]` of `projects` on behalf of `user`."
  [reg user [what x & more]]
  (case what
    :create (registry/create! reg x user)
    :describe (registry/describe! reg x (first more) user)
    :delete (registry/delete! reg x user)
    :restore (registry/restore! reg x user)
    :purge (registry/purge! reg x user)
    :grant (registry/grant! reg x (first more) (second more) user)
    :revoke (registry/revoke! reg x (first more) user)
    :add-admin (registry/add-server-admin! reg x user)
    :remove-admin (registry/remove-server-admin! reg x user)
    :set (ops/set-setting! (:conn (registry/repo reg x)) (first more) (second more))))

(defn- stepper
  "Writes that take the steps `(plan q v)`, and are answered what `(now q)` finds
  then."
  [reg user plan now]
  (fn [_ q v]
    (guarded #(do (run! (partial do-step! reg user) (plan q v))
                  (if v (now (or q v)) true)))))

(defn- repo-tree
  "A repo's tree as `role` holds it: `t` (its collections, `tree` and what
  else the project holds), each taking the writes the role's schema says,
  written by `fs` (by collection) or as code."
  [repo role t fs]
  (reduce (fn [t k] (assoc t k (coll/wrap-mutable (t k) (or (fs k) (writer repo role k)))))
          t (filter #(and (t %) (schema/writes role %) (not (contains? (:collections repo) %))) (keys t))))

(defn- extra-tree
  "`collections`, those given besides CloDolt's own (`api-fn`), on `repo` as `role`
  holds it."
  [repo role collections]
  (update-vals collections
               (fn [{:keys [read]}]
                 (lookup (fn [q]
                           (guarded #(read (assoc repo :conn (ops/value (:conn repo)) :role-of (constantly role)) q)))))))

(defn- own-tree
  "What project `name` has in the registry, beside what is in it: itself and,
  for its admin, who holds a role."
  [reg name role]
  (cond-> {:project (project-collection reg name)} (= :admin role) (assoc :grants (project-grants reg name))))

(defn- own-writes "The writes on that, on behalf of `user`." [reg name user]
  {:project (stepper reg user
                     (fn [q v] (projects/project-steps name (registry/server-admin? reg user) q v))
                     (fn [_] (project-entity reg name)))
   :grants (stepper reg user
                    (fn [q v] (projects/grant-steps name (into {} (map (juxt :user :role)) (registry/grants reg name)) q v))
                    (partial find-grant reg name))})

(defn- unreadable-tree
  "The tree of project `name`, which cannot be read, for `why`: each
  collection of it says so, asked or written. What the registry has of it is
  there, and may be written: it can be deleted."
  [reg name role who why]
  (let [error (coll/error :unreadable (str "Project " name " cannot be read: " why))
        no (coll/wrap-mutable (listed #(throw (ex-info (str "Project " name " cannot be read: " why) error)) (constantly error))
                              (constantly error))]
    (merge (into {} (map (fn [k] [k no])) (concat (keys (reads/collections-with nil)) (keys (:collections reg))))
           (repo-tree {} role (own-tree reg name role) (own-writes reg name (:user/name who))))))

(defn- project-tree
  "Project `name`'s tree as `role` holds it, for `who` (an identity): its
  collections, each taking the writes the role's schema says, done on its
  behalf, and those the server was given."
  [reg name role who]
  (let [user (:user/name who)
        repo (assoc (registry/repo reg name) :author who :collections (:collections reg) :formats (:formats reg) :checks (:checks reg)
                    :role-of (constantly role))]
    (repo-tree repo role
               (merge (tree repo) (extra-tree repo role (:collections reg)) (own-tree reg name role))
               (own-writes reg name user))))

(defn- the-registry [reg user]
  (let [one (fn [{:project/keys [name]}] (some-> (registry/project reg name) registered-entity))]
    (coll/wrap-mutable (listed #(map registered-entity (registry/projects reg)) one)
                       (stepper reg user (partial projects/registry-steps (partial registry/project reg)) one))))

(defn- the-admins [reg user]
  (let [one (fn [{who :admin/user}] (when (registry/server-admin? reg who) (projects/admin who)))]
    (coll/wrap-mutable (listed #(map projects/admin (registry/server-admins reg)) one)
                       (stepper reg user (fn [q v] (projects/admin-steps (set (registry/server-admins reg)) q v)) one))))

;; ---------------------------------------------------------------------------
;; The API
(defn- servers-own
  "`collections`, of the server itself: each read, listed where the query is nil,
  and written where it takes that."
  [collections]
  (update-vals collections
               (fn [{:keys [read write]}]
                 (cond-> (listed #(try (read nil)
                                       ;; a list has no place for an error: thrown as the API's own, it is told
                                       (catch clojure.lang.ExceptionInfo e
                                         (throw (ex-info (ex-message e) (coll/error (writes/error-type e) (ex-message e)) e))))
                                 (fn [q] (guarded #(read q))))
                   write (coll/wrap-mutable (fn [_ q v] (guarded #(write q v))))))))

(def ^:private valid-identity? (m/validator schema/identity))

(defn- checked-identity [who]
  (when (and (some? who) (not (valid-identity? who)))
    (throw (ex-info "An identity is {:user/name :user/email}" {:identity who})))
  who)

(defn api-fn
  "The API of the projects in registry `reg`, as `remote` takes it:
  context -> {:data :schema}. The context's :user is who asks, an
  identity, {:user/name :user/email} (`schema/identity`): the data and the
  schema hold the projects the user holds a role in, each as the role has
  it, and the registry and who else is one for a server admin; what it writes is done on its
  behalf. Nothing for no user.

  `:collections` of `reg` are what each project holds besides, looked up:
  {name {:schema [:map-of query answer] :read (fn [db query]) :follows-code?
  boolean}}, Malli forms, and `db` the project's value as the caller's role
  holds it. An ex-info thrown is answered as an error of its `:type`.
  `:server-collections` are the server's own, beside the registry and like it a
  server admin's: {name {:schema form :read (fn [query]) :write (fn [query value])}},
  the query nil where it is listed."
  [reg]
  (fn [{:keys [user]}]
    (let [who (checked-identity user)
          user (:user/name who)
          visible (registry/visible reg user)
          admin? (registry/server-admin? reg user)
          ;; one that cannot be read is no hindrance to the others
          found (into {} (for [[name] visible] [name (opened #(:conn (registry/repo reg name)))]))]
      {:data (cond-> {:projects (into {} (for [[name role] visible]
                                            [(keyword name) (if-let [why (:unreadable (found name))]
                                                              (unreadable-tree reg name role who why)
                                                              (project-tree reg name role who))]))}
               admin? (-> (assoc :registry (the-registry reg user) :admins (the-admins reg user)) (merge (servers-own (:server-collections reg)))))
       :schema (schema/root visible admin? (update-vals (:collections reg) :schema)
                            (update-vals found :kinds)
                            (update-vals (:server-collections reg) :schema))})))

(defn- executed
  "`pattern` run against `api`: its bindings, with the :errors of the paths
  that failed beside them, as over HTTP."
  [api pattern opts]
  (let [r (remote/execute api pattern opts)
        es (::remote/errors (meta r))]
    (cond-> r es (assoc :errors es))))

(defn pull
  "Runs `pattern` against the API of registry `reg` as `who`, an identity
  ({:user/name :user/email}): the bindings, or {:errors [...]}."
  [reg who pattern]
  (executed (api-fn reg) pattern {:context {:user who}}))

(defn local
  "The API of `repo` alone, in this process and without a registry, as a
  pull function, pattern -> bindings or {:errors [...]}: its one project,
  named after its database, held as an admin by `who` (an identity; the
  process's user by default), without `:project` and `:grants`."
  ([repo] (local repo nil))
  ([repo who]
   (let [who (or who (let [u (System/getProperty "user.name")] {:user/name u :user/email (str u "@localhost")}))
         repo (assoc repo :author (checked-identity who))
         p (:db repo)
         api (fn [_] {:data {:projects {(keyword p) (repo-tree repo :admin (tree repo) {})}}
                      :schema (schema/root {p :admin} false nil {p (own-kinds repo)} nil)})]
     (fn [pattern] (executed api pattern {})))))

(defn pull-project
  "Runs `pattern` on the collections of `repo`, its own and those it was given
  besides (`:collections`), as `role` holds them, reading only: the bindings, or
  {:errors [...]}."
  [{:keys [collections] :as repo} role pattern]
  (executed (fn [_] {:data (merge (tree repo) (extra-tree repo role collections))
                     :schema (schema/tree-of role (update-vals collections :schema) (own-kinds repo))})
            pattern {}))

;; ---------------------------------------------------------------------------
;; Where data changed

(defn watch
  "Watches the operation log of project `project` of registry `reg`, every
  `interval` ms (1000 by default), and calls `(f {:op op :changes paths})`
  for each operation done since, oldest first, in this process or any
  other, `paths` as `reads/changed-paths` answers. What no operation records,
  the project's description and settings, is told without `:op`. Answers a
  function that stops watching. An exception from `f` or the database is passed to `on-error` (printed by default)
  and watching goes on; an operation whose `f` threw is told again."
  ([reg project f] (watch reg project f {}))
  ([reg project f {:keys [interval on-error] :or {interval 1000 on-error #(.printStackTrace ^Throwable %)}}]
   (let [repo (or (registry/repo reg project) (throw (ex-info (str "No project " project) {:project project})))
         running (atom true)
         seen (atom (:id (first (ops/since (:conn repo) nil))))
         described #(when (registry/repo reg project) (project-entity reg project))
         last-described (atom (described))
         t (Thread.
            (fn []
              (while @running
                (try
                  (doseq [op (ops/since (:conn repo) @seen)
                          :let [dag (delay (history/commits (:conn repo)))]]
                    (f {:op op :changes (reads/changed-paths project op #(:change (@dag %)) (concat (keep (fn [[k c]] (when (:follows-code? c) k)) (:collections reg)) (own-kinds repo)))})
                    (reset! seen (:id op)))
                  (let [now (described)]
                    (when (not= now @last-described)
                      (f {:changes [[:projects (keyword project) :project] [:projects (keyword project) :remotes]]})
                      (reset! last-described now)))
                  (catch Throwable e (on-error e)))
                (try (Thread/sleep (long interval)) (catch InterruptedException _))))
            (str "clodolt-watch-" project))]
     (.setDaemon t true)
     (.start t)
     (fn [] (reset! running false) (.interrupt t)))))
