(ns robertluo.clodolt
  "CloDolt: Clojure code kept as a graph in Datahike. This namespace is the
  way in; those under it are details.

  `connect` to a project; `db` answers it as a value, which `pull` and `code`
  read. What is to be done to it is data, effects: `with` answers the value
  they would make of one, `transact` does them. A directory is connected to
  in the same way: `edits` works out the effects that bring a project what it
  says, `view` those that make it show a change. So is a project elsewhere:
  `incoming` and `outgoing` are what each side has and the other has not. See
  docs/api.md, In process.

  The functions ending in `!` are on their way out: they take a connection
  (`repo`) and do one thing each. A revision (`rev`) is a branch, a change id
  or a commit hash, or a prefix of one. See docs/data-model.md."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.directory :as directory]
            [robertluo.clodolt.effects :as effects]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.remote :as remote]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.view :as view]))

(defn repo
  "A handle on the repository in database `:db` (the configured one by
  default), made when missing. `:immutable` names the protected branches, #{\"main\"} by default:
  the commits they reach cannot be rewritten, and they only move forward."
  ([] (repo {}))
  ([{:keys [db immutable] :or {immutable #{"main"}}}]
   (let [db (or db (db/database-name))]
     {:db db :conn (ops/open db) :immutable (set immutable)})))

(defn- dag [repo] (history/commits (:conn repo)))

;; ---------------------------------------------------------------------------
;; Values and effects

(defn connect
  "A connection to a directory, `{:directory path}`, which need not exist
  yet; to a project elsewhere, `{:url url :project name}`, which another
  CloDolt serves, `:headers` being the credentials it takes, never stored
  (one of `remotes` will do); or to a project here, for `:user`, an identity ({:user/name
  :user/email}; the process's user by default), who what is done through it
  is on behalf of:

  - `{:project name}`: of the registry in database `:registry` (the
    configured one by default), as the role `:user` holds in it allows;
  - `{:database name}`: the project in that database, made when missing, as
    an admin, no registry asked. `{}` is the configured database."
  ([] (connect {}))
  ([{:keys [project database user url] dir :directory reg :registry :as to}]
   (cond
     (or url (:pull to)) (remote/connection-to to)

     dir {:directory (.getCanonicalPath (io/file dir))}

     project
     (let [reg (registry/open (if reg {:db reg} {}))
           known (registry/repo reg project)
           conn (assoc known :name project :author user :server-admin? #(registry/server-admin? reg (:user/name user))
                       :role-of #(registry/role-of reg (:user/name user) project))]
       (when-not (and known ((:role-of conn))) (throw (ex-info (str "No project " project) {:type :not-found :project project})))
       conn)

     :else
     (let [r (repo (if database {:db database} {}))]
       (assoc r :name (:db r) :author user :server-admin? (constantly true))))))

(defn- directory? [x] (contains? x :directory))

(defn- here!
  "Throws when `x` is a project elsewhere, of which `what` is not to be had."
  [x what]
  (when (remote/remote? x) (throw (ex-info (str what ": bring it here first (incoming)") {:type :forbidden}))))

(defn- role
  "The role `conn` is held in, now."
  [{:keys [role-of] :as conn}]
  (or (if role-of (role-of) :admin)
      (throw (ex-info (str "No role in project " (:db conn)) {:type :forbidden}))))

(defn db
  "The project, or the directory, at `conn` as it is now: a value, which never
  changes. What reads a project takes it; `edits` and `view` take both. Of a
  project elsewhere it is where the branches are, for `incoming` and
  `outgoing`."
  [conn]
  (cond
    (directory? conn) (directory/value (:directory conn))
    (remote/remote? conn) (remote/value conn)
    :else (assoc conn :conn (ops/value (:conn conn)) :role-of (constantly (role conn)))))

(defn pull
  "What `pattern` (lasagna-pattern) finds in `db`, whose collections are those
  of a project in docs/api.md: `(pull db '{:changes ?cs})` answers {cs [...]}.
  Answers {:errors [...]} for a pattern the schema does not allow. A project
  elsewhere is asked by its connection, for what it holds now."
  [db pattern]
  (cond
    (not (remote/remote? db)) (api/pull-project db (role db) pattern)
    (:branches db) (here! db "The value of a project elsewhere is not read")
    :else ((:pull db) pattern)))

(defn code
  "The code of the change at `rev` (a branch, a change id or a commit id, or
  a prefix of one) in `db` as a Datahike database value, to be queried with
  Datalog, joined with another's if need be. Its attributes are in
  docs/data-model.md, Storage."
  [db rev]
  (here! db "The code of a project elsewhere is not read")
  (store/snapshot-db (:conn db) (history/snapshot-of db (history/resolve-rev db (dag db) rev))))

(defn with
  "What `transact` would make of `db`: its answer, with nothing written
  anywhere. `:db-after` is a value like any other: to be read, or to have
  more effects tried on it."
  [db effects]
  (here! db "Effects are not tried on a project elsewhere")
  (if (directory? db)
    (directory/with db effects)
    (effects/with db (role db) effects)))

(defn transact
  "Does `effects` to the project at `conn`, in order, as one operation: all of
  them or, when one is refused, none. It is one entry of the operation log,
  undone as one.

  An effect is [collection query value], a write of docs/api.md: query nil
  creates, value nil deletes.

    [[:changes  nil {:change/id :fix :change/parents [\"main\"]}]
     [:vars     {:change/id :fix :var/id v} {:var/name \"assist\"}]
     [:branches {:branch/name \"main\"} {:branch/change :fix}]]

  A keyword as an id is a temporary one, naming what an effect creates to
  those after it. A query may hold the commit its effect was computed from,
  `:change/commit` or `:branch/commit`: it is refused (`:conflict`) when that
  is not where the change or branch is any more. `effects` may be
  {:tx-data effects :tx-meta {:description s}}, to say what the operation is.

  Answers {:db-before :db-after :tempids :operation}: the values before and
  after, the ids that temporary ones became, and the log's entry, nil when
  nothing changed. A refusal is thrown: its ex-data holds `:type`, and the
  `:effect` refused with its `:index`.

  On a directory, effects are on `:files`, `:assets` and `:view`, most often
  those `view` answers; all are checked before any is done. Answers {:db-before
  :db-after :written}, the paths written or removed.

  On a project elsewhere they are commits, then one effect at most, as
  `outgoing` answers them. Answers {:db-before :db-after :operation}."
  [conn effects]
  (when (or (:files conn) (:branches conn))
    (throw (ex-info "A value does not change: transact effects to its connection" {:type :forbidden})))
  (cond
    (directory? conn) (directory/transact (:directory conn) effects)
    (remote/remote? conn) (remote/transact conn effects)
    :else (effects/transact conn (role conn) effects)))

(defn edits
  "The effects on a project that bring it what a directory says, worked out from
  the values of both, for `transact`:

  - of a view of a change (`view`), what was edited in it: written into the
    change, or a new one on top when it is immutable; merged when the change
    went on since;
  - of any other directory, all of the project in it, as one change that
    `:branch` (\"main\"), which must hold no code yet, moves to.

  Text is read here: renames are inferred, and `:expand? true` expands unknown
  macros, which runs the directory's code. Answers {:tx-data :tx-meta
  :report}: `:tx-data` is empty when there is nothing to bring; `:report` says
  what was found. The change written is the operation's `:op/change`."
  ([directory db] (edits directory db {}))
  ([directory db opts] (directory/edits directory db opts)))

(defn view
  "The effects on a directory that make it show the change at `rev` of project
  `db`, worked out from the values of both, for `transact`. An empty directory,
  or one not there yet, gets all of its files (laid out by zprint `:options`);
  one the project lives in already, a Git clone say, is left as it is, and
  must say what the change says; a view of another change gets what differs.

  Refused when a view holds edits: bring them to the project first (`edits`).
  With `:edits-taken? true` they are known to be in the change, being those
  just brought there. A file edited after `directory` was read is not written
  over: transacting refuses it (`:conflict`)."
  ([directory db rev] (view directory db rev {}))
  ([directory db rev opts] (directory/view directory db rev opts)))

(defn incoming
  "The effects on project `db` that bring it what project `there` has and it has
  not, worked out from the values of both, for `transact`: the commits its
  branches reach, and where they are, kept as branches named `main@origin`. A
  local branch of the same name moves along when nothing was added to it
  here; otherwise merge `main@origin` into it.

  `:remote` is what `there` is called here (\"origin\"); the first time, that is
  kept (`remotes`). On a new project, this makes a clone. Answers {:tx-data
  :report}: `:tx-data` is empty when there is nothing new; `:report` is
  {:commits n :branches [{:branch :commit :local}]}, `:local` being :same,
  :moved, :ahead, :diverged, or :untracked when there is no such branch here."
  ([db there] (incoming db there {}))
  ([db there opts] (here! db "A project elsewhere is brought nothing") (remote/incoming db there opts)))

(defn outgoing
  "The effects on project `there` that bring it what `:branches` ([\"main\"]) of
  `db` have and it has not, worked out from the values of both, for `transact`:
  commits, and its branches of these names moved forward to them, all or none.
  Refused (`:conflict`) when a branch there has what is not here, and for
  changes with open conflicts. Answers {:tx-data :report}, `:report` being
  {:commits n :branches [{:branch :from :to}]}.

  `(incoming db (:db-after r))`, `r` being what transacting them answers,
  then notes here where its branches are."
  ([db there] (outgoing db there {}))
  ([db there opts] (here! db "What a project elsewhere has is not sent on") (remote/outgoing db there opts)))

;; ---------------------------------------------------------------------------
;; Reading

(defn log
  "The changes some branch reaches, newest first: [{:change :commit :parents
  :description :author :date :branches :immutable?}]."
  [repo]
  (history/log repo))

(defn graph
  "The graph of the change at `rev`."
  [repo rev]
  (history/graph-at repo (history/resolve-rev repo (dag repo) rev)))

(defn conflicts
  "The conflicts open in the change at `rev`: [{:id :kind :subject}]."
  [repo rev]
  (let [g (graph repo rev)]
    (vec (for [c (sort-by (comp str :id) (vals (:conflicts g)))]
           {:id (:id c) :kind (:kind c)
            :subject (case (:kind c)
                       :unit (let [u (get-in g [:units (:unit c)])]
                               (str (get-in g [:files (:file u) :path]) " "
                                    (or (get-in g [:vars (:var u) :name]) (name (:kind u)))))
                       (:rename :name-clash) (get-in g [:vars (:var c) :name])
                       :asset (:path c))}))))

;; ---------------------------------------------------------------------------
;; Changes

(defn new!
  "A new change on top of `revs`: one parent, or two for a merge, whose
  conflicts are recorded in it. Answers {:change :commit :conflicts :repairs}."
  ([repo revs] (new! repo revs {}))
  ([repo revs opts] (history/new! repo revs opts)))

(defn amend!
  "Makes `(f graph)` the content of the change at `rev`; its descendants are
  rebased. `f` must answer a consistent graph (see docs/data-model.md, The
  graph): one with an edge to nothing is refused."
  [repo rev f]
  (history/amend! repo rev f))

(defn describe! [repo rev description] (history/describe! repo rev description))
(defn abandon! [repo rev] (history/abandon! repo rev))
(defn squash! [repo rev] (history/squash! repo rev))
(defn rebase! [repo rev dest] (history/rebase! repo rev dest))
(defn set-branch! [repo branch rev] (history/set-branch! repo branch rev))
(defn delete-branch! [repo branch] (history/delete-branch! repo branch))

(defn merge!
  "Merges `from` into branch `into`: a new change with both as parents, and
  `into` pointed at it. Answers new!'s answer."
  [repo into from]
  (ops/op! (:conn repo)
           (fn [_] {:kind :merge :description (str "Merge " from " into " into)})
           #(let [r (history/new! repo [into from] {:description (str "Merge " from " into " into)})]
              (history/set-branch! repo into (:change r))
              r)))

;; ---------------------------------------------------------------------------
;; Operation log

(defn op-log
  "The operations, newest first, at most `limit`."
  ([repo] (op-log repo 20))
  ([repo limit] (ops/log (:conn repo) limit)))

(defn undo! [repo] (ops/undo! (:conn repo)))
(defn restore! [repo op] (ops/restore! (:conn repo) op))

;; ---------------------------------------------------------------------------
;; Other machines (see `robertluo.clodolt.remote`)

(defn clone!
  "A repo in new database `db`, a clone of project `:project` at `:url`, where
  another CloDolt serves its API. `opts` may hold `:headers`, the credentials
  it takes. Answers {:repo :commits :branches}."
  [db opts]
  (let [r (remote/clone-to-database! #(repo {:db %}) db opts)]
    (assoc r :repo (repo {:db db}))))

(defn remotes
  "The projects elsewhere that project `db` knows: {name {:url :project}}, each to
  be connected to."
  [db]
  (remote/remotes db))
(defn set-remote! [repo name opts] (remote/set-remote! repo name opts))

(defn fetch!
  "Gets what is new in a remote; `main` moves along when nothing was added
  to it here, and is `main@origin` as the remote has it."
  ([repo] (remote/fetch! repo))
  ([repo opts] (remote/fetch! repo opts)))

(defn push!
  "Sends a remote what `:branches` ([\"main\"]) hold, and moves its branches
  forward to it."
  ([repo] (remote/push! repo))
  ([repo opts] (remote/push! repo opts)))

;; ---------------------------------------------------------------------------
;; Projects and views

(defn import!
  "Reads the project at directory `root` onto `:branch` (main by default),
  which must hold no graph yet, as one change. A directory with no Clojure
  in it, an empty one say, starts a project with nothing in it yet. With `:expand? true`, unknown
  macros are expanded, running the project's code. Records `root` as the
  project's directory (`ops/settings`). Answers {:change :commit :files
  :assets :units :nodes :expansion-errors}."
  ([repo root] (import! repo root {}))
  ([repo root {:keys [branch expand?] :or {branch "main"}}]
   (let [title (str "Import " (.getName (.getCanonicalFile (io/file root))))
         r (ops/op! (:conn repo) (constantly {:kind :import :description title})
                     (fn []
                       (let [tip (get (ops/heads (:conn repo)) branch)
                             _ (when (seq (:files (history/graph-at repo (or tip (throw (ex-info (str "No branch " branch) {}))))))
                                 (throw (ex-info "The branch already holds a graph; import needs an empty one" {})))
                             {srcs :sources :keys [assets]} (project/read-project root)
                             cp (project/classpath root)
                             ex (when expand? (project/expansion root cp srcs))
                             g (assoc (graph/build srcs {:externals (project/externals root cp) :expansion ex}) :assets assets)
                             {:keys [change commit]} (history/commit-on! repo branch g title)]
                         {:change change
                          :commit commit
                          :files (count (:files g))
                          :assets (count assets)
                          :units (count (:units g))
                          :nodes (reduce + (map #(count (mapcat (partial tree-seq :children :children) (:items %)))
                                                (vals (:units g))))
                          :expansion-errors (vec (for [[path {:keys [errors]}] ex, e errors] (str path ": " e)))})))]
     ;; where its tests run beside (robertluo.clodolt.test-run)
     (ops/set-setting! (:conn repo) :directory (.getCanonicalPath (io/file root)))
     r)))

(defn export!
  "Writes the file view of the change at `rev` (a branch, a change id or a
  commit hash, or a prefix of one) to directory `dir`, which must be empty
  or not exist yet: a working copy of the change, through the API in this
  process (see `robertluo.clodolt.working-copy`). `sync!` writes it back.
  Answers the paths written."
  ([repo rev dir] (export! repo rev dir view/default-options))
  ([repo rev dir options]
   (let [d (dag repo)
         c (history/resolve-rev repo d rev)
         branch? (and (contains? (ops/heads (:conn repo)) rev) (not (history/hidden? rev)))]
     (working-copy/checkout! (api/local repo (:author repo))
                             (cond-> {:project (:db repo) :change (:change (d c)) :dir dir :options options}
                               branch? (assoc :branch rev))))))

(defn sync!
  "Writes the edits of the view in `dir` into its change, as one operation:
  the change is amended (its descendants rebased); when immutable, a new
  change on top of it holds them, which the view then belongs to; when the
  change was rewritten since the view was taken, the edits are merged into
  it, conflicts recorded. Conflicts whose markers are gone are resolved;
  what the edits changed without it being edited is rewritten in the view.
  Refuses when an edit deletes a var still used. Answers a report with
  :change and :commit, :commit nil when nothing changed (see
  `working-copy/sync!`)."
  ([repo dir] (sync! repo dir {}))
  ([repo dir opts]
   (working-copy/sync! (api/local repo (:author repo)) dir opts)))
