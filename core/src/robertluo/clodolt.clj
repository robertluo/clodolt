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

  Nothing here is done but by `transact`. A revision (`rev`) is a branch, a
  change id or a commit id, or a prefix of one. See docs/data-model.md."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.directory :as directory]
            [robertluo.clodolt.effects :as effects]
            [robertluo.clodolt.foreign :as foreign]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.mentions :as mentions]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.remote :as remote]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.writes :as writes]))

(defn- dag [repo] (history/commits (:conn repo)))

;; ---------------------------------------------------------------------------
;; Values and effects

(defn- me [] (let [u (System/getProperty "user.name")] {:user/name u :user/email (str u "@localhost")}))

(defn- registry-of
  "The registry `x` is (a connection to one), or names; nil the configured one."
  [x]
  (cond (:reg x) (:reg x) x (registry/open {:db x}) :else (registry/open)))

(defn- from!
  "Makes the databases of `parts`, [[name source]]."
  [parts]
  (doseq [[_ {:keys [commit files]}] parts]
    (when-not (and commit files) (throw (ex-info ":from is what `stored` answers" {:type :invalid-mutation}))))
  (db/from! parts))

(defn- connect-server [reg user founder?]
  (when (and founder? (empty? (registry/server-admins reg)))
    (registry/add-server-admin! reg (:user/name user)))
  {:server {:registry (:db reg)} :reg reg :author user :pull #(api/pull reg user %)})

(defn- connect-project [reg project user]
  (let [known (registry/repo reg project)
        conn (assoc known :name project :author user :collections (:collections reg) :formats (:formats reg) :checks (:checks reg)
                    :server-admin? #(registry/server-admin? reg (:user/name user))
                    :role-of #(registry/role-of reg (:user/name user) project)
                    :root #(api/pull reg user %))]
    (when-not (and known ((:role-of conn)))
      (throw (ex-info (str "No project " project) {:type :not-found :project project})))
    conn))

(defn- connect-database [db user immutable collections formats checks from]
  (let [db (or db (db/database-name))]
    (when from (from! [[db from]]))
    {:db db :conn (ops/open db) :immutable (set immutable) :collections collections :formats formats :checks checks
     :name db :author user :server-admin? (constantly true)}))

(defn connect
  "A connection to something effects are done to, for `:user`, an identity
  ({:user/name :user/email}; the process's user by default), who what is done
  through it is on behalf of. A project:

  - `{:project name}`: of the registry in database `:registry` (or a
    connection to it; the configured one by default), as the role `:user`
    holds in it allows;
  - `{:database name}`: the project in that database, made when missing, as
    an admin, no registry asked. `{}` is the configured database.
    With `:from`, what `stored` answers of a project, it is made as that one
    was, with all its history, and there must be none of its name.
    `:immutable` names its protected branches, #{\"main\"} by default: what
    they reach is not rewritten, and they only move forward;
  - `{:url url :project name}`: elsewhere, which another CloDolt serves,
    `:headers` being the credentials it takes, never stored (one of
    `remotes` will do). `:reach` is how: a function of the url and {:headers} that
    answers `:pull`, `robertluo.clodolt.http/pull` say, of the `server` component; or
    `:pull` itself is given, from a pattern to what the API there answers.

  A directory, `{:directory path}`, which need not exist yet. `:folder` is what else
  keeps it, another version control say, as `robertluo.clodolt.git/folder`, each
  optional: {:files, root -> the paths under it that are the project's, or nil when it
  cannot tell; :linked, dir -> called when `dir` was made a view}. Without, a
  directory's files are those that are not hidden. Or a server, what
  holds projects: `{:registry name}` here (nil is the configured one), or
  `{:url url}` elsewhere. With `:founder? true`, `:user` becomes the server's
  admin when it has none. A server here is made with `:from` too, what `stored` answers of
  one, all its projects with it: none of its databases may be there. `:collections` are what the projects of a server here
  hold besides what is told in docs/api.md, asked in process or wherever it is
  served. A project here has those of the server that is its `:registry`, or is given
  its own:

    {:evals {:schema [:map-of query answer]   ; Malli forms
             :read (fn [db query] answer)     ; the project's value, for the asker's role
             :follows-code? false}}           ; told by `watch` when a change's code is another

  `:server-collections` are what a server here holds itself besides its registry, for its
  admin alone, wherever it is asked:

    {:backups {:schema [:map-of query answer]
               :read (fn [query] answer)      ; nil where the collection is listed
               :write (fn [query value] answer)}}

  `:formats`, a list, are those files may be in that become entities where a project
  says so (`:kind/format`; docs/formats.md), `[robertluo.clodolt.markdown/format]` say: of
  a project here, a server's projects, or a directory, which needs those of what it shows.

  `:checks`, by name, are what decisions may name (`:decision/check`; docs/checks.md), of
  a project here or a server's projects:

    {:proofs {:known (fn [db commit] [{:in {:var/id id} :name \"a/f\" :why \"…\"}])
              :find (fn [db commit])}}

  `:known` answers what is found in a commit, at once, empty when all is well, and nil when
  that is not worked out yet: a protected branch does not move to it then. `:find` works it
  out, which may take long, and keeps it, for `:known` to answer: it is asked where a pull
  of `:violations` says `:check/run?`, for one thing at a time."
  ([] (connect {}))
  ([{:keys [project database user url immutable founder? collections server-collections formats checks folder from] dir :directory :or {immutable #{"main"}} :as to}]
   (when (= :git (:kind to)) (throw (ex-info (str url " is a Git repository, not a CloDolt") {:type :invalid-mutation})))
   (when (and from (contains? to :registry))
     (from! (registry/parts (or (:registry to) (registry/database)) from)))
   (doseq [[k {:keys [known find]}] checks]
     (when-not (and (keyword? k) (fn? known) (or (nil? find) (fn? find)))
       (throw (ex-info (str "A check is {name {:known (fn [db commit]) :find (fn [db commit])}}, not " k) {:type :invalid-mutation}))))
   (let [who (or user (me))
         formats (formats/by-name formats)
         reg #(cond-> (registry-of (:registry to)) (contains? to :collections) (assoc :collections collections)
                   server-collections (assoc :server-collections server-collections) (contains? to :formats) (assoc :formats formats)
                   checks (assoc :checks checks))]
     (cond
       (or url (:pull to)) (remote/connection-to to)
       dir {:directory (.getCanonicalPath (io/file dir)) :formats formats :folder folder}
       project (connect-project (reg) project who)
       (contains? to :registry) (connect-server (reg) who founder?)
       :else (connect-database database user immutable collections formats checks from)))))

(defn project-names
  "The names of the projects of `server`, a connection to one here, that its
  user holds a role in, each to be connected to. None of them is read: one
  that cannot be is no hindrance to the others."
  [{:keys [reg author]}]
  (vec (sort (keys (registry/visible reg (:user/name author))))))

(defn- directory? [x] (contains? x :directory))

(defn- here!
  "Throws when `x` is a project elsewhere, of which `what` is not to be had."
  [x what]
  (when (remote/remote? x) (throw (ex-info (str what ": bring it here first (incoming)") {:type :forbidden}))))

(defn role
  "The role project `conn` is held in, now: :reader, :member or :admin."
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
    (directory? conn) (directory/value conn)
    (remote/remote? conn) (remote/value conn)
    (:server conn) (throw (ex-info "A server is not a value: pull from its connection" {:type :forbidden}))
    :else (assoc conn :conn (ops/value (:conn conn)) :role-of (constantly (role conn)))))

(defn- project-stored [db]
  (when-not (and (value/value? (:conn db)) (value/stored? (:conn db)))
    (throw (ex-info "Only the value of a project, as `db` answers it, is stored" {:type :forbidden})))
  (db/kept @(:conn db)))

(defn- admin-stored [{:keys [reg author]}]
  (when-not (and reg (registry/server-admin? reg (:user/name author)))
    (throw (ex-info "How a server is stored is its admin's to know" {:type :forbidden})))
  (registry/stored reg))

(defn- unsound-in [conn]
  (let [;; those that can be read: what keeps them may be what is not there
        commits (try (when (ops/project-database? conn) (let [cs (history/commits conn)] (run! val cs) cs))
                     (catch Exception _ nil))
        bad (store/unsound conn (map :snapshot (vals commits)))
        cs (sort (for [[id c] commits :when (or (bad (:snapshot c)) (not= id (changes/commit-id c)))] id))
        files (sort (remove (into #{:log} (map :snapshot) (vals commits)) bad))]
    (not-empty (cond-> {} (seq cs) (assoc :commits (vec cs)) (seq files) (assoc :files (vec files)) (bad :log) (assoc :log? true)))))

(defn stored
  "Where all that the project of value `db` is, with its history, is kept, for a
  copy of it: {:id :commit :files}, the id of its store, that of the value there,
  and {name file}. The files never change, and later ones are only added; with
  `:commit`, they are what `connect` takes as `:from`.

  Of the connection to a server here, for its admin, it is that of its registry, its
  `:database`, and `:projects`, {database stored}, each with the `:project` it is;
  `:besides` are databases that no project of it is in."
  [db]
  (here! db "How a project elsewhere is stored is not told")
  (if (:server db)
    (admin-stored db)
    (project-stored db)))

(defn- of-parts
  "`(f source)` of what `stored` answered: of a server {database answer}, for those
  that have one."
  [f {:keys [projects database] :as source}]
  (if projects
    (not-empty (into {} (keep (fn [[db part]] (when-let [x (f part)] [db x]))) (registry/parts (or database "registry") source)))
    (f source)))

(defn unsound
  "What is stored of project `db` and is not there, or is not what its hash says:
  {:commits [commit-id] :files [asset-id] :log? true}, or nil when all of it is
  sound. It reads all there is. Of what `stored` answers, it is that of what would be
  made of it, which is made for that and dropped; of a server's, {database unsound}."
  [db]
  (here! db "How a project elsewhere is stored is not told")
  (if (:conn db)
    (unsound-in (:conn db))
    (of-parts #(try (db/trying % unsound-in)
                    ;; not even what it is made from
                    (catch clojure.lang.ExceptionInfo e (if (= :not-found (:type (ex-data e))) {:log? true} (throw e))))
              (if (:server db) (stored db) db))))

(defn pull
  "What `pattern` (lasagna-pattern) finds in `db`, whose collections are those
  of a project in docs/api.md: `(pull db '{:changes ?cs})` answers {cs [...]}.
  Answers {:errors [...]} for a pattern the schema does not allow. A project
  elsewhere is asked by its connection, for what it holds now; a server too,
  for its `:projects` and, a server admin, its `:registry` and `:admins`."
  [db pattern]
  (cond
    (:server db) ((:pull db) pattern)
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
  those after it; a UUID is the id it is to have. A query may hold the commit its effect was computed from,
  `:change/commit` or `:branch/commit`: it is refused (`:conflict`) when that
  is not where the change or branch is any more. `effects` may be
  {:tx-data effects :tx-meta {:description s}}, to say what the operation is.

  Answers {:db-before :db-after :tempids :left-out :operation}: the values
  before and after, the ids that temporary ones became, the comments and
  forms that were attached to a definition and that its new code is without,
  {id [text]}, and the log's entry, nil when nothing changed. A refusal is
  thrown: its ex-data holds `:type`, and the `:effect` refused with its
  `:index`.

  On a directory, effects are on `:files`, `:assets` and `:view`, most often
  those `view` answers; all are checked before any is done. Answers {:db-before
  :db-after :written}, the paths written or removed.

  On a project elsewhere they are commits, then one effect at most, as
  `outgoing` answers them. Answers {:db-before :db-after :operation}. On a
  server, one effect, on `:registry`: a project made, described, restored or
  purged, or on `:admins`: who is a server admin. Answers {:registry entity}, or
  {:admins entity}. A project's `:grants` and description,
  which its registry keeps, are effects on the project, each alone too."
  [conn effects]
  (when (or (:files conn) (:branches conn))
    (throw (ex-info "A value does not change: transact effects to its connection" {:type :forbidden})))
  (cond
    (directory? conn) (directory/transact conn effects)
    (remote/remote? conn) (remote/transact conn effects)
    (:server conn) (remote/transact-server conn effects)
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
  over: transacting refuses it (`:conflict`). With `:linked? true` an empty
  directory is where the project lives, too: one that lives in it keeps the
  layout it has. The project may be elsewhere: the change is read there."
  ([directory db rev] (view directory db rev {}))
  ([directory db rev opts] (directory/view directory db rev opts)))

(defn incoming
  "The effects on project `db` that bring it what project `there` has and it
  has not, worked out from the values of both, for `transact`: the commits its
  branches reach, and where they are, kept as branches named `main@origin`. A
  local branch of the same name moves along when nothing was added to it here;
  otherwise merge `main@origin` into it.

  `:remote` is what `there` is called here (\"origin\"); the first time, that
  is kept (`remotes`). On a new project, this makes a clone, not trusted until
  a server admin says so (`:project/trusted?`). Answers {:tx-data :report}:
  `:tx-data` is empty when there is nothing new; `:report` is {:commits n
  :branches [{:branch :commit :local}]}, `:local` being :same, :moved, :ahead,
  :diverged, or :untracked when there is no such branch here; `:rewritten?
  true` where the remote's branch is not one that went on.

  `there` may be {:tips {branch commit}} too: branches of what is no CloDolt,
  all it has, at commits that were brought here already (`commit-of`)."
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

(defn commit-of
  "The effect that gives a project what `directory`, a value, says as a commit
  that another version control made: on `:parents`, one commit or two that are
  here, as change `:change`, with its `:description`, `:author` ({:user/name
  :user/email}) and `:date`. No branch reaches it until `incoming` says where
  one is.

  Matched with its parent, or with what CloDolt merges two to, what is the
  same keeps its id, and renames are inferred. Answers {:tx-data :commit
  :report}, `:same?` whether it says what its first parent does, and
  `:differing`, the paths of files that do not say what the commit does: there
  are to be none. `:known` is what was read of its libraries: given as `:was`
  for the next commit in the same folder, it spares reading them again. Throws
  `:unreadable` where the files cannot be read as a project.

  With `:like`, a commit here whose files those are, in place of `directory`,
  nothing is read: it says the same, every id included."
  [db directory {:keys [like] :as told}]
  (here! db "A project elsewhere takes no commits of another kind")
  (if like
    (foreign/alike db like told)
    (foreign/commit (project/known (:directory directory)) db directory told)))

(defn unsent
  "The commits `branch` of `db` reaches and none of `since`, commits, do,
  parents first, for another version control to be told: [{:commit :change
  :parents :description :author :date :conflict?}], the last whether it holds
  open conflicts. Nil when there is no such branch."
  [db branch since]
  (here! db "What a project elsewhere has is not sent on")
  (remote/unsent db branch since))

(defn laid-out
  "What is to be written into `directory`, a value, which says what the first
  parent of commit `c` of `db` does, for it to say what `c` does: {:write
  {path {:text} or {:content :executable?}}}, nil for a file that goes. What
  is said there already stays as it is laid out. `:others`, {path file} of its
  other parents each, are where a file is taken from that says it there.
  `:known` is what was read of its libraries, given as `:was` the next time."
  [db directory c opts]
  (here! db "Code of a project elsewhere is not read")
  (foreign/laid-out (project/known (:directory directory)) db directory c opts))

(defn differing
  "The paths of the files of `directory`, a value, that do not say what commit
  `c` of `db` does, read anew: {:differing [path]}, and `:known` as `laid-out`
  has it, which takes `:was` too."
  [db directory c opts]
  (here! db "Code of a project elsewhere is not read")
  (foreign/differing (project/known (:directory directory)) db directory c opts))

(defn first-commits
  "What each change of `db` was when it got here, those no branch reaches too:
  {change-id commit}."
  [db]
  (here! db "The commits of a project elsewhere are not listed")
  (into {} (map (juxt :change :commit)) (sort-by (comp - :at) (vals (force (:commits (ops/state (:conn db))))))))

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

(defn sources
  "The text of the change at `rev`, definition by definition as each is laid
  out in its file: [{:path :ns :units [{:id :name :kind :text}]}], the units
  of a file in order, one in conflict with `:conflict? true` and no text. Only
  of the files whose path is `wanted?`."
  ([db rev] (sources db rev any?))
  ([db rev wanted?]
   (here! db "Code of a project elsewhere is not read")
   (clj/sources (graph db rev) wanted?)))

(defn excerpt
  "What definitions of the change at `rev` take to run on `platform` (`:clj`,
  `:cljs`, `:bb`): they, `names` (\"a.util/helper\", or the ids of vars), and what
  they reach. {:namespaces [{:ns :path :units [{:id :name :text}]}] :outside
  [{:name :by}]}: the first of `:units` is the ns form, with the requires still
  needed; `:outside` is what is used of libraries and of the language, by which
  of them."
  [db rev names platform]
  (here! db "Code of a project elsewhere is not read")
  (let [g (graph db rev)
        named (delay (into {} (for [[id v] (:vars g) :when (:unit v)] [(str (get-in g [:namespaces (:ns v) :name]) "/" (:name v)) id])))]
    (clj/excerpt g platform
                     (for [n names]
                       (or (if (uuid? n) (when (get-in g [:vars n :unit]) n) (@named (str n)))
                           (throw (ex-info (str "No definition " n " in the change") {:type :not-found})))))))

(defn files
  "The files the change at `rev` says there are, of those whose path is `wanted?`:
  {path {:text} or {:content :executable?}}, for whatever keeps them elsewhere
  than in a directory that is a view (`view`)."
  ([db rev] (files db rev any?))
  ([db rev wanted?]
   (here! db "The files of a project elsewhere are not read")
   (layout/files-of (formats/as-shown (:formats db) (graph db rev) wanted?) wanted?)))

(defn classpath
  "The classpath of the project in directory `path`, as `clojure -Spath` has it
  with the aliases that add to it; nil when it has no deps.edn."
  [path]
  (clj/classpath path))

(defn affected
  "What the change at `rev` has different from its first parent, or from the
  change at `base`, and what in it depends on that:

    {:changed [{:in :name :file :how}] :direct [{:in :name :file :uses}]
     :reached [{:in :name :file}] :tests [namespace-name]
     :decisions [{:in :name :why :about}] :entities [{:in :kind :name :about}]}

  `:changed` is what differs, `:how` a set of :added :removed :renamed
  :arguments (what callers must pass) :body :examples :requires :text (docs,
  comments, spelling); `:direct` what uses one of those whose doing changed, `:uses`
  naming them; `:reached` what uses those, and so on; `:tests` the test
  namespaces among them; `:decisions` those about something whose doing
  changed, to be read again; `:entities` those of the project's own kinds that
  refer to such a thing, sections of its docs say. `:in` is the id `pull` takes, {:definition/id id} say.

  It goes by the references in the graph, so it is at least these: what is
  called through data, a var looked up by name or a macro not expanded is
  not seen, nor what a file that is no code is for."
  ([db rev]
   (let [d (dag db)
         c (history/resolve-rev db d rev)]
     (affected/affected (if-let [p (first (:parents (d c)))] (history/graph-at db p) {}) (history/graph-at db c))))
  ([db base rev]
   (affected/affected (graph db base) (graph db rev))))

(defn tests
  "The tests of the change at `rev`, by name, and what each result follows from,
  once for each platform it runs on (`:platforms`; the JVM where none is declared):

    [{:in :name :file :platform :clj :key :reaches [var-name] :examples? true
      :impure [{:in :name :file :asks [name]}] :chance? true}]

  A test is a `deftest`, or, `:examples?`, a definition with examples of itself in
  its metadata, {[argument …] what is returned}:

    (defn half {:examples {[4] 2, [3] ratio?}} [n] (/ n 2))

  `:key` is the hash of the code it reaches, the libraries' versions among it:
  a result holds wherever the key is the same, in another change or on another
  machine. Not one with `:impure`, which says what it reaches that asks the
  world: files, threads, the clock, chance, or what is marked `^:impure`.
  `^{:impure false}` on a name says that what is under it does not count, its
  answer being always the same. `:chance?` when it makes up what it tries. A
  library is taken to be pure where nothing marks its caller: see `libraries`.

  `:directory` is there when the project is for that platform in some directories
  only: the one it is in, by whose deps.edn or bb.edn it runs. One that no platform
  of the project's takes is {:in :name :file :nowhere? true}."
  [db rev]
  (clj/tests (graph db rev)))

(defn platforms-ignored
  "The platforms the change at `rev` says its project is for that code does not run on
  here, as `:cljr`: their tests are told of nowhere, unless another takes them."
  [db rev]
  (vec (platforms/ignored (graph db rev))))

(defn- untested-since [db base c]
  (if base (clj/untested (history/graph-at db base) (history/graph-at db c)) (clj/untested (history/graph-at db c))))

(defn untested
  "What the change at `rev` adds that no pure test reaches, so whose logic nothing
  checks: [{:in :name :file}], definitions that are new, or do something else, or
  were reached before. `:impure? true` are those that ask the world: they should have
  no logic to check. `:connected? true` are those that a test which asks the world
  reaches.

  With `base`, a revision, what was not so in that; with nil, all there is. A test
  reaches what it may use, called or not: what is not here may not be tested either."
  ([db rev]
   (let [d (dag db), c (history/resolve-rev db d rev)]
     (untested-since db (first (:parents (d c))) c)))
  ([db base rev]
   (let [d (dag db)]
     (untested-since db (some->> base (history/resolve-rev db d)) (history/resolve-rev db d rev)))))

(defn- unused-since [db base c]
  (if base (clj/unused mentions/called (history/graph-at db base) (history/graph-at db c)) (clj/unused mentions/called (history/graph-at db c))))

(defn unused
  "The definitions that nothing in the project uses since the change at `rev`, new
  or not used any more: [{:in :name :file}]. `:by` names those that use one and are
  unused themselves, `:tested? true` are those that only tests use, and
  `:private? true` those that nothing outside may use: a public one may be there
  for who uses the project.

  With `base`, a revision, those that were not so in that; with nil, all there
  are. What may be a use counts as one: what is here is surely named by nothing."
  ([db rev]
   (let [d (dag db), c (history/resolve-rev db d rev)]
     (unused-since db (first (:parents (d c))) c)))
  ([db base rev]
   (let [d (dag db)]
     (unused-since db (some->> base (history/resolve-rev db d)) (history/resolve-rev db d rev)))))

(defn holds?
  "Whether a require edge of a graph is there on `platform`, `:clj`, `:cljs`, `:bb` or
  `:cljr`: one in a reader conditional is only where its branch is taken."
  [edge platform]
  (clj/holds? edge platform))

(defn libraries
  "The libraries called in the change at `rev` by code that has no `:impure` mark,
  and what calls them: [{:name :by [{:in :name :file}]}]. Whether they ask the
  world is for a person to say, with a mark, or `tests` takes them to be pure."
  [db rev]
  (clj/libraries (graph db rev)))

(defn stale-uses
  "Uses written for what the used was before someone else changed it, which is
  no conflict, so nothing else tells of them: one side of a merge added a
  use of what the other side changed; or a change was rebased, as when one
  under it was rewritten, and uses what is other there now. Answers

    [{:in :name :file :side change-id :uses [{:in :name :how}]}]

  `:side` is the change that added the uses, `:how` #{:arguments}, which likely
  breaks them, or #{:body}, which may be fine.

  - `(stale-uses db rev)`: those in the change at `rev`, until the user or the
    used is edited there;
  - `(stale-uses db)`: those in every change that can be rewritten, `:change`
    saying which: what is new in a transaction's `:db-after` is what it did;
  - `(stale-uses db a b)`: those that merging `a` and `b`, or rebasing one on
    the other, would make.

  Worked out when asked for, never kept: from the versions a change has had
  here, so not of a rebase done elsewhere. At least these, as with
  `affected`."
  ([db] (history/open-stale-uses db))
  ([db rev]
   (history/stale-uses-in db (history/resolve-rev db (dag db) rev)))
  ([db a b]
   (let [d (dag db)]
     (history/stale-uses db (history/resolve-rev db d a) (history/resolve-rev db d b)))))

(defn dead-names
  "The names in the texts of the project's own kinds, its docs say, that are said
  as those of its code are and are nothing's, in the change at `rev`, or in a
  directory's files: [{:in :kind :name :attribute :names}], `api/gone` say, where
  `api` is a namespace of the project's. Some were something once, and some may
  be meant so."
  ([directory] (directory/dead-names directory))
  ([db rev] (mentions/dead-names (graph db rev))))

(defn violations
  "What the change at `rev` adds that its decisions (`:decisions`) are
  against: what their rules find in it and not in what it sits on. Answers

  [{:decision id :name :why :enforced? :found [{:in :name :file :with}]}]

  `:in` is what a rule's ?unit is, or else its ?var or ?ns, `:with` the names
  of the others it has. Of a rule that does not run, or is not as its examples
  say, `:error` says why. What a check finds (`:decision/check`) is there too,
  with `:check`, each thing found saying `:why`; `:state` is `:unknown` where
  that is not worked out yet, `:running` while it is being so. With `base`, a
  revision, what was not in that; with nil, all there is.

  Nothing is refused for them when a change is written; a protected branch
  does not move to what adds one to it that is `:enforced?`.

  Of the value of a directory, `(violations directory)`: all in its files that
  the decisions in them are against, in no project."
  ([directory] (directory/violations directory))
  ([db rev]
   (history/violations-in db (history/resolve-rev db (dag db) rev)))
  ([db base rev]
   (let [d (dag db)]
     (history/violations db (when base [(history/resolve-rev db d base)]) (history/resolve-rev db d rev)))))

(defn conflicts
  "The conflicts open in the change at `rev`: [{:id :kind :subject :tag}], `:tag`
  being how the markers of one name it in a file."
  [repo rev]
  (let [g (graph repo rev)]
    (vec (for [c (sort-by (comp str :id) (vals (:conflicts g)))]
           {:id (:id c) :kind (:kind c) :tag (clj/conflict-tag (:id c))
            :subject (case (:kind c)
                       :unit (let [u (get-in g [:units (:unit c)])]
                               (str (get-in g [:files (:file u) :path]) " "
                                    (or (get-in g [:vars (:var u) :name]) (name (:kind u)))))
                       (:rename :name-clash) (get-in g [:vars (:var c) :name])
                       :order (clj/called g (first (:units c)))
                       :decision (get-in g [:decisions (:decision c) :name])
                       :asset (:path c)
                       (:entity :kind) (kinds/subject c))}))))

(defn change
  "The change at `rev`, as `:changes` has it, in a project here or elsewhere. Of
  one here in several versions, the one whose commit or branch `rev` is."
  [db rev]
  (if (remote/remote? db)
    ('change (first (remote/change db rev)))
    (let [d (dag db)]
      ('c (pull db {:changes {{:change/commit (history/resolve-rev db d rev)} '?c}})))))

(defn move
  "The effects that move a definition of the change at `rev` to namespace `to`,
  by name, or by its id where several have the name. `what` is the definition's id, its var's, or the var's name:

    (transact conn (move db change \"a.util/helper\" \"a.text\"))

  What uses it goes on doing so: its uses are spelled, and namespaces required,
  as that takes; the var keeps its id, and what is decided about it. `with`
  and `transact` refuse it, saying why, when it cannot be: a private var would
  be used from another namespace, namespaces would depend on each other in a
  circle, the name is taken."
  [db rev what to]
  (here! db "Code of a project elsewhere is not moved")
  (let [c (change db rev)
        g (graph db rev)
        none (fn [x] (throw (ex-info (str "No " x " in change " (:change/id c)) {:type :not-found})))
        ns-named (fn [nm]
                   (let [ids (keep #(when (or (= nm (:name %)) (= nm (:id %))) (:id %)) (vals (:namespaces g)))]
                     (when (next ids) (throw (ex-info (str "Several namespaces are named " nm ": say which by its id") {:type :invalid-mutation})))
                     (first ids)))
        var-id (if (string? what)
                 (let [[n v] (str/split what #"/" 2)
                       n (ns-named n)]
                   (or (some #(when (and n (= n (:ns %)) (= v (:name %))) (:id %)) (vals (:vars g))) (none what)))
                 what)
        unit (if (contains? (:units g) var-id) var-id (or (get-in g [:vars var-id :unit]) (none (str "definition of " what))))
        target (ns-named to)
        file (or (some #(when (and target (= target (:ns %))) (:path %)) (vals (:files g))) (none (str "namespace " to)))]
    [[:definitions {:change/id (:change/id c) :change/commit (:change/commit c) :definition/id unit} {:definition/file file}]]))

(defn squash
  "The effects that fold every change after the one at `from`, up to the one at
  `to`, into `from`: it keeps its id, holds what `to` does, and has all their
  descriptions, oldest first. What is on top of them is rebased.

    (transact conn (squash db \"kmoq\" \"topic\"))

  Refused when they are not one line of changes, a merge being none; `with` and
  `transact` refuse it when `from` is immutable. Another description is one
  more effect, on `:changes`, after those of `:tx-data`."
  [db from to]
  (here! db "Changes of a project elsewhere are not squashed")
  (let [{:keys [base changes]} (history/stack db from to)
        short-id #(subs % 0 12)]
    {:tx-data (mapv (fn [c] [:operations nil {:op/kind :squash :op/change c}]) changes)
     :tx-meta {:description (str "Squash " (count changes) (if (next changes) " changes" " change") " up to "
                                 (short-id (first changes)) " into " (short-id base))}}))

(defn op-log
  "The operations, newest first, at most `limit`: [{:id :kind :description :user
  :time :heads :changes :undoes :restores :change}], `:changes` being how
  branches moved, [[branch from to]]."
  ([db] (op-log db 20))
  ([db limit] (ops/log (:conn db) limit)))

(defn settings
  "What is set for project `db` that no operation records: {:directory
  :test-command :remotes}, those there are, and `:trusted? false` when its code
  is from outside and no one has said it may run."
  [db]
  (here! db "The settings of a project elsewhere are not read")
  (ops/settings (:conn db)))

(defn data-directory
  "Where databases are on this machine, for what is to be kept beside them."
  []
  (db/data-dir))

(defn remotes
  "The projects elsewhere that project `db` knows: {name {:url :project}},
  each to be connected to, but for those of `:kind` :git
  (`robertluo.clodolt.git.remote`)."
  [db]
  (ops/remotes (:conn db)))

;; ---------------------------------------------------------------------------
;; Serving

(defn schema
  "What `role` may do in a project, collection by collection: {collection
  {:query :create :update :delete}}, those there are, Malli schemas; those
  that take no writes aside."
  [role]
  (into {} (for [k (cons :commits (concat [:project :grants :changes :branches :operations] (keys writes/code-key)))
                 :let [w (schema/writes role k)] :when w]
             [k w])))

(defn api
  "The API of the projects of server `conn` as `user` (an identity) has it, for what
  serves it (`robertluo.clodolt.http/handler`) or lasagna-sync: {:data :schema}."
  [conn user]
  ((api/api-fn (:reg conn)) {:user user}))

(defn watch
  "Calls `(f {:op op :changes paths})` for each operation done to project
  `project` of server `conn` from now on, by any process, `paths` being where
  the API's data changed, as lasagna-sync's `notify` takes them; without `:op`
  when it is the project's description or settings. Reads the log
  every `:interval` ms (1000). Answers a function that stops watching."
  ([conn project f] (watch conn project f {}))
  ([conn project f opts] (api/watch (:reg conn) project f opts)))
