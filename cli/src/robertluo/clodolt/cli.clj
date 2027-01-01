(ns robertluo.clodolt.cli
  "The clodolt command: a thin layer over the API, `robertluo.clodolt`. What is
  asked for is told by `cli.command`, what is said by `cli.text`; here it is
  done. Alone it serves the API and live editing; what it is to serve besides is
  given to `main`, by who puts the components together."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.cli.command :as command]
            [robertluo.clodolt.cli.text :as text]
            [robertluo.clodolt.http :as http]
            [robertluo.clodolt.server :as server])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute))
  (:gen-class))

(defn- asked-database "The database CLODOLT_DATABASE names, if it does." [] (System/getenv "CLODOLT_DATABASE"))

(defn- fail [msg] (throw (ex-info msg {})))

;; ---------------------------------------------------------------------------
;; Reading

(defn- change-at "What names the change at `rev` in an effect." [db rev] (command/named (clodolt/log db) (clodolt/change db rev)))

(defn- change-now
  "`change`, one of `before`, as it is in `after`."
  [before after change]
  (clodolt/change after (command/named-now (clodolt/log before) (clodolt/log after) change)))

(defn- open-in [db id]
  {:conflicts (clodolt/conflicts db id) :stale (clodolt/stale-uses db id) :violations (clodolt/violations db id)})

(defn- stale-in [db id] {:in (clodolt/stale-uses db id) :all (clodolt/stale-uses db)})

(defn- project-at
  "What the view that `d`, a directory's value, is belongs to: the project
  where it was taken from, or the one at `conn` (a delay)."
  [connect {:keys [view directory]} conn]
  (cond (nil? view) (fail (str directory " is not a view: export or link it first"))
        (:server view) (connect {:url (:server view) :project (:project view)})
        :else @conn))

(defn- show
  "Makes directory `path` show the change at `rev` of the project at `conn`.
  Answers what `transact` does."
  [connect path conn rev opts]
  (let [dir (connect {:directory path})]
    (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) rev opts))))

(defn- elsewhere
  "The connection to remote `remote` of project `db`."
  [connect db remote]
  (connect (or (get (clodolt/remotes db) remote) (fail (str "No remote " remote)))))

;; ---------------------------------------------------------------------------
;; Commands: each takes what there is to do it with, {:who :conn :db :source}
;; (delays) and :served, the options, and its arguments, and answers its text,
;; or [exit-code text]

(defn- on-change
  "Does `(effects id)` to the change at `rev`; says so with `verb`, and what uses
  it made stale."
  [{:keys [conn db]} verb rev effects]
  (let [was (clodolt/change @db rev)
        {:keys [db-before db-after]} (clodolt/transact @conn (effects (change-at @db rev)))
        now (change-now @db db-after was)]
    (text/rewritten verb now (stale-in db-before (:change/commit was)) (stale-in db-after (:change/commit now)))))

(defn- made
  "Does `effects`, which make change `:new`; says so with `verb`, and what
  there is to look at in it."
  [{:keys [conn]} verb effects]
  (let [{:keys [db-after] {id :new} :tempids} (clodolt/transact @conn effects)]
    (text/done verb (clodolt/change db-after id) (text/open-lines (open-in db-after id)))))

(defn- import-dir [{:keys [connect conn db]} {:keys [branch expand?]} dir]
  (let [effects (clodolt/edits (clodolt/db (connect {:directory dir})) @db
                               (cond-> {:expand? expand?} branch (assoc :branch branch)))
        {:keys [tempids]} (clodolt/transact @conn effects)]
    (text/imported (:import tempids) (:report effects))))

(defn- export [{:keys [connect source]} _ rev dir]
  (when (seq (.list (io/file dir))) (fail (str "Export needs an empty or new directory: " dir)))
  (format "Exported %d files to %s" (count (:written (show connect dir @source rev {}))) dir))

(defn- sync-dir
  "Brings the edits of view `path` to its change, and what they changed
  elsewhere to the view."
  [{:keys [connect conn]} {:keys [expand?]} path]
  (let [dir (connect {:directory path})
        {:keys [view] :as d} (clodolt/db dir)
        conn (project-at connect d conn)
        {:keys [report tx-data] :as effects} (clodolt/edits d (clodolt/db conn) {:expand? expand?})]
    (if (empty? tx-data)
      (text/synced report)
      (let [moved? (not= (:commit view) (:change/commit (clodolt/change conn (:change view))))
            {:keys [operation db-before db-after]} (clodolt/transact conn effects)
            change (:op/change operation (:change view))
            {:keys [written] now :db-after} (clodolt/transact dir (clodolt/view d db-after change {:edits-taken? true}))
            open (count (:conflicts (:base now)))]
        (text/synced
         (assoc report :change change :commit (:commit (:view now)) :written written :moved? moved?
               :open (if (:server view)
                       (when (pos? open) [(str open " conflicts open in the change")])
                       (concat (text/open-lines (open-in db-after change))
                               (text/rebased-lines (clodolt/stale-uses db-before) (clodolt/stale-uses db-after) change)))))))))

(defn- check [{:keys [connect]} _ dir]
  (when-not (.isDirectory (io/file dir)) (fail (str "No directory " dir)))
  (let [d (clodolt/db (connect {:directory dir}))]
    (text/checked (clodolt/violations d) (clodolt/dead-names d))))

(defn- link [{:keys [connect source]} _ dir rev]
  (text/viewed dir (get-in (show connect dir @source rev {:linked? true}) [:db-after :view :change])))

(defn- checkout [{:keys [connect conn]} _ rev dir]
  (let [{:keys [written db-after]} (show connect dir (project-at connect (clodolt/db (connect {:directory dir})) conn) rev {})]
    (text/checked-out dir (:change (:view db-after)) written)))

(defn- abandon [{:keys [conn db]} _ rev]
  (let [{:change/keys [id]} (clodolt/change @db rev)
        {:keys [db-before db-after]} (clodolt/transact @conn (command/abandon (change-at @db rev)))]
    (text/lines (str "Abandoned change " (text/short-change id))
                (text/rebased-lines (clodolt/stale-uses db-before) (clodolt/stale-uses db-after) id))))

(defn- squash-one [{:keys [conn db]} rev]
  (let [{:change/keys [id parents parent-commits]} (clodolt/change @db rev)
        parent (some->> (first (or parent-commits parents)) (clodolt/change @db))
        {:keys [db-after]} (clodolt/transact @conn (command/squash (change-at @db rev)))]
    (text/done (str "Squashed " (text/short-change id) " into") (change-now @db db-after parent))))

(defn- squash-line [{:keys [conn db]} from to]
  (let [into-change (clodolt/change @db from)
        {:keys [tx-data] :as effects} (clodolt/squash @db from to)
        {:keys [db-after]} (clodolt/transact @conn effects)]
    (text/done (text/squashed (count tx-data)) (change-now @db db-after into-change))))

(defn- squash [with _ rev]
  (if-let [[from to] (command/line-of rev)]
    (squash-line with from to)
    (squash-one with rev)))

(defn- code-at [db id] (:commit/code ('c (clodolt/pull db {:commits {{:commit/id (:change/commit (clodolt/change db id))} '?c}}))))

(defn- reread [{:keys [conn db]} _ rev]
  (let [id (change-at @db rev)
        {:keys [db-after] {made :new} :tempids} (clodolt/transact @conn (command/reread id))]
    (text/reread (clodolt/change db-after made) (not= (code-at db-after id) (code-at db-after made)))))

(defn- branch [{:keys [db] :as with} _ name rev]
  (let [there? (some? ('b (clodolt/pull @db {:branches {{:branch/name name} '?b}})))]
    (on-change with (str "Branch " name " points at") rev #(command/branch name there? %))))

(defn- undone [verb {:keys [db-after]}] (text/undone verb (clodolt/op-log db-after Long/MAX_VALUE)))

(defn- restore [{:keys [conn]} _ op]
  (let [{:keys [operation] :as r} (clodolt/transact @conn (command/restore op))]
    (if operation (undone "Restored to" r) "Nothing changed: the branches are there already")))

(defn- clone
  [{:keys [who connect]} _ url project]
  (let [dbname (or (asked-database) project)
        ;; read first: when it is not to be had, no database is made
        there (clodolt/db (connect {:url url :project project}))
        conn (connect {:database dbname :user @who})
        db (clodolt/db conn)
        _ (when (or (seq (clodolt/remotes db)) (next (clodolt/log db)))
            (fail
              (str "Database " dbname " is in use: a clone needs a new one")))
        {:keys [report] :as effects} (clodolt/incoming db there)]
    (clodolt/transact conn effects)
    (text/lines (str "Cloned " project " into database " dbname) (text/fetched "origin" report))))

(defn- git-remotes
  "What brings from Git repositories, as `main` is given it."
  [{:keys [git]}]
  (or git (fail "There are no Git remotes in this CloDolt: it has no `git-interop` component")))

(defn- fetch [{:keys [connect conn db] :as with} {:keys [remote] :or {remote "origin"}}]
  (if (= :git (:kind (get (clodolt/remotes @db) remote)))
    (text/fetched remote ((:fetch (git-remotes with)) @conn remote))
    (let [effects (clodolt/incoming @db (clodolt/db (elsewhere connect @db remote)) {:remote remote})]
      (clodolt/transact @conn effects)
      (text/fetched remote (:report effects)))))

(defn- push-git [{:keys [conn] :as with} remote]
  (let [{:keys [fetch send-out]} (git-remotes with), got (fetch @conn remote)]
    (text/lines (text/fetched remote got) (text/sent-out (send-out @conn remote)))))

(defn- push [{:keys [connect conn db] :as with} {:keys [remote branch] :or {remote "origin" branch "main"}}]
  (if (= :git (:kind (get (clodolt/remotes @db) remote)))
    (push-git with remote)
  (let [there (elsewhere connect @db remote)
        {:keys [report tx-data] :as effects} (clodolt/outgoing @db (clodolt/db there) {:branches [branch]})]
    (if (empty? tx-data)
      "Nothing to push"
      (let [{:keys [db-after]} (clodolt/transact there effects)]
        ;; noted here, where it is there
        (clodolt/transact @conn (clodolt/incoming @db db-after {:remote remote}))
        (text/sent report))))))

(defn- let-out
  "Names the branches `out` to go out to `name`, once told what would:
  `yes?`."
  [{:keys [conn db] :as with} name out yes?]
  (if (or yes? (empty? out))
    (do (clodolt/transact @conn (command/let-out (:name @conn) (clodolt/remotes @db) name out))
        (text/remotes (select-keys (clodolt/remotes (clodolt/db @conn)) [name])))
    (text/would-go name ((:would-go (git-remotes with)) @conn name out))))

(defn- remote
  ([{:keys [db]} _] (text/remotes (clodolt/remotes @db)))
  ([{:keys [conn db] :as with} {:keys [branches out yes?]} name]
   (if out
     (let-out with name out yes?)
     (do (clodolt/transact @conn (command/kept-in-step (:name @conn) (clodolt/remotes @db) name branches))
         (text/remotes (select-keys (clodolt/remotes (clodolt/db @conn)) [name])))))
  ([{:keys [conn db] :as with} {:keys [project git-commit at branches]} name url]
   (if git-commit
     (text/fetched name ((:start (git-remotes with)) @conn name (cond-> {:url url :git-commit git-commit} at (assoc :rev at) (set? branches) (assoc :branches branches))))
   (let [{:keys [db-after]} (clodolt/transact @conn (command/remote (:name @conn) (clodolt/remotes @db) name url project))]
     (str name " is project " project " at " (:url (get (clodolt/remotes db-after) name)))))))

(defn- backups
  "What backs up, as `main` is given it."
  [{:keys [backups]}]
  (or backups (fail "There are no backups in this CloDolt: it has no `backup` component")))

(defn- place-at [connect place] (if (command/address? place) (connect {:url place}) place))

(defn- serve [{:keys [who connect served] :as with} {:keys [port backup takes-backups] :or {port 8080}}]
  (let [{:keys [collections web]} served
        conn (connect (cond-> {:registry nil :user @who :founder? true :collections collections}
                          takes-backups (assoc :server-collections ((:collections (backups with)) takes-backups))))
        project (when-let [database (asked-database)]
                  (or (some #(when (= database (:project/database %)) %) ('ps (clodolt/pull conn '{:registry ?ps})))
                      (:registry (clodolt/transact conn [[:registry nil {:project/name database :project/admin (:user/name @who)}]]))))
        _ (when backup ((:keep-up (backups with)) conn (place-at connect backup) {:tell (comp println text/kept-up)}))
        _ (when-let [keep-up (:keep-up (:git with))] (keep-up conn {:tell (comp println text/kept-in-step)}))
        running (server/start! conn {:port port :web web :user @who})]
    (println (text/serving (server/port running) @who (:project/name project)))
    (server/join running)
    "Stopped"))

(defn- server-here [{:keys [who connect]}] (connect {:registry nil :user @who :founder? true}))
(defn- projects-of [server] ('ps (clodolt/pull server '{:registry ?ps})))

(defn- backup
  ([{:keys [connect] :as with} _ place]
   (let [{:keys [transact]} (backups with), server (server-here with)]
     (text/backed-up (transact (place-at connect place) [[:backups nil {:backup/of server}]]) (:besides (clodolt/stored server)))))
  ([{:keys [connect] :as with} _ place name]
   (let [{:keys [transact]} (backups with), server (server-here with)
         database (command/backed-up name (projects-of server) (:besides (clodolt/stored server)))]
     (text/backed-up (transact (place-at connect place)
                               [[:backups nil {:backup/of (assoc (clodolt/db (connect {:database database})) :name name)}]])
                     nil))))

(defn- ^:impure delete-all! [dir] (run! #(io/delete-file % true) (reverse (file-seq (io/file dir)))))

(defn- from-directory
  "`(f dir)` of a directory that has the point `id` of `place`: `place`, or
  one it is brought to for that, when it is elsewhere."
  [{:keys [connect] :as with} place id f]
  (if (command/address? place)
    (let [dir (str (Files/createTempDirectory "clodolt-backup" (make-array FileAttribute 0)))]
      (try ((:transact (backups with)) dir [[:backups nil {:backup/from (place-at connect place) :backup/id id}]])
           (f dir)
           (finally (delete-all! dir))))
    (f place)))

(defn- backup-list [{:keys [connect] :as with} _ place] (text/points ((:points (backups with)) (place-at connect place))))

(defn- backup-check
  ([{:keys [connect] :as with} opts place]
   (backup-check with opts place (or (:backup/id (first ((:points (backups with)) (place-at connect place)))) (fail (str "No backups in " place)))))
  ([{:keys [connect] :as with} _ place id]
   (let [{:keys [source point]} (backups with), id (:backup/id (point (place-at connect place) id))]
     (from-directory with place id #(text/sound id (clodolt/unsound (source % id)))))))

(defn- backup-restore
  ([{:keys [connect who] :as with} _ place id]
   (let [{:keys [source point]} (backups with), {:backup/keys [id projects]} (point (place-at connect place) id)
         _ (when-not projects (fail (str id " is of a project: say what the new one is to be called")))]
     (from-directory with place id
                     (fn [dir] (text/restored-server id (projects-of (connect {:registry nil :user @who :from (source dir id)})))))))
  ([{:keys [connect who] :as with} {:keys [project]} place id name]
   (let [{:keys [source point]} (backups with), server (server-here with), {:backup/keys [id] :as point} (point (place-at connect place) id)
         of (command/restored-from point name project (projects-of server))]
     (from-directory with place id #(connect {:database name :user @who :from (if of (source % id of) (source % id))}))
     (clodolt/transact server [[:registry nil {:project/name name :project/admin (:user/name @who)}]])
     (str "Restored as project " name ", database " name))))

(def ^:private commands
  {"import" import-dir
   "export" export
   "sync" sync-dir
   "check" check
   "link" link
   "checkout" checkout
   "log" (fn [{:keys [db]} _] (text/log (clodolt/log @db)))
   "new" (fn [with {:keys [message]} & parents] (made with "New" (command/new-change parents message)))
   "describe" (fn [with {:keys [message]} rev] (on-change with "Described" rev #(command/describe % message)))
   "abandon" abandon
   "squash" squash
   "reread" reread
   "rebase" (fn [{:keys [db] :as with} _ rev onto] (on-change with "Rebased" rev #(command/rebase % (change-at @db onto))))
   "branch" branch
   "merge" (fn [with {:keys [branch] :or {branch "main"}} from] (made with "Merged as" (command/merge-into branch from)))
   "status" (fn [{:keys [db]} _ rev] (text/status (open-in @db rev)))
   "op log" (fn [{:keys [db]} {:keys [limit] :or {limit 20}}] (text/op-log (clodolt/op-log @db limit)))
   "op restore" restore
   "undo" (fn [{:keys [conn]} _] (undone "Undid" (clodolt/transact @conn (command/undo))))
   "clone" clone
   "fetch" fetch
   "push" push
   "remote" remote
   "backup" backup
   "backup list" backup-list
   "backup check" backup-check
   "backup restore" backup-restore
   "serve" serve})

(defn run
  "Runs a command; answers [exit-code message]. `given` is as for `main`."
  ([args] (run args {}))
  ([args {:keys [email-of served formats folder backups git]}]
   (let [{:keys [usage command args] {:keys [server project] :as opts} :opts} (command/asked args)
         who (delay (command/identity-of opts (System/getProperty "user.name") email-of))
         connect (comp clodolt/connect (partial command/to-connect {:reach http/pull :formats formats :folder folder}))
         conn (delay (connect {:user @who}))
         with {:who who
               :connect connect
               :conn conn
               :db (delay (clodolt/db @conn))
               ;; the project a view is made of: the one at --server, or here
               :source (delay (if server (connect {:url server :project project}) @conn))
               :served served
               :backups backups
               :git git}]
     (if usage
       [2 usage]
       (let [said (apply (commands command) with opts args)]
         (if (string? said) [0 said] said))))))

(defn main
  "Runs the command `args` and exits. `given` is what there is besides the
  API: {:email-of, a function that tells the user's email; :formats files may
  be in (see `clodolt/connect`); :folder, what else keeps a directory (there
  too); :backups, what backs up, {:transact :points :point :source :keep-up
  :collections}, as `robertluo.clodolt.backup` has them; :git, what brings
  from a Git repository, {:start :fetch :keep-up}, as
  `robertluo.clodolt.git.remote` has them; :served, what a server is to have:
  {:collections (see `clodolt/connect`) :web, a Ring handler}}, each
  optional."
  [args given]
  (let [[code msg] (try (run args given)
                        (catch clojure.lang.ExceptionInfo e
                          [1 (text/failed (ex-message e) (:uses (ex-data e)))]))]
    (println msg)
    (shutdown-agents)
    (System/exit code)))

(defn -main [& args] (main args {}))
