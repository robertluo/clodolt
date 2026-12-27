(ns robertluo.clodolt.cli
  "The clodolt command: a thin layer over the API, `robertluo.clodolt`. Alone it
  serves the API and live editing; what it is to serve besides is given to
  `main`, by who puts the components together."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt])
  (:gen-class))

(def ^:private usage
  "Usage: clodolt <command> [args] [--user <u>] [--email <e>]

  import <project-dir> [--branch <b>] [--expand]
                       read a project onto an empty branch (main), as one change
  export <rev> <dir> [--server <url> --project <p>]
                       write the file view of a change; the view belongs to it.
                       With --server, from a served API (http://host:port/api)
  sync <dir> [--expand]
                       write the view's edits into its change (a new change on
                       top when it is immutable), through the API it came from
  check <dir>          what a directory's files hold that the decisions in them
                       (clodolt/decisions.edn) are against; no database is
                       used. Fails when one of them is enforced
  link <dir> <rev> [--server <url> --project <p>]
                       make a directory the project lives in (a Git clone)
                       a view of a change whose files it holds; its own
                       layout is kept
  checkout <rev> <dir> bring a view to another change: write only what that
                       change makes differ (sync its edits first)
  log                  the changes, newest first
  new <rev> [<rev>] [-m <msg>]
                       a new change on top of one revision, or a merge of two
  describe <rev> -m <msg>
  abandon <rev>        drop a change, rebasing its children onto its parent
  squash <rev>         fold a change into its parent
  rebase <rev> <dest>  move a change and its descendants onto dest
  branch <name> <rev>  point a branch at a change (main only moves forward)
  merge <from> [--branch <into>]
                       merge into a branch (main), conflicts recorded
  status <rev>         the conflicts open in a change
  op log [--limit <n>] the operations, newest first
  undo                 undo the last operation not undone yet
  op restore <op>      put every branch where an operation left them
  clone <url> <project>
                       get a project another CloDolt serves (http://host:port)
                       into a new database: CLODOLT_DATABASE, or one named
                       as the project
  fetch [--remote <r>] get what is new there (origin); main moves along when
                       nothing was added to it here, and main@origin is where
                       it is there
  push [--branch <b>] [--remote <r>]
                       send a branch (main) and move it forward there
  remote               the remotes
  remote <name> <url> --project <p>
                       name a project served elsewhere
  serve [--port <p>]   serve the API (/api), live editing
                       (/live/<project>/<change>) and, in a CloDolt that has
                       it, the web client (/, built with web-build) on
                       127.0.0.1 (8080), every request from the user (you),
                       the server's admin when it has none; with
                       CLODOLT_DATABASE set, that database becomes a project, the
                       user its admin

  What a command does is signed by the user: --user and --email or, without
  them, the system's user and git's user.email (in a CloDolt that has git
  interop), or else <user>@localhost. A project served elsewhere signs as who
  its server takes the request to be from.

  A revision is a branch, a change id or a commit hash, or a prefix of one.
  Changes reached from main are immutable.")

(def ^:private options
  "Options taking a value: the key they set and how the value is read."
  {"--branch" [:branch identity]
   "-m" [:message identity]
   "--limit" [:limit parse-long]
   "--port" [:port parse-long]
   "--user" [:user identity]
   "--email" [:email identity]
   "--server" [:server identity]
   "--project" [:project identity]
   "--remote" [:remote identity]})

(defn- parse [args]
  (loop [[a & more] args, out {:positional []}]
    (cond
      (nil? a) out
      (= "--expand" a) (recur more (assoc out :expand? true))
      (options a) (let [[k f] (options a)]
                    (if-let [v (some-> (first more) f)]
                      (recur (rest more) (assoc out k v))
                      (assoc out :error (str a " needs a value"))))
      :else (recur more (update out :positional conj a)))))

(defn- short-change [id] (subs id 0 (min 12 (count id))))

(defn- conflict-lines [conflicts]
  (for [{:keys [kind subject tag]} conflicts]
    (str "Conflict (" (name kind) ") " subject ": " tag)))

(defn- stale-lines [stale]
  (for [{:keys [name file side uses]} stale, {used :name how :how} uses]
    (str (if (how :arguments) "Check: " "Note: ") name " (" file "), added in " (short-change side) ", uses " used
         (if (how :arguments) ", whose arguments changed elsewhere" ", whose body changed elsewhere"))))

(defn- violation-lines [violations]
  (for [{:keys [name why found error]} violations
        line (if error
               [(str "the rule of \"" name "\" does not run: " error)]
               (for [{:keys [file with] item :name} found]
                 (str item (when file (str " (" file ")")) " is against \"" name "\"" (when with (str ", by " (str/join ", " with)))
                      (when-not (str/blank? why) (str ": " (first (str/split-lines why)))))))]
    (str "Decided: " line)))

(defn- open-lines
  "What there is to look at in change `id`: its conflicts, its stale uses, what
  it adds that a decision is against."
  [db id]
  (concat (conflict-lines (clodolt/conflicts db id)) (stale-lines (clodolt/stale-uses db id))
          (violation-lines (clodolt/violations db id))))

(defn- rebased-lines
  "The stale uses that going from `before` to `after` made in other changes than
  `id`: they were rebased."
  [before after id]
  (let [was (set (clodolt/stale-uses before))]
    (for [[change stale] (group-by :change (remove was (clodolt/stale-uses after)))
          :when (not= id change)
          line (stale-lines stale)]
      (str "In change " (short-change change) ", rebased: " line))))

(defn- change-lines [changes]
  (for [[br from to] changes]
    (str "  " br ": " (if from (subs from 0 8) "(none)") " -> " (if to (subs to 0 8) "(none)"))))

(defn- log-text [db]
  (str/join "\n" (for [{:keys [change commit description branches immutable?]} (clodolt/log db)]
                   (str (if immutable? "◆ " "○ ") (short-change change) " " (subs commit 0 8)
                        (when (seq branches) (str " " (str/join " " branches)))
                        "\n  " (if (str/blank? description) "(no description)" (first (str/split-lines description)))))))

(defn- local-time [^java.time.Instant t]
  (some-> t (.atZone (java.time.ZoneId/systemDefault)) .toLocalDateTime (.withNano 0) str (str/replace "T" " ")))

(defn- op-log-text [db limit]
  (str/join "\n" (for [{:keys [id description user time changes]} (clodolt/op-log db limit)]
                   (str/join "\n" (concat [(str (subs id 0 8) "  " (local-time time) "  " user "\n  " description)]
                                          (map #(str "  " %) (change-lines changes)))))))

(defn- sync-text [{:keys [change commit renamed namespaces-renamed ambiguous units written expansion-errors
                          conflicts moved? open]}]
  (str/join "\n" (concat
                  [(if commit
                     (format "Synced into change %s: %d units changed, %d added, %d removed. Commit %s"
                             (short-change change) (:changed units) (:added units) (:removed units) commit)
                     "Nothing changed")]
                  (for [[a b] (concat namespaces-renamed renamed)] (str "Renamed " a " -> " b))
                  (for [[a b] ambiguous] (str "Not taken as a rename (ambiguous): " a " -> " b))
                  (when (pos? (:re-resolved units 0)) [(str (:re-resolved units) " units re-resolved (a macro they use changed)")])
                  (when (pos? (:resolved conflicts 0)) [(str (:resolved conflicts) " conflicts resolved")])
                  (when moved? ["The change was rewritten since export: merged into it"])
                  open
                  (for [p written] (str "Rewritten in the view: " p))
                  (for [e expansion-errors] (str "Not expanded: " e)))))

(defn- fetch-text [remote {:keys [commits branches]}]
  (str/join "\n" (cons (str "Got " commits " commits")
                       (for [{:keys [branch commit local]} branches]
                         (str "  " branch "@" remote " " (subs commit 0 8) ": "
                              (case local
                                :same (str branch " is the same")
                                :moved (str branch " moved along")
                                :ahead (str branch " is ahead: push it")
                                :diverged (str branch " went on here too: merge " branch "@" remote " into it")
                                :untracked (str "no branch " branch " here")))))))

(defn- asked-database "The database CLODOLT_DATABASE names, if it does." [] (System/getenv "CLODOLT_DATABASE"))

(defn- identity-of
  "Who a command acts as: the user the options give, or the system's, with the
  email they give, or what `email-of` answers."
  [{:keys [user email]} email-of]
  (let [user (or user (System/getProperty "user.name"))]
    {:user/name user
     :user/email
       (or email (when email-of (email-of)) (str user "@localhost"))}))

(defn- fail [msg] (throw (ex-info msg {})))

(defn- transact-on
  "What transacting effects on the project at `conn` did, and the change at
  `change-of` (given that) as now: [answer change]."
  [conn effects change-of]
  (let [{:keys [db-after] :as r} (clodolt/transact conn effects)
        id (change-of r)]
    [r (when id ('c (clodolt/pull db-after {:changes {{:change/id id} '?c}})))]))

(defn- done
  ([verb change] (done verb change nil))
  ([verb {:change/keys [id commit]} lines]
   [0 (str/join "\n" (cons (str verb " change " (short-change id) (when commit (str ", commit " commit))) lines))]))

(defn- import-dir [conn dir {:keys [branch expand?]}]
  (let [{:keys [report] :as effects} (clodolt/edits (clodolt/db (clodolt/connect {:directory dir})) (clodolt/db conn)
                                                    (cond-> {:expand? expand?} branch (assoc :branch branch)))
        {:keys [files assets units nodes expansion-errors]} report
        {:keys [tempids]} (clodolt/transact conn effects)]
    [0 (str (format "Imported %d Clojure files (%d units, %d nodes) and %d other files as change %s"
                    files units nodes assets (short-change (:import tempids)))
            (when (seq expansion-errors)
              (str "\nNot expanded (left as the static rules have them):\n  " (str/join "\n  " expansion-errors))))]))

(defn- project-at
  "What the view that `d`, a directory's value, is belongs to: the project
  where it was taken from, or the one at `conn` (a delay)."
  [{:keys [view directory]} conn]
  (cond (nil? view) (fail (str directory " is not a view: export or link it first"))
        (:server view) (clodolt/connect {:url (:server view) :project (:project view)})
        :else @conn))

(defn- sync-dir
  "Brings the edits of view `path` to its change, and what they changed
  elsewhere to the view."
  [path conn {:keys [expand?]}]
  (let [dir (clodolt/connect {:directory path})
        {:keys [view] :as d} (clodolt/db dir)
        conn (project-at d conn)
        {:keys [report tx-data] :as effects} (clodolt/edits d (clodolt/db conn) {:expand? expand?})]
    (if (empty? tx-data)
      report
      (let [moved? (not= (:commit view) (:change/commit (clodolt/change conn (:change view))))
            {:keys [operation db-before db-after]} (clodolt/transact conn effects)
            change (:op/change operation (:change view))
            {:keys [written] now :db-after} (clodolt/transact dir (clodolt/view d db-after change {:edits-taken? true}))
            open (count (:conflicts (:base now)))]
        (assoc report :change change :commit (:commit (:view now)) :written written :moved? moved?
               :open (if (:server view)
                       (when (pos? open) [(str open " conflicts open in the change")])
                       (concat (open-lines db-after change) (rebased-lines db-before db-after change))))))))

(defn- show
  "Makes directory `path` show the change at `rev` of the project at `conn`.
  Answers what `transact` does."
  [path conn rev opts]
  (let [dir (clodolt/connect {:directory path})]
    (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) rev opts))))

(defn- undone-text
  "What the undo or restore just done, in `db-after`, did: `verb` says it of
  the operation it was about."
  [verb {:keys [db-after]}]
  (let [ops (clodolt/op-log db-after Long/MAX_VALUE)
        {:keys [undoes restores changes]} (first ops)
        about (some #(when (= (or undoes restores) (:id %)) %) ops)]
    [0 (str/join "\n" (cons (str verb " " (subs (:id about) 0 8) ": " (:description about)) (change-lines changes)))]))

(defn- elsewhere
  "The connection to remote `remote` of project `db`."
  [db remote]
  (clodolt/connect (or (get (clodolt/remotes db) remote) (fail (str "No remote " remote)))))

(defn- clone
  [url project who]
  (let [dbname (or (asked-database) project)
        ;; read first: when it is not to be had, no database is made
        there (clodolt/db (clodolt/connect {:url url :project project}))
        conn (clodolt/connect {:database dbname :user who})
        db (clodolt/db conn)
        _ (when (or (seq (clodolt/remotes db)) (next (clodolt/log db)))
            (fail
              (str "Database " dbname " is in use: a clone needs a new one")))
        {:keys [report] :as effects} (clodolt/incoming db there)]
    (clodolt/transact conn effects)
    [0
     (str "Cloned " project
          " into database " dbname
          "\n" (fetch-text "origin" report))]))

(defn- push [conn remote branch]
  (let [db (clodolt/db conn)
        there (elsewhere db remote)
        {:keys [report tx-data] :as effects} (clodolt/outgoing db (clodolt/db there) {:branches [branch]})]
    (if (empty? tx-data)
      [0 "Nothing to push"]
      (let [{:keys [db-after]} (clodolt/transact there effects)]
        ;; noted here, where it is there
        (clodolt/transact conn (clodolt/incoming db db-after {:remote remote}))
        [0 (str/join "\n" (cons (str "Sent " (:commits report) " commits")
                                (change-lines (map (juxt :branch :from :to) (:branches report)))))]))))

(defn- serve
  [{:keys [port]} {user :user/name :as who} {:keys [collections web]}]
  (let [start! (requiring-resolve 'robertluo.clodolt.server/start!)
        port-of (requiring-resolve 'robertluo.clodolt.server/port)
        server
          (clodolt/connect
            {:registry nil :user who :founder? true :collections collections})
        database (asked-database)
        project (when database
                  (or (some #(when (= database (:project/database %)) %)
                            ('ps (clodolt/pull server '{:registry ?ps})))
                      (:registry (clodolt/transact server
                                                   [[:registry nil
                                                     {:project/name database
                                                      :project/admin user}]]))))
        running (start! server {:port (or port 8080) :web web :user who})]
    (println (str "Serving the API at http://127.0.0.1:"
                  (port-of running)
                  "/api as "
                  user
                  " <"
                  (:user/email who)
                  ">"
                  (when project
                    (str ", project " (:project/name project) " among them"))
                  "; Ctrl-C stops"))
    ((requiring-resolve 'robertluo.clodolt.server/join) running)
    [0 "Stopped"]))

(defn- check [dir]
  (when-not (.isDirectory (io/file dir)) (fail (str "No directory " dir)))
  (let [vs (clodolt/violations (clodolt/db (clodolt/connect {:directory dir})))]
    [(if (some :enforced? vs) 1 0)
     (if (seq vs) (str/join "\n" (violation-lines vs)) "Nothing is against what is decided")]))

(defn run
  "Runs a command; answers [exit-code message]. `given` is as for `main`."
  ([args] (run args {}))
  ([args {:keys [email-of served]}]
   (let [{:keys [positional branch error limit message server project remote]
          :as opts}
           (parse args)
         who (delay (identity-of opts email-of))
         conn (delay (clodolt/connect {:user @who}))
         db (delay (clodolt/db @conn))
         ;; the project a view is made of: the one at --server, or here
         source (delay (if server
                         (clodolt/connect {:url server :project project})
                         @conn))
         id-of (fn [rev] (:change/id (clodolt/change @db rev)))
         on-change (fn [verb rev effects]
                     (let [id (id-of rev)
                           [{:keys [db-before db-after]} change]
                             (transact-on @conn (effects id) (constantly id))]
                       (done verb
                             change
                             (concat
                               (stale-lines
                                 (remove (set (clodolt/stale-uses db-before id))
                                   (clodolt/stale-uses db-after id)))
                               (rebased-lines db-before db-after id)))))
         [cmd a b & extra] positional]
     (cond
       error [2 (str error "\n\n" usage)]
       (seq extra) [2 usage]
       (and (= "import" cmd) a (nil? b)) (import-dir @conn a opts)
       (and (#{"export" "link"} cmd) b server (not project))
         [2 (str "--server needs --project\n\n" usage)]
       (and (= "export" cmd) b)
         (do (when (seq (.list (io/file b)))
               (fail (str "Export needs an empty or new directory: " b)))
             [0
              (format "Exported %d files to %s"
                      (count (:written (show b @source a {})))
                      b)])
       (and (= "check" cmd) a (nil? b)) (check a)
       (and (= "sync" cmd) a (nil? b)) [0 (sync-text (sync-dir a conn opts))]
       (and (= "link" cmd) b) [0
                               (str a
                                    " is a view of change "
                                    (short-change
                                      (get-in (show a @source b {:linked? true})
                                              [:db-after :view :change])))]
       (and (= "checkout" cmd) b)
         (let [{:keys [written db-after]}
                 (show b
                       (project-at (clodolt/db (clodolt/connect {:directory b}))
                                   conn)
                       a
                       {})]
           [0
            (str/join "\n"
                      (cons (str b
                                 " is a view of change "
                                 (short-change (:change (:view db-after)))
                                 ", "
                                 (count written)
                                 " files written")
                            (for [p written] (str "  " p))))])
       (and (= "log" cmd) (nil? a)) [0 (log-text @db)]
       (and (= "new" cmd) a)
         (let [[{:keys [db-after]} change]
                 (transact-on @conn
                              [[:changes nil
                                (cond-> {:change/id :new
                                         :change/parents (vec (remove nil?
                                                                [a b]))}
                                  message (assoc :change/description message))]]
                              (comp :new :tempids))]
           (done "New" change (open-lines db-after (:change/id change))))
       (and (= "describe" cmd) a (nil? b) message)
         (on-change "Described"
                    a
                    (fn [id] [[:changes {:change/id id}
                               {:change/description message}]]))
       (and (= "abandon" cmd) a (nil? b))
         (let [id (id-of a)
               {:keys [db-before db-after]}
                 (clodolt/transact @conn [[:changes {:change/id id} nil]])]
           [0
            (str/join "\n"
                      (cons (str "Abandoned change " (short-change id))
                            (rebased-lines db-before db-after id)))])
       (and (= "squash" cmd) a (nil? b))
         (let [id (id-of a)
               [parent] (:change/parents (clodolt/change @db a))]
           (done (str "Squashed " (short-change id) " into")
                 (second (transact-on @conn
                                      [[:operations nil
                                        {:op/kind :squash :op/change id}]]
                                      (constantly parent)))))
       (and (= "rebase" cmd) b) (on-change "Rebased"
                                           a
                                           (fn [id] [[:changes {:change/id id}
                                                      {:change/parents
                                                         [(id-of b)]}]]))
       (and (= "branch" cmd) b)
         (on-change
           (str "Branch " a " points at")
           b
           (fn [id] [(if ('b
                          (clodolt/pull @db {:branches {{:branch/name a} '?b}}))
                       [:branches {:branch/name a} {:branch/change id}]
                       [:branches nil {:branch/name a :branch/change id}])]))
       (and (= "merge" cmd) a (nil? b))
         (let [into-branch (or branch "main")
               title (str "Merge " a " into " into-branch)
               [{:keys [db-after]} change]
                 (transact-on @conn
                              {:tx-data [[:changes nil
                                          {:change/id :merge
                                           :change/parents [into-branch a]
                                           :change/description title}]
                                         [:branches {:branch/name into-branch}
                                          {:branch/change :merge}]]
                               :tx-meta {:description title}}
                              (comp :merge :tempids))]
           (done "Merged as" change (open-lines db-after (:change/id change))))
       (and (= "status" cmd) a (nil? b))
         (let [lines (open-lines @db a)]
           [0
            (str/join "\n"
                      (if (seq (clodolt/conflicts @db a))
                        lines
                        (cons "No conflicts" lines)))])
       (and (= "op" cmd) (= "log" a) (nil? b)) [0
                                                (op-log-text @db (or limit 20))]
       (and (= "undo" cmd) (nil? a))
         (undone-text "Undid"
                      (clodolt/transact @conn
                                        [[:operations nil {:op/kind :undo}]]))
       (and (= "op" cmd) (= "restore" a) b)
         (let [{:keys [operation] :as r}
                 (clodolt/transact @conn
                                   [[:operations nil
                                     {:op/kind :restore :op/restores b}]])]
           (if operation
             (undone-text "Restored to" r)
             [0 "Nothing changed: the branches are there already"]))
       (and (= "clone" cmd) b) (clone a b @who)
       (and (= "fetch" cmd) (nil? a))
         (let [remote (or remote "origin")
               {:keys [report] :as effects}
                 (clodolt/incoming @db
                                   (clodolt/db (elsewhere @db remote))
                                   {:remote remote})]
           (clodolt/transact @conn effects)
           [0 (fetch-text remote report)])
       (and (= "push" cmd) (nil? a))
         (push @conn (or remote "origin") (or branch "main"))
       (and (= "remote" cmd) (nil? a)) [0
                                        (str/join
                                          "\n"
                                          (for [[n {:keys [url project]}]
                                                  (sort (clodolt/remotes @db))]
                                            (str n " " url " " project)))]
       (and (= "remote" cmd) b (not project))
         [2 (str "remote needs --project\n\n" usage)]
       (and (= "remote" cmd) b)
         (let [{:keys [db-after]} (clodolt/transact
                                    @conn
                                    [[:project {:project/name (:name @conn)}
                                      {:project/remotes
                                         (assoc (clodolt/remotes @db)
                                           a {:url b :project project})}]])]
           [0
            (str a
                 " is project " project
                 " at " (:url (get (clodolt/remotes db-after) a)))])
       (and (= "serve" cmd) (nil? a)) (serve opts @who (when served (served)))
       :else [2 usage]))))

(defn main
  "Runs the command `args` and exits. `given` is what there is besides the API:
  {:email-of, a function that tells the user's email, for any command; :served,
  a function called when a server is started, which answers what that is to
  have: {:collections (see `clodolt/connect`) :web, a Ring handler}}, each
  optional."
  [args given]
  (let [[code msg] (try (run args given)
                        (catch clojure.lang.ExceptionInfo e
                          [1
                           (apply str
                             "Error: "
                             (ex-message e)
                             (for [{:keys [path text var]} (:uses (ex-data e))]
                               (str "\n  " path ": " text " (" var ")")))]))]
    (println msg)
    (shutdown-agents)
    (System/exit code)))

(defn -main [& args] (main args {}))
