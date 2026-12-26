(ns robertluo.clodolt.cli
  "The clodolt command: a thin layer over the API, `robertluo.clodolt`."
  (:require [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.view :as view])
  (:gen-class))

(def ^:private usage
  "Usage: clodolt <command> [args]

  import <project-dir> [--branch <b>] [--expand]
                       read a project onto an empty branch (main), as one change
  export <rev> <dir> [--server <url> --project <p>]
                       write the file view of a change; the view belongs to it.
                       With --server, from a served API (http://host:port/api)
  sync <dir> [--expand]
                       write the view's edits into its change (a new change on
                       top when it is immutable), through the API it came from
  link <dir> <rev> [--server <url> --project <p>]
                       make a directory the project lives in (a Git clone)
                       a view of a change whose files it holds; its own
                       layout is kept
  checkout <rev> <dir> bring a linked view to another change: write only
                       what that change makes differ (sync its edits first)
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
  serve [--port <p>] [--user <u>] [--email <e>]
                       serve the API (/api), live editing
                       (/live/<project>/<change>) and the web client (/,
                       built with web-build) on 127.0.0.1 (8080), every
                       request from the user (you, with git's user.email),
                       the server's admin when it has none; with
                       CLODOLT_DATABASE set, that database becomes a project, the
                       user its admin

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

(defn- short-change [id] (history/short-id id))

(defn- git-email
  "git's user.email, or nil."
  []
  (try (let [p (.start (ProcessBuilder. ["git" "config" "--get" "user.email"]))
             out (str/trim (slurp (.getInputStream p)))]
         (when (and (zero? (.waitFor p)) (seq out)) out))
       (catch java.io.IOException _ nil)))

(defn- conflict-lines [conflicts]
  (for [{:keys [id kind subject]} conflicts]
    (str "Conflict (" (name kind) ") " subject ": " (view/conflict-tag id))))

(defn- change-lines [changes]
  (for [[br from to] changes]
    (str "  " br ": " (if from (subs from 0 8) "(none)") " -> " (if to (subs to 0 8) "(none)"))))

(defn- log-text [repo]
  (str/join "\n" (for [{:keys [change commit description branches immutable?]} (clodolt/log repo)]
                   (str (if immutable? "◆ " "○ ") (short-change change) " " (subs commit 0 8)
                        (when (seq branches) (str " " (str/join " " branches)))
                        "\n  " (if (str/blank? description) "(no description)" (first (str/split-lines description)))))))

(defn- local-time [^java.time.Instant t]
  (some-> t (.atZone (java.time.ZoneId/systemDefault)) .toLocalDateTime (.withNano 0) str (str/replace "T" " ")))

(defn- op-log-text [repo limit]
  (str/join "\n" (for [{:keys [id description user time changes]} (clodolt/op-log repo limit)]
                   (str/join "\n" (concat [(str (subs id 0 8) "  " (local-time time) "  " user "\n  " description)]
                                          (map #(str "  " %) (change-lines changes)))))))

(defn- sync-text [{:keys [change commit renamed namespaces-renamed ambiguous units rewritten expansion-errors
                          conflicts merged]}]
  (str/join "\n" (concat
                  [(if commit
                     (format "Synced into change %s: %d units changed, %d added, %d removed. Commit %s"
                             (short-change change) (:changed units) (:added units) (:removed units) commit)
                     "Nothing changed")]
                  (for [[a b] (concat namespaces-renamed renamed)] (str "Renamed " a " -> " b))
                  (for [[a b] ambiguous] (str "Not taken as a rename (ambiguous): " a " -> " b))
                  (when (pos? (:re-resolved units 0)) [(str (:re-resolved units) " units re-resolved (a macro they use changed)")])
                  (when (pos? (:resolved conflicts 0)) [(str (:resolved conflicts) " conflicts resolved")])
                  (when (pos? (:open conflicts 0)) [(str (:open conflicts) " conflicts still open")])
                  (when merged [(str "The change was rewritten since export: merged into it"
                                     (when (seq (:conflicts merged)) (str ", " (count (:conflicts merged)) " conflicts")))])
                  (conflict-lines (:conflicts merged))
                  (for [p rewritten] (str "Rewritten in the view: " p))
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

(defn run
  "Runs a command; answers [exit-code message]."
  [args]
  (let [{:keys [positional branch error expand? limit message port user email server project remote]} (parse args)
        repo (delay (clodolt/repo))
        [cmd a b & extra] positional
        done (fn [verb {:keys [change commit]}] [0 (str verb " change " (short-change change) (when commit (str ", commit " commit)))])]
    (cond
      error [2 (str error "\n\n" usage)]
      (seq extra) [2 usage]
      (and (= "import" cmd) a (nil? b))
      (let [{:keys [change files assets units nodes expansion-errors]}
            (clodolt/import! @repo a (cond-> {:expand? expand?} branch (assoc :branch branch)))]
        [0 (str (format "Imported %d Clojure files (%d units, %d nodes) and %d other files as change %s"
                        files units nodes assets (short-change change))
                (when (seq expansion-errors)
                  (str "\nNot expanded (left as the static rules have them):\n  " (str/join "\n  " expansion-errors))))])
      (and (= "export" cmd) b server (not project)) [2 (str "--server needs --project\n\n" usage)]
      (and (= "export" cmd) b server)
      (let [pull (working-copy/remote server)
            {:keys [change branch]} (working-copy/resolve-rev pull project a)]
        [0 (format "Exported %d files to %s"
                   (count (working-copy/checkout! pull {:project project :change (:change/id change) :branch branch
                                                        :dir b :server server}))
                   b)])
      (and (= "export" cmd) b) [0 (format "Exported %d files to %s" (count (clodolt/export! @repo a b)) b)]
      (and (= "sync" cmd) a (nil? b))
      [0 (sync-text (if-let [url (:server (working-copy/read-state a))]
                      (working-copy/sync! (working-copy/remote url) a {:expand? expand?})
                      (clodolt/sync! @repo a {:expand? expand?})))]
      (and (= "link" cmd) b server (not project)) [2 (str "--server needs --project\n\n" usage)]
      (and (= "link" cmd) b)
      (let [pull (if server (working-copy/remote server) (api/local @repo))
            project (or project (db/database-name))
            {:keys [change branch]} (working-copy/resolve-rev pull project b)
            {:keys [change]} (working-copy/link! pull (cond-> {:project project :change (:change/id change) :dir a
                                                               :branch branch}
                                                         server (assoc :server server)))]
        [0 (str a " is a view of change " (short-change change))])
      (and (= "checkout" cmd) b)
      (let [{:keys [project]} (working-copy/read-state b)
            url (:server (working-copy/read-state b))
            pull (if url (working-copy/remote url) (api/local @repo))
            {:keys [change]} (working-copy/resolve-rev pull project a)
            {:keys [written]} (working-copy/update! pull b (:change/id change))]
        [0 (str/join "\n" (cons (str b " is a view of change " (short-change (:change/id change))
                                      ", " (count written) " files written")
                                 (for [p written] (str "  " p))))])
      (and (= "log" cmd) (nil? a)) [0 (log-text @repo)]
      (and (= "new" cmd) a)
      (let [{:keys [conflicts] :as r} (clodolt/new! @repo (remove nil? [a b]) {:description message})]
        (update (done "New" r) 1 #(str/join "\n" (cons % (conflict-lines conflicts)))))
      (and (= "describe" cmd) a (nil? b) message) (done "Described" (clodolt/describe! @repo a message))
      (and (= "abandon" cmd) a (nil? b)) (done "Abandoned" (clodolt/abandon! @repo a))
      (and (= "squash" cmd) a (nil? b)) (done "Squashed" (clodolt/squash! @repo a))
      (and (= "rebase" cmd) b) (done "Rebased" (clodolt/rebase! @repo a b))
      (and (= "branch" cmd) b) (done (str "Branch " a " points at") (clodolt/set-branch! @repo a b))
      (and (= "merge" cmd) a (nil? b))
      (let [{:keys [conflicts repairs] :as r} (clodolt/merge! @repo (or branch "main") a)]
        (update (done "Merged as" r) 1
                #(str/join "\n" (concat [%] (conflict-lines conflicts) (for [x repairs] (str "Repaired: " x))))))
      (and (= "status" cmd) a (nil? b))
      (let [cs (clodolt/conflicts @repo a)]
        [0 (if (seq cs) (str/join "\n" (conflict-lines cs)) "No conflicts")])
      (and (= "op" cmd) (= "log" a) (nil? b)) [0 (op-log-text @repo (or limit 20))]
      (and (= "undo" cmd) (nil? a))
      (let [{:keys [undone changes]} (clodolt/undo! @repo)]
        [0 (str/join "\n" (cons (str "Undid " (subs (:id undone) 0 8) ": " (:description undone)) (change-lines changes)))])
      (and (= "op" cmd) (= "restore" a) b)
      (let [{:keys [restored changes]} (clodolt/restore! @repo b)]
        [0 (str/join "\n" (cons (str "Restored to " (subs (:id restored) 0 8) ": " (:description restored))
                                (change-lines changes)))])
      (and (= "clone" cmd) b)
      (let [dbname (or (System/getenv "CLODOLT_DATABASE") b)
            r (clodolt/clone! dbname {:url a :project b})]
        [0 (str "Cloned " b " into database " dbname "\n" (fetch-text "origin" r))])
      (and (= "fetch" cmd) (nil? a))
      (let [remote (or remote "origin")] [0 (fetch-text remote (clodolt/fetch! @repo {:remote remote}))])
      (and (= "push" cmd) (nil? a))
      (let [{:keys [commits branches]} (clodolt/push! @repo {:remote (or remote "origin") :branches [(or branch "main")]})]
        [0 (if (seq branches)
             (str/join "\n" (cons (str "Sent " commits " commits") (change-lines (map (juxt :branch :from :to) branches))))
             "Nothing to push")])
      (and (= "remote" cmd) (nil? a))
      [0 (str/join "\n" (for [[n {:keys [url project]}] (sort (clodolt/remotes @repo))] (str n " " url " " project)))]
      (and (= "remote" cmd) b (not project)) [2 (str "remote needs --project\n\n" usage)]
      (and (= "remote" cmd) b)
      (let [{:keys [url]} (clodolt/set-remote! @repo a {:url b :project project})]
        [0 (str a " is project " project " at " url)])
      (and (= "serve" cmd) (nil? a))
      (let [start! (requiring-resolve 'robertluo.clodolt.server/start!)
            port-of (requiring-resolve 'robertluo.clodolt.server/port)
            user (or user (System/getProperty "user.name"))
            email (or email (git-email) (str user "@localhost"))
            reg (registry/open)
            project (when (System/getenv "CLODOLT_DATABASE")
                      (or (some #(when (= (db/database-name) (:db %)) %) (registry/projects reg))
                          (registry/create! reg {:name (db/database-name) :admin user} user)))
            _ (when (empty? (registry/server-admins reg)) (registry/add-server-admin! reg user))
            server (start! reg {:port (or port 8080) :user {:user/name user :user/email email}})]
        (println (str "Serving the API at http://127.0.0.1:" (port-of server) "/api as " user " <" email ">"
                      (when project (str ", project " (:name project) " among them")) "; Ctrl-C stops"))
        ((requiring-resolve 'robertluo.clodolt.server/join) server)
        [0 "Stopped"])
      :else [2 usage])))

(defn -main [& args]
  (let [[code msg] (try (run args)
                        (catch clojure.lang.ExceptionInfo e
                          [1 (apply str "Error: " (ex-message e)
                                    (for [{:keys [path text var]} (:uses (ex-data e))]
                                      (str "\n  " path ": " text " (" var ")")))]))]
    (println msg)
    (shutdown-agents)
    (System/exit code)))
