(ns robertluo.clodolt.cli.command
  "What the arguments of the clodolt command ask for, and the effects each
  command has: pure."
  (:require [clojure.string :as str]))

(def usage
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
  squash <from>..<to>  fold every change after <from>, up to <to>, into <from>
  reread <rev>         read the code again as this CloDolt does, for what an
                       older one did not understand: a new change on top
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
  remote <name> <url> --git <commit> [--at <rev>] [--branches <b>,<b>]
                       name a Git repository, by https, ssh or a path here. Its
                       <commit> is what <rev> (main) says, which is checked, or
                       what a project starts with that has no code yet. `fetch
                       --remote <name>` brings each commit after it as a change,
                       of every branch there, or of those named
  remote <name> --branches <b>,<b>
                       keep these branches in step with that Git repository and
                       no others; '*' for all there are
  remote <name> --out <b>,<b> [--yes]
                       let these branches go out to that Git repository, and no
                       others: what is here and not there is pushed, by the
                       server or `push --remote <name>`, never by force. Says
                       first what would go, with the names and emails that would
                       be public; `--yes` does it. '' for none
  backup <dir> [<project>]
                       add a point to go back to in <dir>, on another disk say:
                       of the server here, with all its projects, or of one
                       project. What is there already is not copied again, and
                       the server may be running
  backup list <dir>    the points there, newest first. A <point> is its id or
                       the start of it, or the newest of `server` or a project
  backup check <dir> [<point>]
                       whether all of a point (the newest) is there and as it was
  backup restore <dir> <point>
                       the server as it was, where there is none (CLODOLT_DATA)
  backup restore <dir> <point> <name> [--project <p>]
                       a project as it was, as a new one called <name>. Of a
                       server's point it is project <p>, or the one of that name
  <dir> of a backup may be a server's address (http://host:port), one that takes
                       backups, to its admin
  serve [--port <p>] [--backup <dir>] [--takes-backups <dir>]
                       (each minute it fetches from the Git repositories that
                       are remotes of its projects)
                       serve the API (/api), live editing
                       (/live/<project>/<change>) and, in a CloDolt that has
                       it, the web client (/, built with web-build) on
                       127.0.0.1 (8080), every request from the user (you),
                       the server's admin when it has none; with
                       CLODOLT_DATABASE set, that database becomes a project, the
                       user its admin. With --backup, all of it is backed up
                       to <dir>, which is to be there, whenever it changed and
                       a minute went by without more, or an hour. With
                       --takes-backups, other servers' backups are kept in
                       <dir>, which is to be there

  What a command does is signed by the user: --user and --email or, without
  them, the system's user and git's user.email (in a CloDolt that has git
  interop), or else <user>@localhost. A project served elsewhere signs as who
  its server takes the request to be from.

  A revision is a branch, a change id or a commit hash, or a prefix of one.
  Changes reached from main are immutable. A change that was rewritten here while
  a remote has what it was is there in several versions (log): name one by its
  commit, or by a branch at it.")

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
   "--remote" [:remote identity]
   "--git" [:git-commit identity]
   "--at" [:at identity]
   ;; no branch of Git's is called *
   "--branches" [:branches #(if (= "*" %) :all (set (remove str/blank? (str/split % #","))))]
   "--out" [:out #(set (remove str/blank? (str/split % #",")))]
   "--backup" [:backup identity]
   "--takes-backups" [:takes-backups identity]})

(def ^:private commands
  "How many arguments each command takes."
  {"import" #{1} "export" #{2} "sync" #{1} "check" #{1} "link" #{2} "checkout" #{2} "log" #{0} "new" #{1 2}
   "describe" #{1} "abandon" #{1} "squash" #{1} "reread" #{1} "rebase" #{2} "branch" #{2} "merge" #{1} "status" #{1}
   "op log" #{0} "op restore" #{1} "undo" #{0} "clone" #{2} "fetch" #{0} "push" #{0} "remote" #{0 1 2} "serve" #{0}
   "backup" #{1 2} "backup list" #{1} "backup check" #{1 2} "backup restore" #{2 3}})

(defn line-of
  "The revisions [from to] that `<from>..<to>` names; nil for one revision."
  [rev]
  (some-> (re-matches #"(.+?)\.\.(.+)" rev) (subvec 1)))

(defn- parse [args]
  (loop [[a & more] args, out {:positional []}]
    (cond
      (nil? a) out
      (= "--expand" a) (recur more (assoc out :expand? true))
      (= "--yes" a) (recur more (assoc out :yes? true))
      (options a) (let [[k f] (options a), v (some-> (first more) f)]
                    (if v (recur (rest more) (assoc out k v)) (assoc out :error (str a " needs a value"))))
      :else (recur more (update out :positional conj a)))))

(defn asked
  "What `args` ask for: {:command name :args [argument] :opts {option value}}, or
  {:usage text}, what to say when they ask for nothing there is."
  [args]
  (let [{[a & more :as all] :positional :keys [error message server project git-commit branches out] :as opts} (parse args)
        [command args] (if (or (= "op" a) (and (= "backup" a) (#{"list" "check" "restore"} (first more)))) [(str/join " " (take 2 all)) (vec (rest more))] [a (vec more)])
        wrong (fn [why] {:usage (str why "\n\n" usage)})]
    (cond
      error (wrong error)
      (not (contains? (commands command) (count args))) {:usage usage}
      (and (#{"export" "link"} command) server (not project)) (wrong "--server needs --project")
      (and (= "remote" command) (= 1 (count args)) (not branches) (not out)) (wrong "remote <name> needs --branches or --out")
      (and (= "remote" command) (= 2 (count args)) (not project) (not git-commit)) (wrong "remote needs --project, or --git")
      (and (= "describe" command) (not message)) {:usage usage}
      :else {:command command :args args :opts (dissoc opts :positional)})))

(defn to-connect
  "`to`, as `robertluo.clodolt/connect` takes it, with what it needs of
  `has`: how what is elsewhere is reached, or what formats and what keeps a
  folder are here."
  {:examples {[{:reach 1 :formats [2] :folder 3} {:url "http://h"}] {:url "http://h" :reach 1}
              [{:reach 1 :formats [2] :folder 3} {:directory "d"}] {:directory "d" :formats [2] :folder 3}
              [{:reach 1 :formats [2] :folder nil} {:database "d"}] {:database "d" :formats [2]}
              [{:reach 1} {}] {}}}
  [has to]
  (into to (filter val) (select-keys has (cond (:url to) [:reach] (:directory to) [:formats :folder] :else [:formats]))))

(defn kept-in-step
  "The effect that has remote `remote` of project `project`, which has
  `remotes`, for `branches`, a set, or :all."
  {:examples {["p" {"g" {:kind :git :url "u"}} "g" #{"a"}] [[:project {:project/name "p"} {:project/remotes {"g" {:kind :git :url "u" :branches #{"a"}}}}]]
              ["p" {"g" {:kind :git :url "u" :branches #{"a"}}} "g" :all] [[:project {:project/name "p"} {:project/remotes {"g" {:kind :git :url "u"}}}]]}}
  [project remotes remote branches]
  (when-not (= :git (:kind (get remotes remote)))
    (throw (ex-info (str "No remote " remote " that is a Git repository") {:type :not-found})))
  [[:project {:project/name project}
    {:project/remotes (update remotes remote #(if (= :all branches) (dissoc % :branches) (assoc % :branches branches)))}]])

(defn let-out
  "The effect that has the branches `out`, a set, of project `project`, which
  has `remotes`, go out to its remote `remote`, and no others."
  {:examples {["p" {"g" {:kind :git :url "u"}} "g" #{"a"}] [[:project {:project/name "p"} {:project/remotes {"g" {:kind :git :url "u" :out #{"a"}}}}]]
              ["p" {"g" {:kind :git :url "u" :out #{"a"}}} "g" #{}] [[:project {:project/name "p"} {:project/remotes {"g" {:kind :git :url "u"}}}]]}}
  [project remotes remote out]
  (when-not (= :git (:kind (get remotes remote)))
    (throw (ex-info (str "No remote " remote " that is a Git repository") {:type :not-found})))
  [[:project {:project/name project}
    {:project/remotes (update remotes remote #(if (seq out) (assoc % :out out) (dissoc % :out :unsent)))}]])

(defn address?
  "Whether a place for backups is told by an address, not a directory."
  {:examples {["http://h:1"] true, ["/a/b"] false, ["C:/x"] false}}
  [place]
  (boolean (re-find #"^[A-Za-z][A-Za-z0-9+.-]*://" place)))

(defn backed-up
  "What `backup <dir> <name>` is of: the database of the project of that
  name, `projects` being a registry's, or the one of that name among
  `besides`, in no project."
  {:examples {["p" [{:project/name "p" :project/database "d"}] ["p"]] "d", ["x" [] ["x"]] "x"}}
  [name projects besides]
  (or (some #(when (= name (:project/name %)) (:project/database %)) projects)
      (some #{name} besides)
      (throw (ex-info (str "No project " name) {}))))

(defn restored-from
  "The project of `point` that `backup restore … <name> [--project <p>]` is
  to make `name` of, nil for all a project's point is; `projects` are those
  there."
  {:examples {[{:backup/projects {}} "a" "p" []] "p", [{:backup/projects {}} "a" nil []] "a", [{} "a" nil [{:project/name "b"}]] nil}}
  [point name project projects]
  (cond (not (re-matches #"[a-z][a-z0-9_-]{0,47}" name)) (throw (ex-info (str "Not a project name: " name) {}))
        (some #{name} (map :project/name projects)) (throw (ex-info (str "Project " name " exists: nothing is restored over one") {}))
        (:backup/projects point) (or project name)
        :else project))

(defn identity-of
  "Who a command acts as: the user the options give, or `system`, with the email
  they give, or what `email-of` answers."
  [{:keys [user email]} system email-of]
  (let [user (or user system)]
    {:user/name user
     :user/email (or email (when email-of (email-of)) (str user "@localhost"))}))

;; ---------------------------------------------------------------------------
;; Effects

(defn named
  "What names `change` in `log`, the changes there are: its id, or its commit
  when it is there in several versions."
  {:examples {[[{:change "k" :commit "1"}] {:change/id "k" :change/commit "1"}] "k"
              [[{:change "k" :commit "1"} {:change "k" :commit "2"}] {:change/id "k" :change/commit "1"}] "1"}}
  [log {:change/keys [id commit]}]
  (if (next (filter #(= id (:change %)) log)) commit id))

(defn named-now
  "What names `change`, one of those in log `before`, in log `after`: the version
  made of it, where its id names several."
  {:examples {[[{:change "k" :commit "1"}] [{:change "k" :commit "2"}] {:change/id "k" :change/commit "1"}] "k"
              [[{:change "k" :commit "1"} {:change "k" :commit "2"}] [{:change "k" :commit "3"} {:change "k" :commit "2"}]
               {:change/id "k" :change/commit "1"}] "3"
              [[{:change "k" :commit "1"} {:change "k" :commit "2"}] [{:change "k" :commit "1"} {:change "k" :commit "2"}]
               {:change/id "k" :change/commit "1"}] "1"}}
  [before after {:change/keys [id commit]}]
  (let [made (remove (set (map :commit before)) (map :commit (filter #(= id (:change %)) after)))]
    (named after {:change/id id :change/commit (or (first made) commit)})))

(defn new-change [parents message]
  [[:changes nil (cond-> {:change/id :new :change/parents (vec parents)} message (assoc :change/description message))]])

(defn describe [id message] [[:changes {:change/id id} {:change/description message}]])
(defn abandon [id] [[:changes {:change/id id} nil]])
(defn squash [id] [[:operations nil {:op/kind :squash :op/change id}]])
(defn reread [id]
  (conj (new-change [id] "Read the code again") [:operations nil {:op/kind :reread :op/change :new}]))
(defn rebase [id onto] [[:changes {:change/id id} {:change/parents [onto]}]])

(defn branch
  "Branch `name`, which is there or not, at change `id`."
  [name there? id]
  [(if there?
     [:branches {:branch/name name} {:branch/change id}]
     [:branches nil {:branch/name name :branch/change id}])])

(defn merge-into [into from]
  (let [title (str "Merge " from " into " into)]
    {:tx-data [[:changes nil {:change/id :new :change/parents [into from] :change/description title}]
               [:branches {:branch/name into} {:branch/change :new}]]
     :tx-meta {:description title}}))

(defn undo [] [[:operations nil {:op/kind :undo}]])
(defn restore [op] [[:operations nil {:op/kind :restore :op/restores op}]])

(defn remote
  "Project `project` at `url` as remote `name` of `here`, beside `remotes`."
  [here remotes name url project]
  [[:project {:project/name here} {:project/remotes (assoc remotes name {:url url :project project})}]])
