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

(def ^:private commands
  "How many arguments each command takes."
  {"import" #{1} "export" #{2} "sync" #{1} "check" #{1} "link" #{2} "checkout" #{2} "log" #{0} "new" #{1 2}
   "describe" #{1} "abandon" #{1} "squash" #{1} "reread" #{1} "rebase" #{2} "branch" #{2} "merge" #{1} "status" #{1}
   "op log" #{0} "op restore" #{1} "undo" #{0} "clone" #{2} "fetch" #{0} "push" #{0} "remote" #{0 2} "serve" #{0}})

(defn line-of
  "The revisions [from to] that `<from>..<to>` names; nil for one revision."
  [rev]
  (some-> (re-matches #"(.+?)\.\.(.+)" rev) (subvec 1)))

(defn- parse [args]
  (loop [[a & more] args, out {:positional []}]
    (cond
      (nil? a) out
      (= "--expand" a) (recur more (assoc out :expand? true))
      (options a) (let [[k f] (options a), v (some-> (first more) f)]
                    (if v (recur (rest more) (assoc out k v)) (assoc out :error (str a " needs a value"))))
      :else (recur more (update out :positional conj a)))))

(defn asked
  "What `args` ask for: {:command name :args [argument] :opts {option value}}, or
  {:usage text}, what to say when they ask for nothing there is."
  [args]
  (let [{[a & more :as all] :positional :keys [error message server project] :as opts} (parse args)
        [command args] (if (= "op" a) [(str/join " " (take 2 all)) (vec (rest more))] [a (vec more)])
        wrong (fn [why] {:usage (str why "\n\n" usage)})]
    (cond
      error (wrong error)
      (not (contains? (commands command) (count args))) {:usage usage}
      (and (#{"export" "link"} command) server (not project)) (wrong "--server needs --project")
      (and (= "remote" command) (seq args) (not project)) (wrong "remote needs --project")
      (and (= "describe" command) (not message)) {:usage usage}
      :else {:command command :args args :opts (dissoc opts :positional)})))

(defn identity-of
  "Who a command acts as: the user the options give, or `system`, with the email
  they give, or what `email-of` answers."
  [{:keys [user email]} system email-of]
  (let [user (or user system)]
    {:user/name user
     :user/email (or email (when email-of (email-of)) (str user "@localhost"))}))

;; ---------------------------------------------------------------------------
;; Effects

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
