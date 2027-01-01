# CloDolt - Clojure code in a database as the source of truth

## Rationale

Source code stored in file system is classic, and all development tools built around it.

However, store AST (which is a tree or be seen as a graph) in a versioned database gives us an alternative.

 - Files is the equivalent view of source code, so old tools can be used.
 - The relationship inside code is much clearer than in files.
  - It is easier to track the real meaningful change.
  - Version control makes more sense
  - Structural editing is easier.

CloDolt is an application:
  - providing an alternative way of developing in Clojure (and its dialect, like cljs, jolt). It stores/transforms source code (and EDN) to database as the only source of truth. 
  - support both way transformation from/to file view, file view is temporary, tools change it will have to sync back to the database.
  - support lasagna-pattern as an external API
    - allowing structural view, query, edit code.
    - version control. 
  
## Underlying tech stack

- [Datahike](https://github.com/replikativ/datahike) is a database of immutable values queried with Datalog: every commit is one. (CloDolt began on Dolt, hence its name.)
- rewriteclj is a good library for code parsing and printing.



## Components

A monorepo: each component has its own directory, `deps.edn`, sources and tests, and is developed there.

| Directory | What it is | Needs |
|---|---|---|
| `clojure/` | Clojure files as data: read into a graph of names and what uses them, printed from it, an edited file matched with what it was; what a change affects, a test reaches and nothing uses; a definition written, renamed or moved. Its one public namespace is `robertluo.clodolt.clojure`. It knows no database, no history and no API | |
| `core/` | the database, history, clone/fetch/push and the API, asked in process: a program embeds it, and nothing in it is over HTTP | clojure |
| `git-interop/` | working beside git: a clone's files as git has them, views in clones. `connect` to a folder takes it (`:folder`); core needs no git. A remote that is Git is fetched from, by hand and by a running server (docs/git.md) | core |
| `markdown/` | Markdown files as pages of sections: a format, for `connect` (docs/formats.md); the `clodolt` program has it | |
| `runtime/` | running a project's code: `eval` in a change, and its tests. A server offers them when it is given `robertluo.clodolt.runtime/collections`; `clodolt serve` is | core |
| `backup/` | backups of projects: points in time to make one anew from (docs/backup.md) | core |
| `server/` | the API over HTTP, both ends: its Ring handler and how a project elsewhere is reached; Jetty, subscriptions and live editing | core |
| `web/` | the web client (docs/web.md) and the handler serving it | core |
| `cli/` | the `clodolt` command. With `core/` and `server/` it is a CloDolt that stands alone: it serves the API | core, server |
| `app/` | CloDolt with all of its components: the command, and a server with the web client that runs its projects' code | all |

The `deps.edn` at the root puts every component on one
classpath, for the command and a REPL over all of them.

`bin/clodolt` is that command. Its first start compiles the libraries into `target/libs` (`bin/libs`, half a minute),
as it does again when their versions change; the next ones take some 4 s in place of 19.

`core/`, with the `clojure/` it is built on, `server/` and `cli/` need none of the others, not even beside them:

```sh
cd cli && clojure -M -m robertluo.clodolt.cli serve --port 8180
```

```sh
bb test             # every component's tests, or one's: bb test core
bb lint; bb list
bb check            # the code against what is decided, clodolt/decisions.edn (clodolt check .)
cd core && clojure -X:test :nses '[robertluo.clodolt.store-test]'
```

## Development

The dev environment is managed by [devenv](https://devenv.sh) (`devenv.nix`). It provides JDK 21, the Clojure CLI, clojure-lsp, clj-kondo, babashka, git, jj and Node (to run ClojureScript): nothing else is to be installed.

```sh
devenv shell        # enter the environment (databases in .devenv/state/clodolt)
clodolt import .    # read this project onto main (--expand: expand unknown macros, runs its code)
clodolt export main DIR  # write a change out as an editable view (--server URL --project P: of a project served there)
clodolt check DIR   # what a directory's files hold that its decisions are against, no database needed
clodolt sync DIR    # amend the view's change (a new change above main), renames inferred
clodolt log         # changes; new, describe, abandon, squash (REV, or FROM..TO), rebase, branch, merge
clodolt op log      # every operation; clodolt undo, clodolt op restore OP
clodolt clone URL P # get project P another CloDolt serves, into a new database
clodolt fetch       # what is new there: main moves along, or merge main@origin; clodolt push sends main
clodolt backup DIR  # a point to go back to, of all the projects here; backup list, check, restore (docs/backup.md)
                    # clodolt serve --backup DIR does it whenever something changed; DIR may be the
                    # address of a CloDolt elsewhere that has serve --takes-backups DIR
clodolt serve       # the API over HTTP, and the web client, on 127.0.0.1:8080
web-build           # compile the web client (docs/web.md) into web/resources/public/js
web-dev             # watch it, hot reloaded, at http://localhost:8280 (with `clodolt serve` running)
repl                # Clojure REPL with :dev and :test aliases
devenv test         # run every test (`bb test`)
lint                # clj-kondo over every component
```

As a library, CloDolt is one namespace, `robertluo.clodolt`; those under it are details. A project is a
value, and what is to be done to it is data, effects, done by one function (docs/api.md, In process):

```clojure
(require '[robertluo.clodolt :as clodolt])
(def conn (clodolt/connect {:database "mine"}))
(def db (clodolt/db conn))                                    ; the project now: a value
(clodolt/pull db '{:changes ?cs})                             ; in the lasagna-pattern style
(clodolt/with db effects)                                     ; what they would make of it
(clodolt/transact conn [[:changes nil {:change/id :fix :change/parents ["main"]}]
                        [:vars {:change/id :fix :var/id v} {:var/name "assist"}]])
```

Why the code is as it is can be kept with it: a decision names what it is about, and may have a rule, a
query for what must not be. A change is told what it adds against one, and `main` does not move to that when the
decision is enforced (docs/data-model.md, Decisions):

```clojure
[:decisions nil {:change/id c :decision/name "layers" :decision/why "The db layer knows nothing of the web."
                 :decision/where '[(uses-ns ?unit ?ns) (under ?unit "src/db/") (under ?ns "src/web/")]
                 :decision/enforced? true}]
(clodolt/violations db c)
```

One server serves many projects, each a database; a registry database (`clodolt_registry`) says who holds
which role in each. A caller's tree, and its schema, hold the projects it has a role in:

```clojure
(def ann {:user/name "ann" :user/email "ann@example.com"})    ; who asks, and authors what she writes
(def server (clodolt/connect {:registry nil :user ann :founder? true})) ; its admin, when it has none
(clodolt/transact server [[:registry nil {:project/name "clodolt"}]])
(clodolt/pull server '{:projects {:clodolt {:changes ?cs}}})
(def conn (clodolt/connect {:project "clodolt" :user ann}))   ; one of them, as her role allows
(clodolt/transact conn [[:grants nil {:grant/user "max" :grant/role :member}]])
;; what runs their code is given to it, or it runs none (runtime/); `clodolt serve` is
(clodolt/connect {:registry nil :user ann :collections robertluo.clodolt.runtime/collections})

;; over HTTP, with server/: a Ring handler, who asks from your authentication
(robertluo.clodolt.http/handler server {:identity-of (fn [request] (:identity (:session request)))})
;; where a project's data changed, for lasagna-sync's notify
(clodolt/watch server "clodolt" (fn [{:keys [op changes]}] (println (:kind op) changes)))
```

`clodolt serve [--port 8080] [--user you] [--email git's user.email]` serves the API (`/api`), subscriptions
to it (`/sync`), live editing of a change (`/live/<project>/<change-id>`, lasagna-sync over Server-Sent
Events) and the web interface (`/`, once built with `web-build`) on 127.0.0.1, every request from the
user. In the browser a person reads a project's code, works its history as in jj, reviews changes and
resolves conflicts (docs/web.md). The database becomes a project, the user its admin (and the server's admin
when it has none).

Projects on other machines, by the API they serve (docs/data-model.md, Other machines):

```clojure
(def origin (clodolt/connect {:url "https://code.example.com" :reach robertluo.clodolt.http/pull :project "clodolt"
                              :headers {"Authorization" "…"}}))    ; if its server asks; never stored
;; what is new there: a clone, on a new project; :report says :moved, :ahead, :diverged …
(clodolt/transact conn (clodolt/incoming (clodolt/db conn) (clodolt/db origin)))
;; what is new here
(clodolt/transact origin (clodolt/outgoing (clodolt/db conn) (clodolt/db origin)))
```

A library user depends on `core/`, on `server/` to serve it with Jetty, subscriptions or live editing, and on `git-interop/` where project folders are Git clones, given to `connect`: without it a
folder's files are all that are not hidden, what `.gitignore` names too.

The lasagna libraries come from one commit of [lasagna-pattern](https://github.com/flybot-sg/lasagna-pattern)
on GitHub until lasagna-sync is released. Every `deps.edn` that names it names the same `:git/sha`.

Databases are directories under `CLODOLT_DATA` (`~/.clodolt/data` by default), opened in process: there is
no server to start. `CLODOLT_DATABASE` names the one the `clodolt` command works on. `devenv.nix` sets both.
The tests keep theirs in `target/test-data`.
