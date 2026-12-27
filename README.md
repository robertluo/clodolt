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



## Using it from Claude Code

The mod in `claude-mod/` (docs/ai.md) lets Claude Code work on a Clojure
project in CloDolt, which is its version control. In the project's folder,
an empty one for a new project:

```sh
mkdir -p ~/work/hello && cd ~/work/hello
claude --plugin-dir ~/workspace/clodolt/claude-mod
```

then `/clodolt init` once: it starts `clodolt serve` (shared,
detached, data in `~/.clodolt`), makes the folder a project and links it.
Ask for changes as usual: the model makes them in a change of its own,
runs the tests, and delivers by moving `main` when you agree. `export`
writes a change into the folder's files when something needs them, and
`/clodolt sync` reads edits made there back in. Where the folder is also a
Git clone, that is how its work reaches GitHub: export, then commit and
push; sync after a `git pull`. `/clodolt` lists the rest; `/clodolt stop`
stops the server. It needs this checkout's devenv (`devenv`, `nix`) on
the PATH.

## Components

A monorepo: each component has its own directory, `deps.edn`, sources and tests, and is developed there.

| Directory | What it is | Needs |
|---|---|---|
| `core/` | the graph, the database, history, clone/fetch/push and the API, its Ring handler included | |
| `git-interop/` | working beside git: a clone's files as git has them, views in clones. Core uses it when it is on the classpath, and needs no git | core |
| `server/` | the API over HTTP with Jetty, subscriptions to it and live editing | core |
| `web/` | the web client (docs/web.md) and the handler serving it | core |
| `cli/` | the `clodolt` command: the others put together | all |

`claude-mod/` is the Claude Code mod (docs/ai.md). The `deps.edn` at the root puts every component on one
classpath, for the command and a REPL over all of them.

```sh
bb test             # every component's tests, or one's: bb test core
bb lint; bb list
cd core && clojure -X:test :nses '[robertluo.clodolt.store-test]'
```

## Development

The dev environment is managed by [devenv](https://devenv.sh) (`devenv.nix`). It provides JDK 21, the Clojure CLI, clojure-lsp, clj-kondo and babashka.

```sh
devenv shell        # enter the environment (databases in .devenv/state/clodolt)
clodolt import .    # read this project onto main (--expand: expand unknown macros, runs its code)
clodolt export main DIR  # write a change out as an editable view (--server URL --project P: from a served API)
clodolt sync DIR    # amend the view's change (a new change above main), renames inferred
clodolt log         # changes; new, describe, abandon, squash, rebase, branch, merge
clodolt op log      # every operation; clodolt undo, clodolt op restore OP
clodolt clone URL P # get project P another CloDolt serves, into a new database
clodolt fetch       # what is new there: main moves along, or merge main@origin; clodolt push sends main
clodolt serve       # the API over HTTP, and the web client, on 127.0.0.1:8080
web-build           # compile the web client (docs/web.md) into web/resources/public/js
web-dev             # watch it, hot reloaded, at http://localhost:8280 (with `clodolt serve` running)
repl                # Clojure REPL with :dev and :test aliases
devenv test         # run every test (`bb test`)
lint                # clj-kondo over every component
```

As a library, CloDolt is an API in the lasagna-pattern style (docs/api.md). One server serves
many projects, each a database; a registry database (`clodolt_registry`) says who holds
which role in each. A caller's tree, and its schema, hold the projects it has a role in:

```clojure
(require '[robertluo.clodolt.registry :as registry] '[robertluo.clodolt.api :as api])
(def reg (registry/open))
(registry/create! reg {:name "clodolt" :admin "ann"} "ann")   ; this database, as project clodolt
(def ann {:user/name "ann" :user/email "ann@example.com"})    ; who asks, and authors what she writes
(api/pull reg ann '{:projects {:clodolt {:changes ?cs}}})
(api/pull reg ann {:projects {:clodolt {:vars {{:change/id "kmo…" :var/ns "a.core" :var/name "f"} '?v}}}})

;; over HTTP: a Ring handler, who asks from your authentication
(api/handler reg {:identity-of (fn [request] (:identity (:session request)))})
;; where a project's data changed, for lasagna-sync's notify
(api/watch reg "clodolt" (fn [{:keys [op changes]}] (println (:kind op) changes)))
```

`clodolt serve [--port 8080] [--user you] [--email git's user.email]` serves the API (`/api`), subscriptions
to it (`/sync`), live editing of a change (`/live/<project>/<change-id>`, lasagna-sync over Server-Sent
Events) and the web interface (`/`, once built with `web-build`) on 127.0.0.1, every request from the
user. In the browser a person reads a project's code, works its history as in jj, reviews changes and
resolves conflicts, and edits code structurally (docs/web.md). The database becomes a project, the user its admin (and the server's admin
when it has none).

Projects on other machines, by the API they serve (docs/data-model.md, Other machines):

```clojure
(require '[robertluo.clodolt :as clodolt])
(def opts {:headers {"Authorization" "…"}})                   ; if its server asks; never stored
(def repo (:repo (clodolt/clone! "mine" (assoc opts :url "https://code.example.com" :project "clodolt"))))
(clodolt/fetch! repo opts)                                    ; :branches says :moved, :ahead, :diverged …
(clodolt/merge! repo "main" "main@origin")                    ; when both sides went on
(clodolt/push! repo (assoc opts :branches ["main"]))
```

A library user depends on `core/`, on `server/` to serve it with Jetty, subscriptions or live editing, and on `git-interop/` where project folders are Git clones: without it a
folder's files are all that are not hidden, what `.gitignore` names too.

The lasagna libraries come from a `lasagna-pattern` checkout next to this one (`../lasagna-pattern`)
until lasagna-sync is released.

Databases are directories under `CLODOLT_DATA` (`~/.clodolt/data` by default), opened in process: there is
no server to start. `CLODOLT_DATABASE` names the one the `clodolt` command works on. `devenv.nix` sets both.
The tests keep theirs in `target/test-data`.
