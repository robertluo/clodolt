# CloDolt - Clojure code in Dolt Database as the source of truth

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

- DoltDb is a versioned database for data (and for code).
- rewriteclj is a good library for code parsing and printing.



## Using it from Claude Code

The mod in `claude-mod/` (docs/ai.md) lets Claude Code work on a Clojure
project in CloDolt, which is its version control. In the project's folder,
an empty one for a new project:

```sh
mkdir -p ~/work/hello && cd ~/work/hello
claude --plugin-dir ~/workspace/clodolt/claude-mod
```

then `/clodolt init` once: it starts Dolt and `clodolt serve` (shared,
detached, data in `~/.clodolt`), makes the folder a project and links it.
Ask for changes as usual: the model makes them in a change of its own,
runs the tests, and delivers by moving `main` when you agree. `export`
writes a change into the folder's files when something needs them, and
`/clodolt sync` reads edits made there back in. Where the folder is also a
Git clone, that is how its work reaches GitHub: export, then commit and
push; sync after a `git pull`. `/clodolt` lists the rest; `/clodolt stop`
stops the servers. It needs this checkout's devenv (`devenv`, `nix`) on
the PATH.

## Development

The dev environment is managed by [devenv](https://devenv.sh) (`devenv.nix`). It provides JDK 21, the Clojure CLI, clojure-lsp, clj-kondo, babashka and Dolt.

```sh
devenv shell        # enter the environment (creates the Dolt db in .devenv/state/dolt on first run)
devenv up           # start Dolt sql-server on 127.0.0.1:3307, database `clodolt`
dolt-sql            # SQL client against the running server (dolt-sql -q "select ...")
clodolt import .    # read this project onto main (--expand: expand unknown macros, runs its code)
clodolt export main DIR  # write a change out as an editable view (--server URL --project P: from a served API)
clodolt sync DIR    # amend the view's change (a new change above main), renames inferred
clodolt log         # changes; new, describe, abandon, squash, rebase, branch, merge
clodolt op log      # every operation; clodolt undo, clodolt op restore OP
clodolt serve       # the API over HTTP, and the web client, on 127.0.0.1:8080
web-build           # compile the web client (docs/web.md) into resources/public/js
web-dev             # watch it, hot reloaded, at http://localhost:8280 (with `clodolt serve` running)
repl                # Clojure REPL with :dev and :test aliases
devenv test         # start Dolt, run the test suite (with `devenv up` running: `clojure -X:test`)
lint                # clj-kondo over src and test
```

As a library, CloDolt is an API in the lasagna-pattern style (docs/api.md). One server serves
many projects, each a Dolt database; a registry database (`clodolt_registry`) says who holds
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

The lasagna libraries come from a `lasagna-pattern` checkout next to this one (`../lasagna-pattern`)
until lasagna-sync is released.

Connection settings come from the `DOLT_*` env vars set in `devenv.nix` and are read by `robertluo.clodolt.db`.

The storage tests need the Dolt server; each run recreates the database `clodolt_test`.
