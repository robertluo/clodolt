# CloDolt

CloDolt keeps a Clojure code base as a graph instead of files: every namespace, definition and
reference is an entity in a [Datahike](https://github.com/replikativ/datahike) database, and a
change to the code is a change to the graph. It is the version control too: changes, branches,
merges and an operation log that undoes anything, as in [jj](https://github.com/jj-vcs/jj).
Files are a view, exported when wanted and synced back when edited.

This repository is its minimum: what it takes to start a CloDolt server. CloDolt is developed in
CloDolt, and what is here is published from there. The other components (the web client, running a
project's code and tests, working beside Git, the Claude Code mod) are kept there; as they were
until December 2026 they are in this repository's history.

| Directory | What it is | Needs |
|---|---|---|
| `core/` | the graph, the database, history, clone/fetch/push and the API, its Ring handler included | |
| `server/` | the API over HTTP with Jetty, subscriptions to it and live editing | core |
| `cli/` | the `clodolt` command | core, server |

## Start

It takes a JDK (21) and the [Clojure CLI](https://clojure.org/guides/install_clojure).

```sh
cd cli
export CLODOLT_DATA=~/.clodolt/data     # where the databases are, a directory each
clojure -M -m robertluo.clodolt.cli serve --port 8180 --email you@example.com
```

That serves the API at `http://127.0.0.1:8180/api`, every request taken as from you, to this machine
only. `clojure -M -m robertluo.clodolt.cli` alone lists the commands: import, export, sync, log,
clone, fetch, push and the rest.

## Use

A program uses one namespace, `robertluo.clodolt`; those under it are details. A project is a value,
and what is to be done to it is data:

```clojure
(require '[robertluo.clodolt :as clodolt])
(def conn (clodolt/connect {:database "mine"}))
(def db (clodolt/db conn))                     ; the project now: a value
(clodolt/pull db '{:changes ?cs})
(clodolt/with db effects)                      ; what they would make of it
(clodolt/transact conn [[:changes nil {:change/id :fix :change/parents ["main"]}]])
```

[docs/api.md](docs/api.md) is the API, in process and over HTTP; [docs/data-model.md](docs/data-model.md)
how code and history are kept. Both also speak of the components that are not here.

## Tests

```sh
cd core && clojure -X:test                     # as in server and cli
```
