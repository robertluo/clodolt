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



## Development

The dev environment is managed by [devenv](https://devenv.sh) (`devenv.nix`). It provides JDK 21, the Clojure CLI, clojure-lsp, clj-kondo, babashka and Dolt.

```sh
devenv shell        # enter the environment (creates the Dolt db in .devenv/state/dolt on first run)
devenv up           # start Dolt sql-server on 127.0.0.1:3307, database `clodolt`
dolt-sql            # SQL client against the running server (dolt-sql -q "select ...")
repl                # Clojure REPL with :dev and :test aliases
devenv test         # run the test suite (or `clojure -X:test`)
lint                # clj-kondo over src and test
```

Connection settings come from the `DOLT_*` env vars set in `devenv.nix` and are read by `robertluo.clodolt.db`.
