{
  pkgs,
  lib,
  config,
  inputs,
  ...
}:

let
  doltDir = "${config.devenv.state}/dolt";
  # Dolt from its release tag: nixpkgs lags behind (2.5.0 in devenv-nixpkgs).
  dolt = pkgs.dolt.overrideAttrs (old: rec {
    version = "2.8.0";
    src = pkgs.fetchFromGitHub {
      owner = "dolthub";
      repo = "dolt";
      rev = "v${version}";
      hash = "sha256-E8t1oc37vZfkEKx3ku9L5zlUlE/mhm4dz8KCfrBQb+8=";
    };
    vendorHash = "sha256-67ZIEpiucrfafybBm0Dqyjuzr4g+OYLNLscZNGgoDmQ=";
  });
in
{
  # https://devenv.sh/packages/
  packages = [
    pkgs.git
    pkgs.jujutsu # version control (jj), colocated with git
    dolt # versioned SQL database, the source of truth for code
    pkgs.clj-kondo # linter
    pkgs.babashka # scripting
  ];

  # https://devenv.sh/languages/
  languages.java = {
    enable = true;
    jdk.package = pkgs.jdk21;
  };
  languages.clojure.enable = true; # clojure CLI + clojure-lsp, using the JDK above

  # https://devenv.sh/basics/
  env = {
    DOLT_DATA_DIR = doltDir;
    DOLT_HOST = "127.0.0.1";
    DOLT_PORT = "3307"; # avoid clashing with a local MySQL on 3306
    DOLT_DATABASE = "clodolt";
    DOLT_USER = "root";
  };

  # https://devenv.sh/tasks/
  # Create the Dolt database once, before the shell or the server starts.
  tasks."clodolt:dolt-init" = {
    exec = ''
      set -euo pipefail
      db="$DOLT_DATA_DIR/$DOLT_DATABASE"
      mkdir -p "$db"
      cd "$db"
      name="$(git config user.name || echo clodolt)"
      email="$(git config user.email || echo clodolt@localhost)"
      dolt init --name "$name" --email "$email"
    '';
    status = ''test -d "$DOLT_DATA_DIR/$DOLT_DATABASE/.dolt"'';
    before = [
      "devenv:enterShell"
      "devenv:processes:dolt"
    ];
  };

  # https://devenv.sh/processes/
  # Start with `devenv up` (or `devenv up -d` to run in the background).
  processes.dolt.exec = ''
    exec dolt sql-server \
      --host "$DOLT_HOST" \
      --port "$DOLT_PORT" \
      --data-dir "$DOLT_DATA_DIR"
  '';

  # https://devenv.sh/scripts/
  scripts.dolt-sql.exec = ''
    exec dolt --host "$DOLT_HOST" --port "$DOLT_PORT" --no-tls \
      --user "$DOLT_USER" --password "" --use-db "$DOLT_DATABASE" sql "$@"
  '';
  scripts.clodolt.exec = ''exec clojure -M -m robertluo.clodolt.cli "$@"'';
  scripts.repl.exec = ''exec clojure -M:dev:test "$@"'';
  scripts.web-build.exec = ''exec clojure -M:cljs release app "$@"'';
  scripts.web-dev.exec = ''exec clojure -M:cljs watch app "$@"'';
  scripts.lint.exec = ''exec clj-kondo --lint src test "$@"'';

  enterShell = ''
    echo "CloDolt dev shell: $(dolt version | head -1), $(clojure --version)"
    echo "  devenv up    start Dolt sql-server on $DOLT_HOST:$DOLT_PORT (db: $DOLT_DATABASE)"
    echo "  dolt-sql     SQL client against the running server"
    echo "  clodolt      import, export, sync, log, new, rebase, undo... (clodolt for all)"
    echo "  repl         Clojure REPL;  devenv test  run tests;  lint  clj-kondo"
    echo "  web-build    compile the web client;  web-dev  watch it (http://localhost:8280)"
  '';

  # https://devenv.sh/tests/
  enterTest = ''
    clojure -X:test
  '';
}
