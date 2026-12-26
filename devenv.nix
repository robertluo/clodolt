{
  pkgs,
  lib,
  config,
  inputs,
  ...
}:

{
  # https://devenv.sh/packages/
  packages = [
    pkgs.git
    pkgs.jujutsu # version control (jj), colocated with git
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
  # Databases are directories here, opened in process: no server to start.
  env = {
    CLODOLT_DATA = "${config.devenv.state}/clodolt";
    CLODOLT_DATABASE = "clodolt";
  };

  # https://devenv.sh/scripts/
  scripts.clodolt.exec = ''exec clojure -M -m robertluo.clodolt.cli "$@"'';
  scripts.repl.exec = ''exec clojure -M:dev:test "$@"'';
  scripts.web-build.exec = ''exec clojure -M:cljs release app "$@"'';
  scripts.web-dev.exec = ''exec clojure -M:cljs watch app "$@"'';
  scripts.lint.exec = ''exec clj-kondo --lint src test "$@"'';

  enterShell = ''
    echo "CloDolt dev shell: $(clojure --version)"
    echo "  clodolt      import, export, sync, log, new, rebase, undo... (clodolt for all)"
    echo "  repl         Clojure REPL;  devenv test  run tests;  lint  clj-kondo"
    echo "  web-build    compile the web client;  web-dev  watch it (http://localhost:8280)"
  '';

  # https://devenv.sh/tests/
  enterTest = ''
    clojure -X:test
  '';
}
