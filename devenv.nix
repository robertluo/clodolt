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
    pkgs.typescript # tsc, for the types of the Claude Code mod
    pkgs.nodejs # runs ClojureScript: `eval` on :cljs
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
  # the components together, in whatever directory it is called
  scripts.clodolt.exec = ''exec java -cp "$(cd "$DEVENV_ROOT" && clojure -Spath)" clojure.main -m robertluo.clodolt.app "$@"'';
  scripts.repl.exec = ''exec clojure -M:dev:test "$@"'';
  scripts.web-build.exec = ''cd "$DEVENV_ROOT" && exec bb web-build "$@"'';
  scripts.web-dev.exec = ''cd "$DEVENV_ROOT" && exec bb web-dev "$@"'';
  scripts.lint.exec = ''cd "$DEVENV_ROOT" && exec bb lint'';
  scripts.check.exec = ''cd "$DEVENV_ROOT" && exec bb check'';
  scripts.mod-types.exec = ''cd "$DEVENV_ROOT" && exec tsc -p claude-mod --noEmit "$@"'';

  enterShell = ''
    echo "CloDolt dev shell: $(clojure --version)"
    echo "  clodolt      import, export, sync, log, new, rebase, undo... (clodolt for all)"
    echo "  repl         Clojure REPL;  bb test  run tests (bb test core: one component);  lint  clj-kondo"
    echo "  check        the code against clodolt/decisions.edn;  mod-types  type-check the Claude Code mod"
    echo "  web-build    compile the web client;  web-dev  watch it (http://localhost:8280)"
  '';

  # https://devenv.sh/tests/
  enterTest = ''
    bb test
  '';
}
