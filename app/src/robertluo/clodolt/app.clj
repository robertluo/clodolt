(ns robertluo.clodolt.app
  "CloDolt with all of its components: the `clodolt` command, whose server has
  the web client and runs the code of its projects. `git-interop` needs no
  mention: core finds it on the classpath."
  (:require [robertluo.clodolt.cli :as cli])
  (:gen-class))

(defn given
  "What a server has here besides the API (see `cli/main`): loaded when one is
  started, not for every command."
  []
  {:collections @(requiring-resolve 'robertluo.clodolt.runtime/collections)
   :web (requiring-resolve 'robertluo.clodolt.web/handler)
   :email-of (requiring-resolve 'robertluo.clodolt.git/email)})

(defn -main [& args] (cli/main args given))
