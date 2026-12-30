(ns robertluo.clodolt.app
  "CloDolt with all of its components: the `clodolt` command, whose server has
  the web client and runs the code of its projects. `git-interop` needs no
  mention: core finds it on the classpath."
  (:require [robertluo.clodolt.cli :as cli])
  (:gen-class))

(def given
  "What the command has here besides the API (see `cli/main`): each loaded when
  it is called for, not for every command."
  {:email-of (fn [] ((requiring-resolve 'robertluo.clodolt.git/email)))
   :formats (fn [] [@(requiring-resolve 'robertluo.clodolt.markdown/format)])
   :backups (fn []
              {:transact (requiring-resolve 'robertluo.clodolt.backup/transact)
               :points (requiring-resolve 'robertluo.clodolt.backup/points)
               :point (requiring-resolve 'robertluo.clodolt.backup/point-at)
               :source (requiring-resolve 'robertluo.clodolt.backup/source)
               :collections (requiring-resolve 'robertluo.clodolt.backup/collections)
               :keep-up (requiring-resolve 'robertluo.clodolt.backup/keep-up)})
   :served (fn []
             {:collections (merge @(requiring-resolve 'robertluo.clodolt.runtime/collections)
                                  @(requiring-resolve 'robertluo.clodolt.web/collections))
              :web (requiring-resolve 'robertluo.clodolt.web/handler)})})

(defn -main [& args] (cli/main args given))
