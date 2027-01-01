(ns robertluo.clodolt.app
  "CloDolt with all of its components: the `clodolt` command, whose server has
  the web client and runs the code of its projects."
  (:require [robertluo.clodolt.backup :as backup]
            [robertluo.clodolt.cli :as cli]
            [robertluo.clodolt.git :as git]
            [robertluo.clodolt.git.remote :as git-remote]
            [robertluo.clodolt.markdown :as markdown]
            [robertluo.clodolt.runtime :as runtime]
            [robertluo.clodolt.web :as web])
  (:gen-class))

(def given
  "What the command has here besides the API (see `cli/main`)."
  {:email-of git/email
   :formats [markdown/format]
   :folder git/folder
   :git {:start git-remote/start :fetch git-remote/fetch :send-out git-remote/send-out :would-go git-remote/would-go
         :keep-up git-remote/keep-up}
   :backups {:transact backup/transact
             :points backup/points
             :point backup/point-at
             :source backup/source
             :collections backup/collections
             :keep-up backup/keep-up}
   :served {:collections (merge runtime/collections web/collections) :web web/handler}})

(defn -main [& args] (cli/main args given))
