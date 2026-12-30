(ns robertluo.clodolt.cli-test
  "That the command is connected: run in this process on database
  clodolt_cli_test, which it makes anew, and a served project's
  (clodolt_cli_test_served). What it is asked and says is tested in
  `cli.command-test` and `cli.text-test`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.cli :as cli]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.server :as server])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_cli_test")

(defn- temp-dir [] (str (Files/createTempDirectory "clodolt-cli" (make-array FileAttribute 0))))

(defn- edit! [dir path f] (let [file (io/file dir path)] (spit file (f (slurp file)))))

(defn- project-dir []
  (let [root (temp-dir)]
    (spit (io/file root "core.clj") "(ns core)\n\n(defn helper [x] (inc x))\n\n(defn run [x] (helper x))\n")
    root))

(defn- run
  "What the command says to `args`; it must succeed."
  [& args]
  (with-redefs [db/database-name (constantly dbname)
                cli/asked-database (constantly nil)]
    (let [[code text] (cli/run (vec args))]
      (is (= 0 code) (str args " " text))
      text)))

(defn- id-in [text] (second (re-find #"change ([k-z]{12})" text)))

(deftest working
  (db/drop! dbname)
  (let [root (project-dir)
        view (str (io/file (temp-dir) "view"))]
    (is (re-find #"Imported 1 Clojure files .* and 0 other files as change" (run "import" root)))
    (is (= (str "Exported 1 files to " view) (run "export" "main" view)))
    (is (thrown-with-msg? Exception #"empty or new" (run "export" "main" view)))
    (is (= "Nothing changed" (run "sync" view)))
    (edit! view "core.clj" #(str/replace % "(defn helper" "(defn assist"))
    (let [said (run "sync" view)
          x (id-in said)]
      (is (str/includes? said "Renamed core/helper -> core/assist"))
      (is (str/includes? said "Rewritten in the view: core.clj"))
      (is (str/starts-with? (run "describe" x "-m" "Assist") (str "Described change " x ", commit ")))
      (is (str/includes? (run "log") (str "○ " x)))
      (is (str/includes? (run "log") "  Assist"))
      (is (= "No conflicts" (run "status" x)))
      (is (str/includes? (run "op" "log") "Describe change"))
      (testing "changes"
        (let [y (id-in (run "new" x "-m" "Next"))
              z (id-in (run "new" "main" "-m" "Aside"))]
          (is (str/starts-with? (run "rebase" z y) (str "Rebased change " z)))
          (is (= (str "Abandoned change " z) (run "abandon" z)))
          (is (str/starts-with? (run "squash" y) (str "Squashed " y " into change " x)))
          (is (not (str/includes? (run "log") y))))
        (let [y (id-in (run "new" x "-m" "Next"))
              z (id-in (run "new" y "-m" "Last"))]
          (is (str/starts-with? (run "squash" (str x ".." z)) (str "Squashed 2 changes into change " x)))
          (is (str/includes? (run "op" "log" "--limit" "1") (str "Squash 2 changes up to " z " into " x)))
          (run "undo")
          (is (str/includes? (run "log") y) "undone as one")
          (run "squash" (str x ".." z))))
      (testing "code read again"
        (let [said (run "reread" x)]
          (is (str/includes? said "Nothing new was found") "it was read by this one")
          (run "abandon" (id-in said))))
      (testing "branches, and a merge"
        (is (str/starts-with? (run "branch" "topic" x) (str "Branch topic points at change " x)))
        (is (str/starts-with? (run "branch" "topic" x) "Branch topic points at"))
        (let [m (id-in (run "merge" "topic"))]
          (is (str/includes? (run "log") "Merge topic into main"))
          (is (str/includes? (run "log") (str "◆ " m)))))
      (testing "undone, and put back"
        (let [op (subs (run "op" "log" "--limit" "1") 0 8)]
          (is (re-find #"(?s)Undid \w{8}: Merge topic into main.*  main: \w{8} -> \w{8}" (run "undo")))
          (is (str/starts-with? (run "op" "restore" op) (str "Restored to " op ": Merge topic into main")))
          (is (str/starts-with? (run "op" "restore" op) "Nothing changed"))))
      (testing "the project's own directory as a view, brought to a change"
        (let [m (id-in (run "link" view "main"))]
          (is (string? m)))
        (is (thrown-with-msg? Exception #"do not say" (run "link" (project-dir) "main")))
        (is (re-find #"is a view of change \w+, \d+ files written" (run "checkout" x view)))))))

(deftest what-there-is-to-look-at
  (db/drop! dbname)
  (run "import" (project-dir))
  (clodolt/transact (clodolt/connect {:database dbname})
                    [[:changes nil {:change/id :c :change/parents ["main"]}]
                     [:decisions nil {:change/id :c :decision/name "no more" :decision/why "Enough." :decision/where '[(named ?var "more")]}]
                     [:branches {:branch/name "main"} {:branch/change :c}]])
  (let [a (id-in (run "new" "main" "-m" "A"))
        b (id-in (run "new" a "-m" "B" "--user" "ann"))
        edit (fn [rev f] (let [dir (str (io/file (temp-dir) "view"))]
                           (run "export" rev dir) (edit! dir "core.clj" f) (run "sync" dir)))
        decided "Decided: core/more (core.clj) is against \"no more\": Enough."
        check (str "Check: core/more (core.clj), added in " b ", uses core/helper, whose arguments changed elsewhere")]
    (is (= "ann" (:author/name (:change/author (clodolt/change (clodolt/db (clodolt/connect {:database dbname})) b)))) "by who is given")
    (is (str/ends-with? (edit b #(str % "\n(defn more [x] (helper x))\n")) decided))
    (is (str/includes? (edit a #(str/replace % "[x] (inc x)" "[x y] (+ x y)")) (str "In change " b ", rebased: " check)))
    (is (= (str "No conflicts\n" check "\n" decided) (run "status" b)))
    (is (= 2 (first (cli/run ["describe" b] {:email-of #(throw (ex-info "Asked" {}))}))) "nothing is done, nor asked, for what is no command")))

(deftest checked
  (let [root (project-dir)
        decide (fn [s] (io/make-parents (io/file root "clodolt/x")) (spit (io/file root "clodolt/decisions.edn") s))
        check (fn [] (with-redefs [db/ensure! (fn [& _] (throw (ex-info "No database is to be made" {})))]
                       (cli/run ["check" root])))]
    (is (= [0 "Nothing is against what is decided"] (check)) "nothing is")
    (decide "[{:name \"direct\" :where [(uses ?unit ?var) (named ?var \"helper\")] :enforced? true}]")
    (is (= [1 "Decided: core/run (core.clj) is against \"direct\", by core/helper"] (check)))
    (is (thrown-with-msg? Exception #"No directory" (cli/run ["check" (str root "/nope")])))))

(deftest elsewhere
  (run! db/drop! [dbname (str dbname "_served") (str dbname "_registry")])
  (let [served (clodolt/connect {:database (str dbname "_served")})
        root (project-dir)
        _ (clodolt/transact served
                            (clodolt/edits (clodolt/db (clodolt/connect
                                                         {:directory root}))
                                           (clodolt/db served)))
        me {:user/name "ann" :user/email "ann@example.com"}
        projects (clodolt/connect
                   {:registry (str dbname "_registry") :user me :founder? true})
        _ (clodolt/transact projects
                            [[:registry nil
                              {:project/name dbname
                               :project/database (str dbname "_served")}]])
        srv (server/start! projects {:port 0 :user me})
        url (str "http://127.0.0.1:" (server/port srv))
        view (str (io/file (temp-dir) "view"))]
    (try (testing "a view of a project served, no database here in between"
           (is (= (str "Exported 1 files to " view)
                  (run "export" "main" view "--server" url "--project" dbname)))
           (edit! view "core.clj" #(str/replace % "(inc x)" "(+ x 2)"))
           (let [x (id-in (run "sync" view))]
             (is (= x (subs (:change/id (clodolt/change served x)) 0 12))
                 "it is written there")
             (is (re-find #"1 files written" (run "checkout" "main" view)))
             (is (re-find
                   #"is a view of change"
                   (run "link" root "main" "--server" url "--project" dbname)))
             (is (= "Nothing changed" (run "sync" root)))))
         (testing "a clone, fetched and pushed"
           (is (thrown? Exception (run "clone" url "nope")))
           (is (not (db/exists? "nope")) "one that fails makes no database")
           (is (str/includes? (run "clone" url dbname "--user" "bea")
                              "main moved along"))
           (is (str/includes? (run "op" "log" "--limit" "1") "  bea\n")
               "by who is given")
           (is (thrown-with-msg? Exception #"in use" (run "clone" url dbname)))
           (is (= (str "origin " url "/api " dbname) (run "remote")))
           (is (= "Nothing to push" (run "push")))
           (let [mine (id-in (run "new" "main" "-m" "Mine"))]
             (run "branch" "main" mine)
             (is (str/includes? (run "fetch") "main is ahead"))
             (is (str/starts-with? (run "push") "Sent 1 commits\n  main: "))
             (is (= mine
                    (subs (:change/id (clodolt/change served "main")) 0 12)))
             (is (str/includes? (run "fetch") "main is the same")))
           (testing "a change rewritten there, which is here as it was, too"
             (let [x (id-in (run "new" "main" "-m" "Here"))
                   commit #(second (re-find (re-pattern (str "(?m)^. " x " (\\w{8}).*\n  " %)) (run "log")))]
               (run "branch" "topic" x)
               (run "push" "--branch" "topic")
               (clodolt/transact served [[:changes {:change/id (:change/id (clodolt/change served x))} {:change/description "There"}]])
               (run "branch" "mine" x)
               (run "branch" "topic" "main")
               (run "fetch")
               (is (thrown-with-msg? Exception #"divergent: 2 commits, say which" (run "abandon" x)))
               (is (str/starts-with? (run "describe" (commit "Here") "-m" "Again") (str "Described change " x ", commit " (commit "Again"))))
               (is (str/starts-with? (run "rebase" "mine" "main") (str "Rebased change " x)))
               (is (= (str "Abandoned change " x) (run "abandon" (commit "Again"))))
               (is (nil? (commit "Again")))
               (is (str/starts-with? (run "branch" "mine" "topic@origin") (str "Branch mine points at change " x ", commit " (commit "There"))))))
           (is (= (str "backup is project p at " url "/api")
                  (run "remote" "backup" url "--project" "p")))
           (is (thrown-with-msg? Exception
                                 #"No remote nope"
                                 (run "fetch" "--remote" "nope"))))
         (finally (server/stop! srv)))))
