(ns robertluo.clodolt.cli-test
  "The command, run in this process on database clodolt_cli_test, which it
  makes anew, and a served project's (clodolt_cli_test_served)."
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

(deftest command-line
  (is (= 2 (first (cli/run []))))
  (is (= 2 (first (cli/run ["import"]))))
  (is (= 2 (first (cli/run ["export" "x" "--branch"]))))
  (is (= 2 (first (cli/run ["export" "x" "y" "--server" "http://127.0.0.1:1"]))) "--server needs --project")
  (is (= 2 (first (cli/run ["describe" "x" "-m"]))) "an option without its value")
  (is (= 2 (first (cli/run ["describe" "x"]))) "describe needs -m")
  (db/drop! dbname)
  (is (str/includes? (run "op" "log" "--limit" "1") "\n") "an option with its value"))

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
          (is (not (str/includes? (run "log") y)))))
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

(deftest a-merge-says-what-to-check
  (db/drop! dbname)
  (run "import" (project-dir))
  (let [a (id-in (run "new" "main" "-m" "A")) b (id-in (run "new" "main" "-m" "B"))
        edit (fn [rev f] (let [dir (str (io/file (temp-dir) "view"))]
                           (run "export" rev dir) (edit! dir "core.clj" f) (run "sync" dir)))]
    (edit a #(str/replace % "[x] (inc x)" "[x y] (+ x y)"))
    (edit b #(str % "\n(defn more [x] (helper x))\n"))
    (let [said (run "new" a b)]
      (is (str/includes? said (str "Check: core/more (core.clj), added in " b ", uses core/helper, whose arguments changed elsewhere")))
      (is (str/includes? (run "status" (id-in said)) "No conflicts\nCheck: core/more"))
      (testing "changes abandoned, a merge first"
        (run! #(is (str/starts-with? (run "abandon" %) "Abandoned")) [(id-in said) a b])))))

(deftest a-change-rewritten-under-another
  (db/drop! dbname)
  (run "import" (project-dir))
  (let [a (id-in (run "new" "main" "-m" "A"))
        b (id-in (run "new" a "-m" "B"))
        edit (fn [rev f] (let [dir (str (io/file (temp-dir) "view"))]
                           (run "export" rev dir) (edit! dir "core.clj" f) (run "sync" dir)))
        check (str "Check: core/more (core.clj), added in " b ", uses core/helper, whose arguments changed elsewhere")]
    (is (not (str/includes? (edit b #(str % "\n(defn more [x] (helper x))\n")) "Check")))
    (is (str/includes? (edit a #(str/replace % "[x] (inc x)" "[x y] (+ x y)")) (str "In change " b ", rebased: " check)))
    (is (= (str "No conflicts\n" check) (run "status" b)))
    (is (= "No conflicts" (run "status" a)))
    (is (str/includes? (run "rebase" b "main") "Rebased"))
    (is (= "No conflicts" (run "status" b)) "back on what it was written for")))

(deftest what-is-decided
  (db/drop! dbname)
  (run "import" (project-dir))
  (let [conn (clodolt/connect {:database dbname})
        c (get-in (clodolt/transact conn [[:changes nil {:change/id :c :change/parents ["main"]}]
                                          [:decisions nil {:change/id :c :decision/name "no more" :decision/why "Enough.\nReally." :decision/enforced? true
                                                           :decision/where '[(named ?var "more")]}]
                                          [:branches {:branch/name "main"} {:branch/change :c}]])
                  [:tempids :c])
        b (id-in (run "new" c "-m" "B"))
        view (str (io/file (temp-dir) "view"))]
    (run "export" b view)
    (is (.isFile (io/file view "clodolt/decisions.edn")))
    (edit! view "core.clj" #(str % "\n(defn more [] 1)\n"))
    (run "sync" view)
    (is (= "No conflicts\nDecided: core/more (core.clj) is against \"no more\": Enough." (run "status" b)))
    (is (thrown-with-msg? Exception #"\"no more\" is against core/more" (run "branch" "main" b)))))

(deftest checked
  (let [root (project-dir)
        decide (fn [s] (io/make-parents (io/file root "clodolt/x")) (spit (io/file root "clodolt/decisions.edn") s))
        check (fn [] (with-redefs [db/ensure! (fn [& _] (throw (ex-info "No database is to be made" {})))]
                       (cli/run ["check" root])))]
    (is (= [0 "Nothing is against what is decided"] (check)) "nothing is")
    (decide "[{:name \"none\" :about [core/run] :where [(named ?var \"more\")] :enforced? true}]")
    (is (= [0 "Nothing is against what is decided"] (check)))
    (decide "[{:name \"direct\" :why \"No reason.\" :where [(uses ?unit ?var) (named ?var \"helper\")]}]")
    (is (= [0 "Decided: core/run (core.clj) is against \"direct\", by core/helper: No reason."] (check)) "told only")
    (decide "[{:name \"direct\" :where [(uses ?unit ?var) (named ?var \"helper\")] :enforced? true}]")
    (is (= [1 "Decided: core/run (core.clj) is against \"direct\", by core/helper"] (check)))
    (decide "[{:name \"x\" :about [core/gone]}]")
    (is (thrown-with-msg? Exception #"core/gone, which is not there" (check)))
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
           (is (= (str "backup is project p at " url "/api")
                  (run "remote" "backup" url "--project" "p")))
           (is (thrown-with-msg? Exception
                                 #"No remote nope"
                                 (run "fetch" "--remote" "nope"))))
         (finally (server/stop! srv)))))

(deftest who-it-is-done-by
  (db/drop! dbname)
  (let [system (System/getProperty "user.name")
        asked {:email-of (constantly "git@example.com")}
        ;; the author of the change the command names, and the operation's user
        by (fn [given & args]
             (with-redefs [db/database-name (constantly dbname)
                           cli/asked-database (constantly nil)]
               (let [[code text] (cli/run (vec args) given)
                     db (clodolt/db (clodolt/connect {:database dbname}))
                     {:author/keys [name email]}
                       (:change/author (clodolt/change db (id-in text)))]
                 (is (= 0 code) text)
                 [name email (:user (first (clodolt/op-log db 1)))])))
        view (str (io/file (temp-dir) "view"))]
    (is (= [system "git@example.com" system] (by asked "import" (project-dir)))
        "the system's user, with the email there is")
    (is (= ["ann" "ann@example.com" "ann"]
           (by asked
               "new" "main"
               "-m" "A"
               "--user" "ann"
               "--email" "ann@example.com"))
        "who is given")
    (is (= ["ann" "git@example.com" "ann"]
           (by asked "new" "main" "-m" "B" "--user" "ann")))
    (is
      (= ["ann" "ann@localhost" "ann"]
         (by {:email-of (constantly nil)} "new" "main" "-m" "C" "--user" "ann"))
      "no email to be had")
    (is (= [system (str system "@localhost") system]
           (by {} "new" "main" "-m" "D"))
        "nothing to ask")
    (testing "a view's edits"
      (run "export" "main" view)
      (edit! view "core.clj" #(str/replace % "(inc x)" "(+ x 2)"))
      (is (= [system "git@example.com" system] (by asked "sync" view))))
    (testing "asked only when something is done as someone"
      (let [never {:email-of #(throw (ex-info "Asked" {}))}]
        (is (= 2 (first (cli/run ["describe" "x"] never))))
        (is (= 0 (first (cli/run ["check" (project-dir)] never))))))))
