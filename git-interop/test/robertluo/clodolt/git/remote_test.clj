(ns robertluo.clodolt.git.remote-test
  "That a Git repository is fetched from: git, its commits' files and the project are
  connected. Makes anew database clodolt_git_remote."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.git.commits :as commits]
            [robertluo.clodolt.git.remote :as remote])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_git_remote")

(defn- git [root & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-c" "user.name=Bea" "-c" "user.email=bea@example.com" "-c" "commit.gpgsign=false"
                                      (concat args [:dir (str root)]))]
    (assert (zero? exit) err)
    (str/trim out)))

(defn- commit!
  "Commits `files`, {path text or nil}, in `root`. Answers its sha."
  [root message files]
  (doseq [[path text] files :let [f (io/file root path)]]
    (if text (do (io/make-parents f) (spit f text)) (io/delete-file f)))
  (git root "add" "-A")
  (git root "commit" "-q" "--date=2026-01-02T03:04:05Z" "-m" message)
  (git root "rev-parse" "HEAD"))

(defn- var-ids [db rev]
  (into {} (map (juxt :var/name :var/id)) ('vs (clodolt/pull db {:vars {{:change/id (:change/id (clodolt/change db rev))} '?vs}}))))

(deftest a-git-remote
  (let [root (.toFile (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0)))
        util "(ns a.util\n  (:require [clojure.string]))\n\n(defn   helper [x]\n  (inc x))\n"
        conn (do (db/drop! dbname) (clodolt/connect {:database dbname}))
        main #(clodolt/change (clodolt/db conn) %)]
    (git root "init" "-q" "-b" "main")
    (commit! root "Before" {"src/a/util.clj" "(ns a.util)\n"})
    (let [first-sha (commit! root "Start" {"src/a/util.clj" util "README" "hi\n"})]
      (testing "an empty project starts with a commit of it"
        (remote/start conn "github" {:url (str root) :git-commit "main"})
        (is (= (:change/commit (main "main")) (:change/commit (main "main@github"))))
        (is (= (commits/change-id first-sha) (:change/id (main "main")))))
      (let [ids (var-ids (clodolt/db conn) "main")
            fixed (do (commit! root "Torn" {"src/a/util.clj" (str util "\n(defn torn [")})
                      (commit! root "Rename\n\nWhy" {"src/a/util.clj" (str/replace util "helper" "assist") "bin/run" "x\n"}))
            {:keys [commits branches passed failing]} (remote/fetch conn "github")
            {:change/keys [description author date id]} (main "main")]
        (testing "what came after is brought, one change each, as Git has it"
          (is (= [1 [:moved] 1 {}] [commits (map :local branches) (count passed) failing]))
          (is (= (commits/change-id fixed) id))
          (is (str/starts-with? description "Rename\n\nWhy\n\nStands for Git's "))
          (is (= [{:author/name "Bea" :author/email "bea@example.com"} #inst "2026-01-02T03:04:05"] [author date]))
          (is (= (ids "helper") (get (var-ids (clodolt/db conn) "main") "assist")) "what was renamed is the same"))
        (is (= [0 [:same]] ((juxt :commits #(map :local (:branches %))) (remote/fetch conn "github"))) "once")
        (testing "a tip that does not read is told, and the branch stays"
          (let [torn (commit! root "Torn again" {"src/a/more.clj" "(ns a.more"})
                failing (:failing (remote/fetch conn "github"))]
            (is (= torn (get-in failing ["main" :commit])))
            (is (= failing (:failing (remote/fetch conn "github")) (:failing (get (clodolt/remotes (clodolt/db conn)) "github"))) "since when it was first seen")
            (is (= id (:change/id (main "main@github")))))
          (commit! root "Mended" {"src/a/more.clj" "(ns a.more)\n"})
          (is (= {} (:failing (remote/fetch conn "github"))))
          (is (nil? (:failing (get (clodolt/remotes (clodolt/db conn)) "github")))))))))
