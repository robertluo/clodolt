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
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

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
          (is (nil? (:failing (get (clodolt/remotes (clodolt/db conn)) "github")))))
        (testing "how the two are can be asked for"
          (let [standing #(first ('rs (clodolt/pull (clodolt/db conn) '{:remotes ?rs})))
                state #(:branch/state (first (:remote/branches (standing))))
                elsewhere (io/file (str root "-away"))]
            (is (= :even (state)))
            (.renameTo root elsewhere)
            (is (thrown? clojure.lang.ExceptionInfo (remote/fetch conn "github")))
            (let [away (:remote/away (standing))]
              (is (string? (:why away)))
              (is (thrown? clojure.lang.ExceptionInfo (remote/fetch conn "github")))
              (is (= away (:remote/away (standing))) "since it first did not"))
            (.renameTo elsewhere root)
            (remote/fetch conn "github")
            (is (nil? (:remote/away (standing))))
            (git root "reset" "-q" "--hard" "HEAD~1")
            (commit! root "Otherwise" {"src/a/more.clj" "(ns a.more)\n\n(def x 1)\n"})
            (remote/fetch conn "github")
            (is (= :rewritten (state)))
            (remote/fetch conn "github")
            (is (= :rewritten (state)) "the next fetch, too")))))))

(deftest kept-in-step
  (let [reg (str dbname "_reg"), _ (run! db/drop! [reg (str dbname "_p") (str dbname "_bad")])
        root (.toFile (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0)))
        away (io/file (str root "-away"))
        server (clodolt/connect {:registry reg :user {:user/name "ann" :user/email "a@x"} :founder? true})
        _ (clodolt/transact server [[:registry nil {:project/name "p" :project/database (str dbname "_p")}]])
        conn (clodolt/connect {:registry reg :project "p" :user {:user/name "ann" :user/email "a@x"}})
        ;; before it, by name, one that cannot be read
        _ (clodolt/transact server [[:registry nil {:project/name "bad" :project/database (str dbname "_bad")}]])
        _ (db/drop! (str dbname "_bad"))
        ops (fn [] (count (clodolt/op-log (clodolt/db conn))))
        told (LinkedBlockingQueue.)
        next-told #(.poll told 60 TimeUnit/SECONDS)]
    (git root "init" "-q" "-b" "main")
    (commit! root "Start" {"a.clj" "(ns a)\n"})
    (remote/start conn "github" {:url (str root) :git-commit "main"})
    (let [end (remote/keep-up server {:every-ms 50 :tell #(.put told %)})]
      (try
        (is (= ["bad" nil] ((juxt :project :remote) (next-told))) "one that cannot be read is told, and no hindrance")
        (commit! root "More" {"b.clj" "(ns b)\n"})
        (is (= ["p" "github" 1 {}] ((juxt :project :remote :commits :failing) (next-told))))
        (let [torn (commit! root "Torn" {"b.clj" "(ns b"}), before (next-told), n (ops)]
          (is (= torn (get-in before [:failing "main" :commit])))
          (is (nil? (.poll told 1 TimeUnit/SECONDS)) "told once")
          (is (= n (ops)) "and nothing is written where nothing is new"))
        (.renameTo root away)
        (is (:failed (next-told)))
        (.renameTo away root)
        (commit! root "Mended" {"b.clj" "(ns b)\n\n(def x 1)\n"})
        (is (= [1 {}] ((juxt :commits :failing) (next-told))) "it is tried again")
        (is (= "Mended" (first (str/split-lines (:change/description (clodolt/change (clodolt/db conn) "main"))))))
        (finally (end))))
    (is (nil? (.poll told)))))

(deftest which-branches
  (let [root (.toFile (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0)))
        conn (do (db/drop! (str dbname "_branches")) (clodolt/connect {:database (str dbname "_branches")}))
        seen #(set (filter (fn [b] (str/includes? b "@")) (map :branch/name ('bs (clodolt/pull (clodolt/db conn) '{:branches ?bs})))))
        choose (fn [f] (clodolt/transact conn [[:project {:project/name (:name conn)} {:project/remotes (update (clodolt/remotes (clodolt/db conn)) "github" f)}]]))]
    (git root "init" "-q" "-b" "main")
    (commit! root "Before" {"a.clj" "(ns a)\n"})
    (git root "checkout" "-q" "-b" "old")
    (commit! root "Old" {"old.clj" "(ns old)\n"})
    (git root "checkout" "-q" "main")
    (commit! root "Start" {"a.clj" "(ns a)\n\n(def x 1)\n"})
    (remote/start conn "github" {:url (str root) :git-commit "main"})
    (git root "checkout" "-q" "-b" "feat/one")
    (commit! root "One" {"one.clj" "(ns one)\n"})
    (git root "branch" "npm/@x/y")
    (testing "all there are, but those that cannot be"
      (is (= [1 #{"old" "npm/@x/y"}] ((juxt :commits (comp set keys :left)) (remote/fetch conn "github"))))
      (is (= #{"main@github" "feat/one@github"} (seen))))
    (testing "or those chosen"
      (choose #(assoc % :branches #{"main"}))
      (is (= {} (:left (remote/fetch conn "github"))))
      (is (= #{"main@github"} (seen)))
      (choose #(dissoc % :branches))
      (is (= 0 (:commits (remote/fetch conn "github"))) "they are here still")
      (is (= #{"main@github" "feat/one@github"} (seen))))
    (testing "one that is there no more is not said to be"
      (git root "checkout" "-q" "main")
      (git root "branch" "-D" "feat/one")
      (remote/fetch conn "github")
      (is (= #{"main@github"} (seen))))))
