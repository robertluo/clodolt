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
        (testing "a branch that goes out does by itself"
          (clodolt/transact conn [[:branches nil {:branch/name "topic" :branch/change (:change/id (clodolt/change (clodolt/db conn) "main"))}]])
          (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["topic"] :change/description "Ours"}] [:branches {:branch/name "topic"} {:branch/change :x}]
                                  [:project {:project/name "p"} {:project/remotes (assoc-in (clodolt/remotes (clodolt/db conn)) ["github" :out] #{"topic"})}]])
          ;; a fetch under way then notes nothing, tells so, and is made again
          (let [[{:keys [branch commits to]}] (some :sent (repeatedly 5 next-told))]
            (is (= ["topic" 1 to] [branch commits (git root "rev-parse" "topic")]))
            (is (nil? (.poll told 1 TimeUnit/SECONDS)) "once")))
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

(deftest going-out
  (let [dir (fn [] (.toFile (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0))))
        root (dir), hub (dir)
        conn (do (db/drop! (str dbname "_out")) (clodolt/connect {:database (str dbname "_out")}))
        db #(clodolt/db conn)
        at-hub (fn [& args] (apply git hub args))
        change #(:change/id (clodolt/change (db) %))
        state (fn [b] (some #(when (= b (:branch/name %)) %) (:remote/branches (first ('rs (clodolt/pull (db) '{:remotes ?rs}))))))
        tell (fn [f] (clodolt/transact conn [[:project {:project/name (:name conn)} {:project/remotes (update (clodolt/remotes (db)) "hub" f)}]]))
        edit (fn [b id about text]
               (let [v (first (filter #(= id (:var/name %)) ('vs (clodolt/pull (db) {:vars {{:change/id (change b)} '?vs}}))))]
                 (clodolt/transact conn [[:changes nil {:change/id :x :change/parents [(change b)] :change/description about}]
                                         [:definitions {:change/id :x :definition/id (:var/definition v)} {:definition/code text}]
                                         [:branches {:branch/name b} {:branch/change :x}]])))
        util "(ns a.util)\n\n;; kept\n(defn   helper [x]\n          (inc x))\n\n(defn other   [x]\n  x)\n"]
    (git hub "init" "-q" "--bare" "-b" "main")
    (git root "init" "-q" "-b" "main")
    (commit! root "Start" {"src/a/util.clj" util "README" "hi  \n"
                           ;; not as it is printed here
                           "clodolt/decisions.edn" "[{:about   [a.util]\n  :name \"kept\", :why \"So\"}]\n"})
    (git root "remote" "add" "hub" (str hub))
    (git root "push" "-q" "hub" "main")
    (remote/start conn "hub" {:url (str hub) :git-commit "main"})
    (remote/fetch conn "hub")
    (edit "main" "other" "Other\n\nWhy" "(defn other [x] (dec x))")
    (testing "nothing goes out that is not named for it"
      (is (nil? (remote/send-out conn "hub")))
      (is (= :ahead (:branch/state (state "main")))))
    (is (= {"main" {:commits 1 :people (let [{:author/keys [name email]} (:change/author (clodolt/change (db) "main"))] [[name email 1]]) :held nil} "nope" nil}
           (remote/would-go conn "hub" ["main" "nope"])) "what would is told first")
    (tell #(assoc % :out #{"main"}))
    (testing "a change is a commit there, and no more than it edits is another"
      (is (= [["main" 1]] (map (juxt :branch :commits) (:sent (remote/send-out conn "hub")))))
      (is (= "Other\n\nWhy" (at-hub "log" "-1" "--format=%B" "main")))
      (is (= (str/replace util "(defn other   [x]\n  x)\n" "(defn other [x] (dec x))\n") (str (at-hub "show" "main:src/a/util.clj") "\n")))
      (is (= "src/a/util.clj" (at-hub "diff" "--name-only" "main~1" "main")))
      (is (= :even (:branch/state (state "main"))))
      (is (nil? (remote/send-out conn "hub")) "once"))
    (testing "it is known when it comes back, and what others put on it comes in"
      (let [was (change "main")]
        (is (= 0 (:commits (remote/fetch conn "hub"))))
        (is (= was (change "main"))))
      (git root "pull" "-q" "hub" "main")
      (commit! root "Theirs" {"src/a/more.clj" "(ns a.more)\n"})
      (git root "push" "-q" "hub" "main")
      (is (= [1 [:moved]] ((juxt :commits #(map :local (:branches %))) (remote/fetch conn "hub")))))
    (testing "a branch new there, folded into main there: all keeps its id, and main moves to that"
      (clodolt/transact conn [[:branches nil {:branch/name "topic" :branch/change (change "main")}]])
      (edit "topic" "helper" "One" "(defn helper [x] (+ 2 x))")
      (clodolt/transact conn [[:changes nil {:change/id :x :change/parents [(change "topic")] :change/description "Two"}]
                              [:definitions nil {:change/id :x :definition/file "src/a/util.clj" :definition/code "(defn added [] 1)"}]
                              [:branches {:branch/name "topic"} {:branch/change :x}]])
      (let [added (get (var-ids (db) "topic") "added")]
        (tell #(assoc % :out #{"main" "topic"}))
        (is (= [["topic" 2]] (map (juxt :branch :commits) (:sent (remote/send-out conn "hub")))))
        (clodolt/transact conn [[:branches {:branch/name "main"} {:branch/change (change "topic")}]])
        (tell #(assoc % :out #{"topic"}))
        (git root "pull" "-q" "hub" "main")
        (git root "fetch" "-q" "hub" "topic")
        (git root "merge" "-q" "--squash" "FETCH_HEAD")
        (git root "commit" "-q" "-m" "Topic (#1)")
        (git root "push" "-q" "hub" "main" ":topic")
        (let [{:keys [branches withdrawn]} (remote/fetch conn "hub")]
          (is (= [["main" :moved]] (map (juxt :branch :local) branches)))
          (is (= #{"topic"} withdrawn) "deleted there, it goes out no more")
          (is (nil? (:out (get (clodolt/remotes (db)) "hub")))))
        (is (= "Topic (#1)" (:change/description (clodolt/change (db) "main"))))
        (is (= added (get (var-ids (db) "main") "added")))
        (is (nil? (remote/send-out conn "hub")))))
    (testing "where someone was faster, nothing is overwritten"
      (tell #(assoc % :out #{"main"}))
      (edit "main" "other" "Ours" "(defn other [x] (* 2 x))")
      (let [theirs (commit! root "Faster" {"README" "ho\n"})]
        (git root "push" "-q" "hub" "main")
        (let [{:keys [sent unsent]} (remote/send-out conn "hub")]
          (is (= [] sent))
          (is (str/includes? (:why (unsent "main")) "rejected"))
          (is (= (unsent "main") (:branch/unsent (state "main")))))
        (is (= theirs (at-hub "rev-parse" "main")))
        (remote/fetch conn "hub")
        (is (= :diverged (:branch/state (state "main"))))
        (is (= {:sent [] :unsent {}} (remote/send-out conn "hub")))
        (is (nil? (:branch/unsent (state "main"))) "the state says it now"))
      (testing "merged here, the merge goes, with both"
        (clodolt/transact conn [[:changes nil {:change/id :m :change/parents [(change "main") (change "main@hub")] :change/description "Merge"}]
                                [:branches {:branch/name "main"} {:branch/change :m}]])
        (is (= [["main" 2]] (map (juxt :branch :commits) (:sent (remote/send-out conn "hub")))))
        (is (= 3 (count (str/split (at-hub "log" "-1" "--format=%H %P" "main") #" "))))
        (is (= "ho" (at-hub "show" "main:README")))))))
