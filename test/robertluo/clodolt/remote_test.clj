(ns robertluo.clodolt.remote-test
  "Clone, fetch and push between databases. Makes anew databases
  clodolt_remote_test (the server's project t: ann its admin, max a member,
  rita a reader), its _registry, and the clones' _a and _b."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.server :as server]
            [robertluo.clodolt.store :as store])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_remote_test")
(def ^:private a-db (str dbname "_a"))
(def ^:private b-db (str dbname "_b"))

(defn- project-dir []
  (let [root (str (Files/createTempDirectory "clodolt-remote" (make-array FileAttribute 0)))]
    (doseq [[path text] {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (with-open [o (io/output-stream (io/file root "logo.bin"))] (.write o (byte-array (map unchecked-byte (range 256)))))
    root))

(defn- setup
  "The server's repo, imported into."
  []
  (run! db/drop! [dbname a-db b-db])
  (let [r (clodolt/repo {:db dbname})]
    (clodolt/import! r (project-dir))
    r))

(defn- in-process [server] {:url "http://in.process" :project dbname :pull (api/local server)})
(defn- said
  "The graph at `rev`, its bytes comparable."
  [repo rev]
  (update (clodolt/graph repo rev) :assets update-vals #(update % :content vec)))
(defn- head [repo b] (get (ops/heads (:conn repo)) b))
(defn- code [repo rev] (:code (ops/commit (:conn repo) (history/resolve-rev repo (history/commits (:conn repo)) rev))))

(defn- rename
  "Renames var `from`, as a new change on `branch`, which moves to it."
  [repo branch from to]
  (let [{:keys [change]} (clodolt/new! repo [branch] {:description (str from " -> " to)})]
    (clodolt/amend! repo change (fn [g] (let [id (some (fn [[id v]] (when (= from (:name v)) id)) (:vars g))]
                                          (assoc-in g [:vars id :name] to))))
    (clodolt/set-branch! repo branch change)
    change))

(defn- var-names [repo rev] (set (map :name (remove :external? (vals (:vars (clodolt/graph repo rev)))))))

(deftest over-http
  (setup)
  (db/drop! (str dbname "_registry"))
  (let [reg (doto (registry/open {:db (str dbname "_registry")})
              (registry/create! {:name "t" :database dbname :admin "ann"} "root")
              (registry/grant! "t" "max" :member "ann")
              (registry/grant! "t" "rita" :reader "ann"))
        srv (server/start! reg {:port 0 :identity-of (fn [r] (when-let [u (get-in r [:headers "x-user"])]
                                                               {:user/name u :user/email (str u "@example.com")}))})
        origin (:conn (registry/repo reg "t"))
        as (fn [u] {:headers {"X-User" u}})
        there (clodolt/repo {:db dbname})]
    (try
      (let [{a :repo :keys [commits branches]}
            (clodolt/clone! a-db (merge (as "rita") {:url (str "http://127.0.0.1:" (server/port srv)) :project "t"}))]
        (testing "a clone holds the same commits, under the same ids"
          (is (= 1 commits))
          (is (= [["main" :moved]] (map (juxt :branch :local) branches)))
          (is (= (get (ops/heads origin) "main") (head a "main") (head a "main@origin")))
          (is (= (said there "main") (said a "main"))))
        (testing "credentials are not stored"
          (is (= #{:url :project} (set (keys (get (clodolt/remotes a) "origin"))))))
        (testing "who may push: roles say so"
          (rename a "main" "helper" "assist")
          (clodolt/set-branch! a "topic" "main")
          (is (thrown? ExceptionInfo (clodolt/push! a (as "rita"))) "a reader pushes nothing")
          (is (thrown-with-msg? ExceptionInfo #"protected" (clodolt/push! a (as "max"))) "a member not to main")
          (is (= [{:branch "topic" :from nil :to (head a "topic")}] (:branches (clodolt/push! a (assoc (as "max") :branches ["topic"])))))
          (is (= [(head a "main@origin")] [(get (ops/heads origin) "main")]) "main is where it was")
          (is (= 1 (count (:branches (clodolt/push! a (as "ann")))))))
        (is (= (head a "main") (head a "main@origin") (get (ops/heads origin) "main")))
        (is (= #{"assist" "run"} (var-names there "main")))
        (is (= "ann" (:user (first (ops/log origin 1)))) "recorded there as done by who pushed"))
      (testing "a clone that fails leaves nothing"
        (is (thrown? ExceptionInfo (clodolt/clone! b-db (merge (as "rita") {:url (str "http://127.0.0.1:" (server/port srv)) :project "nope"}))))
        (is (not (db/exists? b-db))))
      (finally (server/stop! srv)))))

(deftest both-sides-go-on
  (let [server (setup)
        at (in-process server)
        a (:repo (clodolt/clone! a-db at))
        b (:repo (clodolt/clone! b-db at))]
    (testing "nothing new"
      (is (= {:commits 0 :branches []} (clodolt/push! a at)))
      (is (= :same (:local (first (:branches (clodolt/fetch! a at)))))))
    (rename a "main" "helper" "assist")
    (is (= :ahead (:local (first (:branches (clodolt/fetch! a at))))))
    (is (= 1 (:commits (clodolt/push! a at))))
    (rename b "main" "run" "go")
    (testing "a push that would lose the other's work is refused"
      (is (thrown-with-msg? ExceptionInfo #"has moved: fetch first" (clodolt/push! b at)))
      (is (= :diverged (:local (first (:branches (clodolt/fetch! b at))))))
      (is (thrown-with-msg? ExceptionInfo #"merge main@origin into it" (clodolt/push! b at))))
    (testing "merged, it goes"
      (is (empty? (:conflicts (clodolt/merge! b "main" "main@origin"))))
      (is (= 2 (:commits (clodolt/push! b at))) "the change and the merge")
      (is (= #{"assist" "go"} (var-names server "main"))))
    (testing "and the first moves along"
      (is (= :moved (:local (first (:branches (clodolt/fetch! a at))))))
      (is (= (head server "main") (head a "main") (head b "main")))
      (is (= (code server "main") (code a "main") (code b "main")))
      (is (= (said server "main") (said a "main"))))
    (testing "a fetch is one operation, undone as one"
      (rename server "main" "go" "start")
      (let [was (ops/heads (:conn a))]
        (clodolt/fetch! a at)
        (is (= :fetch (:kind (first (clodolt/op-log a 1)))))
        (clodolt/undo! a)
        (is (= was (ops/heads (:conn a))))))))

(deftest open-conflicts-stay-here
  (let [server (setup)
        at (in-process server)
        a (:repo (clodolt/clone! a-db at))]
    (rename server "main" "helper" "assist")
    (rename a "main" "helper" "aid")
    (clodolt/fetch! a at)
    (is (seq (:conflicts (clodolt/merge! a "main" "main@origin"))))
    (is (thrown-with-msg? ExceptionInfo #"open conflicts" (clodolt/push! a at)))))

(deftest a-remotes-branches-are-its-own
  (let [server (setup)
        at (in-process server)
        a (:repo (clodolt/clone! a-db at))
        {:keys [change]} (clodolt/new! a ["main"] {:description "topic"})]
    (clodolt/set-branch! a "topic" change)
    (clodolt/describe! a change "described before the push")
    (clodolt/push! a (assoc at :branches ["topic"]))
    (testing "what was pushed cannot be rewritten"
      (is (thrown? ExceptionInfo (clodolt/describe! a change "after"))))
    (testing "and only fetch and push move them"
      (is (thrown-with-msg? ExceptionInfo #"follows a remote" (clodolt/set-branch! a "main@origin" "topic")))
      (is (thrown-with-msg? ExceptionInfo #"follows a remote" (clodolt/delete-branch! a "main@origin")))
      (is (thrown-with-msg? ExceptionInfo #"follows a remote" (clodolt/merge! a "main@origin" "topic"))))
    (testing "a branch deleted there is no longer seen here"
      (clodolt/delete-branch! server "topic")
      (clodolt/fetch! a at)
      (is (nil? (head a "topic@origin")))
      (is (some? (head a "topic"))))
    (testing "a clone needs a new database"
      (is (thrown-with-msg? ExceptionInfo #"in use" (clodolt/clone! a-db at)))
      (is (db/exists? a-db)))))

(deftest a-fetch-cut-short-goes-on
  (let [server (setup)
        at (in-process server)
        a (:repo (clodolt/clone! a-db at))
        _ (doseq [[x y] (partition 2 1 (cons "helper" (map #(str "h" %) (range 20))))] (rename server "main" x y))
        calls (atom 0)
        failing (fn [pattern] (if (> (swap! calls inc) 3) {:errors [{:code :http :reason "gone"}]} ((:pull at) pattern)))
        was (ops/heads (:conn a))]
    (is (thrown-with-msg? ExceptionInfo #"gone" (clodolt/fetch! a (assoc at :pull failing))))
    (is (= was (ops/heads (:conn a))) "no branch moved")
    (is (= 4 (:commits (clodolt/fetch! a at))) "what came the first time is not asked for again")
    (is (= (head server "main") (head a "main")))))

(deftest received-commits-are-checked
  (let [server (setup)
        at (in-process server)
        a (:repo (clodolt/clone! a-db at))
        _ (rename a "main" "helper" "assist")
        good (exchange/packed a (ops/commit (:conn a) (head a "main")))
        other (exchange/packed a (ops/commit (:conn a) (head a "main@origin")))
        refused? (fn [c] (try (exchange/receive! server c) false (catch ExceptionInfo _ true)))]
    (is (refused? (assoc good :commit/author {:author/name "someone" :author/email "else"})))
    (is (refused? (assoc good :commit/code store/no-code)))
    (is (refused? (assoc good :commit/pack (:commit/pack other))))
    (is (refused? (dissoc good :commit/pack)))
    (is (refused? (assoc good :commit/parents ["0000000000000000000000000000000000000000"])))
    (is (nil? (ops/commit (:conn server) (:commit/id good))) "and none of it is kept")
    (is (true? (exchange/receive! server good)))
    (is (false? (exchange/receive! server good)) "twice is once")
    (testing "a push from where the branch no longer is"
      (is (thrown-with-msg? ExceptionInfo #"has moved"
                            (exchange/move! server {"main" {:from nil :to (:commit/id good)}} true))))))
