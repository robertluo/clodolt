(ns robertluo.clodolt.exchange-test
  "`incoming` and `outgoing`, and transacting them, between projects. Makes
  anew databases clodolt_exchange_test (the one elsewhere, asked in process;
  over HTTP: the server component's tests), and _a and _b."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_exchange_test")
(def ^:private a-db (str dbname "_a"))
(def ^:private b-db (str dbname "_b"))

(defn- refusal [f] (try (f) nil (catch ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))
(defn- heads [x] (ops/heads (:conn x)))
(defn- names [db rev] (set (map :name (remove :external? (vals (:vars (clodolt/graph db rev)))))))

(defn- setup
  "The project elsewhere."
  []
  (run! db/drop! [dbname a-db b-db])
  (let [root (str (Files/createTempDirectory "clodolt-exchange" (make-array FileAttribute 0)))
        _ (spit (str root "/core.clj") "(ns core)\n\n(defn helper [x] (inc x))\n\n(defn run [x] (helper x))\n")
        conn (clodolt/connect {:database dbname})]
    (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))
    conn))

(defn- elsewhere
  "Connected to as over HTTP, `pull` in its place."
  ([server] (elsewhere server (api/local server)))
  ([_ pull] (clodolt/connect {:url "http://in.process" :project dbname :pull pull})))

(defn- bring [conn there] (let [e (clodolt/incoming (clodolt/db conn) (clodolt/db there))] [(:report e) (clodolt/transact conn e)]))
(defn- send-to
  "Both ways, as a program does it."
  [there conn opts]
  (let [e (clodolt/outgoing (clodolt/db conn) (clodolt/db there) opts)
        r (clodolt/transact there e)]
    (clodolt/transact conn (clodolt/incoming (clodolt/db conn) (:db-after r)))
    (:report e)))
(defn- cloned [dbname there] (let [conn (clodolt/connect {:database dbname})] (bring conn there) conn))

(defn- rename
  "Renames var `from` on `branch`. Answers the change."
  [conn branch from to]
  (let [db (clodolt/db conn)
        id (some (fn [[id v]] (when (= from (:name v)) id)) (:vars (clodolt/graph db branch)))]
    (get-in (clodolt/transact conn [[:changes nil {:change/id :c :change/parents [branch] :change/description (str from " -> " to)}]
                                    [:vars {:change/id :c :var/id id} {:var/name to}]
                                    [:branches {:branch/name branch} {:branch/change :c}]])
            [:tempids :c])))

(deftest a-new-project-made-a-clone
  (let [server (setup)
        there (elsewhere server)
        a (clodolt/connect {:database a-db})
        before (clodolt/db a)
        {:keys [report] :as effects} (clodolt/incoming before (clodolt/db there))]
    (is (= {:commits 1 :branches [{:branch "main" :commit ((heads server) "main") :local :moved}]} report))
    (testing "tried first"
      (let [db (:db-after (clodolt/with before effects))]
        (is (= #{"helper" "run"} (names db "main")))
        (is (= {"origin" {:url "http://in.process/api" :project dbname}} (clodolt/remotes db)))
        (is (empty? (clodolt/remotes (clodolt/db a))))
        (is (nil? (ops/commit (:conn a) ((heads server) "main"))) "nothing is written")))
    (let [{:keys [operation db-after]} (clodolt/transact a effects)]
      (is (= [:fetch "Fetch from origin"] ((juxt :op/kind :op/description) operation)))
      (is (= ((heads server) "main") ((heads db-after) "main") ((heads db-after) "main@origin")))
      (is (= (clodolt/graph server "main") (clodolt/graph db-after "main")))
      (is (= [] (:tx-data (clodolt/incoming db-after (clodolt/db there)))) "nothing is new")
      (is (= [] (:tx-data (clodolt/outgoing db-after (clodolt/db there)))))
      (is (nil? (:operation (clodolt/transact a effects))) "twice is once")
      (testing "the name is one project's"
        (let [other (clodolt/connect {:url "http://in.process" :project "other" :pull (fn [_] {'bs []})})]
          (is (= :conflict (:type (refusal #(clodolt/incoming db-after (clodolt/db other)))))))))))

(deftest both-sides-go-on
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)
        b (cloned b-db there)
        local (fn [[report _]] (:local (first (:branches report))))]
    (rename a "main" "helper" "assist")
    (is (= :ahead (local (bring a there))))
    (let [old (clodolt/db there)
          was (heads server)]
      (is (= {:commits 1 :branches [{:branch "main" :from (was "main") :to ((heads a) "main")}]} (send-to there a {})))
      (is (= ((heads server) "main") ((heads a) "main@origin")) "noted here")
      (rename b "main" "run" "go")
      (testing "sent from what was: refused there, moving nothing"
        (let [now (heads server)]
          (is (re-find #"has moved" (:message (refusal #(clodolt/transact there (clodolt/outgoing (clodolt/db b) old))))))
          (is (= now (heads server))))))
    (testing "what the other has is not lost"
      (is (= :conflict (:type (refusal #(clodolt/outgoing (clodolt/db b) (clodolt/db there))))))
      (is (= :diverged (local (bring b there))))
      (is (= :conflict (:type (refusal #(clodolt/outgoing (clodolt/db b) (clodolt/db there)))))))
    (testing "merged, it goes"
      (clodolt/transact b [[:changes nil {:change/id :m :change/parents ["main" "main@origin"]}]
                           [:branches {:branch/name "main"} {:branch/change :m}]])
      (is (= 2 (:commits (send-to there b {}))) "the change and the merge")
      (is (= #{"assist" "go"} (names server "main"))))
    (testing "and the first moves along, in one operation, undone as one"
      (let [was (heads a)]
        (is (= :moved (local (bring a there))))
        (is (= ((heads server) "main") ((heads a) "main") ((heads b) "main")))
        (clodolt/transact a [[:operations nil {:op/kind :undo}]])
        (is (= was (heads a)))))))

(deftest open-conflicts-stay-here
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)]
    (rename server "main" "helper" "assist")
    (rename a "main" "helper" "aid")
    (bring a there)
    (clodolt/transact a [[:changes nil {:change/id :m :change/parents ["main" "main@origin"]}]
                         [:branches {:branch/name "main"} {:branch/change :m}]])
    (is (re-find #"open conflicts" (:message (refusal #(clodolt/outgoing (clodolt/db a) (clodolt/db there))))))))

(deftest branches-of-ones-own
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)
        topic (get-in (clodolt/transact a [[:changes nil {:change/id :t :change/parents ["main"]}]
                                           [:branches nil {:branch/name "topic" :branch/change :t}]]) [:tempids :t])]
    (is (= ["topic"] (map :branch (:branches (send-to there a {:branches ["topic"]})))))
    (testing "what others have is not rewritten"
      (is (refusal #(clodolt/transact a [[:changes {:change/id topic} {:change/description "after"}]]))))
    (testing "rewritten there with nothing added here, it moves along; deleted there, it is no longer seen"
      (clodolt/transact server [[:changes {:change/id topic} {:change/description "there"}]])
      (is (= :moved (:local (second (:branches (first (bring a there)))))))
      (is (= ((heads server) "topic") ((heads a) "topic")))
      (clodolt/transact server [[:branches {:branch/name "topic"} nil]])
      (bring a there)
      (is (nil? ((heads a) "topic@origin")))
      (is (some? ((heads a) "topic"))))))

(deftest read-while-it-goes-on
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)
        _ (rename server "main" "helper" "assist")
        value (clodolt/db there)
        at ((heads server) "main")]
    (rename server "main" "run" "go")
    (testing "a value elsewhere is where it was"
      (let [{:keys [report] :as e} (clodolt/incoming (clodolt/db a) value)]
        (is (= 1 (:commits report)))
        (is (= at ((heads (:db-after (clodolt/transact a e))) "main")))))
    (testing "effects worked out before something was done here are refused"
      (let [e (clodolt/incoming (clodolt/db a) (clodolt/db there))]
        (rename a "main" "run" "start")
        (let [was (heads a)]
          (is (= :conflict (:type (refusal #(clodolt/transact a e)))))
          (is (= was (heads a))))))))

(deftest cut-short-it-goes-on
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)
        _ (doseq [[x y] (partition 2
                                   1
                                   (cons "helper"
                                         (map #(str "h" %) (range 8))))]
            (rename server "main" x y))
        effects (:tx-data (clodolt/incoming (clodolt/db a) (clodolt/db there)))
        broken (assoc-in (vec effects) [5 2 :commit/description] "something else")
        was (heads a)
        r (refusal #(clodolt/transact a broken))]
    (is (= [:invalid-mutation 5] ((juxt :type :index) r)) "a commit is what its id says, or refused")
    (is (= was (heads a)) "no branch moved")
    (is (= 3
           (:commits (:report (clodolt/incoming (clodolt/db a)
                                                (clodolt/db there))))
           (:commits (first (bring a there))))
        "those that came are here")
    (is (= (clodolt/graph server "main") (clodolt/graph a "main")))))

(deftest between-projects-here
  (let [server (setup)
        a (cloned a-db server)]
    (is (= (clodolt/graph server "main") (clodolt/graph a "main")))
    (is (empty? (clodolt/remotes (clodolt/db a))) "it has no URL to keep")
    (rename a "main" "helper" "assist")
    (is (= 1 (:commits (send-to server a {}))))
    (is (= (heads server) (select-keys (heads a) ["main"])))))

(deftest what-it-takes
  (let [server (setup)
        there (elsewhere server)
        a (cloned a-db there)
        db (clodolt/db a)
        main ((heads a) "main")
        fetched (fn [m] (:type (refusal #(clodolt/with db [[:operations nil (merge {:op/kind :fetch :op/remote "origin" :op/seen {"main" main}} m)]]))))]
    (testing "a project elsewhere"
      (is (= 1 (count ('cs (clodolt/pull there '{:changes {{:branch/name "main"} ?c} :branches ?cs})))) "is asked by its connection")
      (is (= :forbidden (:type (refusal #(clodolt/pull (clodolt/db there) '{:changes ?cs})))))
      (is (= :forbidden (:type (refusal #(clodolt/with there [])))))
      (is (= :forbidden (:type (refusal #(clodolt/transact (clodolt/db there) [])))))
      (is (= :invalid-mutation (:type (refusal #(clodolt/transact there [[:branches {:branch/name "x"} nil] [:branches {:branch/name "y"} nil]])))))
      (is (= "topic" (:branch/name ('b (clodolt/pull (:db-after {:db-after (do (clodolt/transact there [[:branches nil {:branch/name "topic" :branch/change (:change (ops/commit (:conn a) main))}]]) there)})
                                                     '{:branches {{:branch/name "topic"} ?b}})))) "takes any one effect"))
    (testing "a record of where a remote is"
      (is (nil? (fetched {})))
      (is (= :invalid-mutation (fetched {:op/remote "a@b"})))
      (is (= :invalid-mutation (fetched {:op/seen {"main" "0000000000000000000000000000000000000000"}})))
      (is (= :invalid-mutation (fetched {:op/moves {"main" {:from main :to "0000000000000000000000000000000000000000"}}})))
      (is (= :forbidden (fetched {:op/seen {"x@y" main}}))))
    (testing "remotes are no place for credentials"
      (let [set-to #(refusal (fn [] (clodolt/with db [[:project {:project/name a-db} {:project/remotes {"origin" {:url % :project "p"}}}]])))]
        (is (nil? (set-to "https://example.com")))
        (is (re-find #"Credentials" (:message (set-to "https://me:pw@example.com"))))
        (is (= :invalid-mutation (:type (set-to "file:///x"))))))))

(deftest received-commits-are-checked
  (let [server (setup)
        a (cloned a-db (elsewhere server))
        _ (rename a "main" "helper" "assist")
        good (exchange/packed a (ops/commit (:conn a) ((heads a) "main")))
        other (exchange/packed a (ops/commit (:conn a) ((heads a) "main@origin")))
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
                            (history/push! server {"main" {:from nil :to (:commit/id good)}} true))))))
