(ns robertluo.clodolt.remote-test
  "That projects are connected: brought and sent between databases. Makes
  anew databases clodolt_exchange_test (the one elsewhere, asked in process;
  over HTTP: the server component's tests), and _a and _b."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]

            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.remote :as remote])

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

(deftest projects-are-connected
  ;; what one is to bring the other is tested in `exchange-test`
  (let [server (setup)
        there (elsewhere server)
        a (clodolt/connect {:database a-db})
        before (clodolt/db a)
        effects (clodolt/incoming before (clodolt/db there))]
    (testing "tried, nothing is written"
      (let [db (:db-after (clodolt/with before effects))]
        (is (= #{"helper" "run"} (names db "main")))
        (is (= {"origin" {:url "http://in.process/api" :project dbname}} (clodolt/remotes db)))
        (is (false? (:trusted? (clodolt/settings db))))
        (is (empty? (clodolt/remotes (clodolt/db a))))
        (is (nil? (ops/commit (:conn a) ((heads server) "main"))))))
    (testing "brought"
      (let [{:keys [operation db-after]} (clodolt/transact a effects)]
        (is (= [:fetch "Fetch from origin"] ((juxt :op/kind :op/description) operation)))
        (is (= ((heads server) "main") ((heads db-after) "main") ((heads db-after) "main@origin")))
        (is (= (clodolt/graph server "main") (clodolt/graph db-after "main")))))
    (testing "sent"
      (rename a "main" "helper" "assist")
      (is (= 1 (:commits (send-to there a {}))))
      (is (= #{"assist" "run"} (names server "main")))
      (is (= ((heads server) "main") ((heads a) "main@origin")) "noted here"))
    (testing "cut short, what came is here"
      (run! (fn [[x y]] (rename server "main" x y)) (partition 2 1 ["assist" "h0" "h1" "h2"]))
      (let [effects (vec (:tx-data (clodolt/incoming (clodolt/db a) (clodolt/db there))))
            was (heads a)]
        (is (= [:invalid-mutation 2] ((juxt :type :index) (refusal #(clodolt/transact a (assoc-in effects [2 2 :commit/description] "other"))))))
        (is (= was (heads a)) "no branch moved")
        (is (= 1 (:commits (first (bring a there)))))
        (is (= (clodolt/graph server "main") (clodolt/graph a "main")))))
    (testing "between projects here"
      (let [b (cloned b-db server)]
        (is (= (clodolt/graph server "main") (clodolt/graph b "main")))
        (is (empty? (clodolt/remotes (clodolt/db b))))))
    (testing "a project elsewhere is asked by its connection, and takes one effect"
      (is (= 1 (count ('cs (clodolt/pull there '{:changes {{:branch/name "main"} ?c} :branches ?cs})))))
      (is (= #{:forbidden} (set (map #(:type (refusal %)) [#(clodolt/pull (clodolt/db there) '{:changes ?cs}) #(clodolt/with there [])
                                                           #(clodolt/transact (clodolt/db there) [])]))))
      (is (= "topic" (:branch/name ('b (do (clodolt/transact there [[:branches nil {:branch/name "topic" :branch/change (:change (ops/commit (:conn a) ((heads a) "main")))}]])
                                           (clodolt/pull there '{:branches {{:branch/name "topic"} ?b}})))))))))

(deftest received-commits-are-checked
  (let [server (setup)
        a (cloned a-db (elsewhere server))
        _ (rename a "main" "helper" "assist")
        good (history/packed a (ops/commit (:conn a) ((heads a) "main")))
        other (history/packed a (ops/commit (:conn a) ((heads a) "main@origin")))
        refused? (fn [c] (try (api/receive! server c) false (catch ExceptionInfo _ true)))]
    (is (refused? (assoc good :commit/pack (:commit/pack other))))
    (is (nil? (ops/commit (:conn server) (:commit/id good))) "and none of it is kept")
    (is (true? (api/receive! server good)))
    (is (false? (api/receive! server good)) "twice is once")))

(deftest how-it-is-reached
  (is (= [:asked "http://h/api" {:headers {"a" "b"}} {:projects {"p" 1}}]
         ((:pull (remote/connection-to {:url "http://h" :headers {"a" "b"} :reach (fn [url opts] (fn [pattern] [:asked url opts pattern]))})) {:projects {"p" 1}})))
  (is (thrown-with-msg? ExceptionInfo #"No way to reach" (clodolt/connect {:url "http://h" :project "p"}))
      "core alone knows no HTTP"))
