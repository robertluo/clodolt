(ns robertluo.clodolt.subscriptions-test
  "Subscriptions over HTTP with the JVM client. Makes anew databases clodolt_subs_test and
  clodolt_subs_test_registry: project t, max a member."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.server :as server]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.sync.connection :as conn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_subs_test")

(defn- import-dir [dbname root]
  (let [conn (clodolt/connect {:database dbname})]
    (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- setup []
  (let [root (str (Files/createTempDirectory "clodolt-subs" (make-array FileAttribute 0)))]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "NOTES" "notes\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/drop! dbname)
    (db/drop! (str dbname "_registry"))
    (import-dir dbname root)
    (let [server (clodolt/connect {:registry (str dbname "_registry") :user (who "root") :founder? true})]
      (clodolt/transact server [[:registry nil {:project/name "t" :project/database dbname :project/admin "max"}]])
      server)))

(defn- eventually
  "Waits until `(f)` is truthy, at most 10 s; answers it."
  [f]
  (loop [i 0]
    (or (f) (when (< i 200) (Thread/sleep 50) (recur (inc i))))))

(defn- answer [op]
  (let [p (promise)]
    (op #(deliver p %))
    (deref p 10000 {:error {:type :timeout}})))

(defn- client [url]
  (remote-sync/connect (sse/transport url) {:handlers wire/handlers :retry-ms [100 1000]}))

(defn- result [c id] (:result (conn/view c id)))

(deftest subscribing-over-http
  (let [server (setup)
        as-max (clodolt/connect {:registry (str dbname "_registry") :user (who "max")})
        pull (fn [p] (clodolt/pull as-max {:projects {:t p}}))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {[nil {:change/parents [main] :change/description "x"}] '?changes}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))
        srv (server/start! server {:port 0 :identity-of #(some->> (:query-string %) (re-find #"user=([^&]+)") second who)})
        url #(str "http://127.0.0.1:" (server/port srv) "/sync?user=" %)
        c (client (url "max"))
        zed (client (url "zed"))]
    (try
      (testing "a subscription answers what a pull would"
        (is (:result (answer #(conn/subscribe! c :branches '{:projects {:t {:branches ?bs}}} (fn [_]) %))))
        (is (= #{"main"} (set (map :branch/name ('bs (result c :branches))))))
        (is (:result (answer #(conn/subscribe! zed :all '{:projects ?ps} (fn [_]) %))))
        (is (= {} ('ps (result zed :all))) "who holds no role sees no project")
        (is (:result (answer #(conn/subscribe! c :project '{:projects {:t {:project ?ps}}} (fn [_]) %))))
        (is (= ["t"] (map :project/name ('ps (result c :project)))) "the project too: plain data, as a pull answers"))
      (testing "an operation pushes what it changed"
        (pull {:branches {[nil {:branch/name "feature" :branch/change x}] '?branches}})
        (is (eventually #(= #{"main" "feature"} (set (map :branch/name ('bs (result c :branches))))))))
      (testing "code, by the full change id, follows writes"
        (is (:result (answer #(conn/subscribe! c :vars {:projects {:t {:vars {{:change/id x :var/id helper} '?v}}}} (fn [_]) %))))
        (is (= "helper" (:var/name ('v (result c :vars)))))
        (pull {:vars {[{:change/id x :var/id helper} {:var/name "assist"}] '?vars}})
        (is (eventually #(= "assist" (:var/name ('v (result c :vars)))))))
      (finally
        (server/stop! srv)))))
