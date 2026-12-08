(ns robertluo.clodolt.subscriptions-test
  "Subscriptions over HTTP with the JVM client, and diffs. Needs the Dolt
  server (`devenv up`); recreates databases clodolt_subs_test and
  clodolt_subs_test_registry: project t, max a member."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.server :as server]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.pullable.remote.sync :as remote-sync]
            [sg.flybot.pullable.remote.sync.sse :as sse]
            [sg.flybot.pullable.sync.connection :as conn])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_subs_test")

(defn- setup []
  (let [root (str (Files/createTempDirectory "clodolt-subs" (make-array FileAttribute 0)))]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "NOTES" "notes\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/recreate-database! dbname)
    (db/recreate-database! (str dbname "_registry"))
    (clodolt/import! (clodolt/repo {:db dbname}) root)
    (doto (registry/open {:db (str dbname "_registry")})
      (registry/create! {:name "t" :database dbname :admin "max"} "root"))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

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
  (let [reg (setup)
        pull (fn [p] (api/pull reg (who "max") {:projects {:t p}}))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {nil {:change/parents [main] :change/description "x"}}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))
        srv (server/start! reg {:port 0 :identity-of #(some->> (:query-string %) (re-find #"user=([^&]+)") second who)})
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
        (pull {:branches {nil {:branch/name "feature" :branch/change x}}})
        (is (eventually #(= #{"main" "feature"} (set (map :branch/name ('bs (result c :branches))))))))
      (testing "code, by the full change id, follows writes"
        (is (:result (answer #(conn/subscribe! c :vars {:projects {:t {:vars {{:change/id x :var/id helper} '?v}}}} (fn [_]) %))))
        (is (= "helper" (:var/name ('v (result c :vars)))))
        (pull {:vars {{:change/id x :var/id helper} {:var/name "assist"}}})
        (is (eventually #(= "assist" (:var/name ('v (result c :vars)))))))
      (finally
        (server/stop! srv)))))

(deftest diffs
  (let [reg (setup)
        pull (fn [p] (api/pull reg (who "max") {:projects {:t p}}))
        diff #('d (pull {:diffs {{:change/id %} '?d}}))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {nil {:change/parents [main]}}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))]
    (testing "a change with nothing done holds no entries"
      (is (= {:diff/change x :diff/base main :diff/entries []} (diff x))))
    (testing "a rename is one var changed, both sides there"
      (pull {:vars {{:change/id x :var/id helper} {:var/name "assist"}}})
      (let [{:diff/keys [entries] :as d} (diff x)]
        (is (m/validate (schema/schema ::schema/diff) d))
        (is (= [[:vars :changed "helper" "assist"]]
               (for [{:diff/keys [collection status old new]} entries]
                 [collection status (:var/name old) (:var/name new)])))))
    (testing "an asset changed, compared by its bytes"
      (pull {:assets {{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "notes\n")}}})
      (is (not-any? #(= :assets (:diff/collection %)) (:diff/entries (diff x))) "the same bytes again are no change")
      (pull {:assets {{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}}})
      (is (= [:changed] (keep #(when (= :assets (:diff/collection %)) (:diff/status %)) (:diff/entries (diff x))))))
    (testing "the import adds everything"
      (let [{:diff/keys [entries]} (diff main)]
        (is (seq entries))
        (is (every? #(= :added (:diff/status %)) entries))
        (is (some #(= "a.util" (:ns/name (:diff/new %))) entries))))))

(deftest histories
  (let [reg (setup)
        pull (fn [p] (api/pull reg (who "max") {:projects {:t p}}))
        history (fn [q] ('h (pull {:history {q '?h}})))
        steps (fn [h] (for [{:history/keys [change entries]} h]
                        [change (vec (for [{:diff/keys [collection status]} entries] [collection status]))]))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {nil {:change/parents [main]}}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))
        util (:ns/id ('n (pull {:namespaces {{:change/id x :ns/name "a.util"} '?n}})))
        _ (pull {:vars {{:change/id x :var/id helper} {:var/name "assist"}}})
        _ (pull {:assets {{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}}})
        y (:change/id ('changes (pull {:changes {nil {:change/parents [x]}}})))
        _ (pull {:vars {{:change/id y :var/id helper} {:var/name "aid"}}})]
    (testing "a var: each change that touched it, newest first, its entries only"
      (let [h (history {:change/id y :var/id helper})]
        (is (m/validate (schema/schema ::schema/diff) {:diff/change y :diff/base x :diff/entries (vec (mapcat :history/entries h))}))
        (is (= [[y [[:vars :changed]]] [x [[:vars :changed]]] [main [[:vars :added] [:definitions :added]]]] (steps h)))
        (is (= ["assist" "aid"] ((juxt (comp :var/name :diff/old) (comp :var/name :diff/new)) (first (:history/entries (first h)))))
            "both sides there")))
    (testing "seen from an earlier change, what came after is not its history"
      (is (= [x main] (map first (steps (history {:change/id x :var/id helper}))))))
    (testing "another file"
      (is (= [[x [[:assets :changed]]] [main [[:assets :added]]]] (steps (history {:change/id y :asset/path "NOTES"}))))
      (is (= [] (history {:change/id y :asset/path "nothing"}))))
    (testing "a namespace: its vars, its units and its file"
      (let [h (steps (history {:change/id y :ns/id util}))]
        (is (= [y x main] (map first h)))
        (is (every? #{:namespaces :files :vars :definitions} (map first (mapcat second (filter #(= main (first %)) h)))))))))
