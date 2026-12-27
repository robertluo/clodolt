(ns robertluo.clodolt.diffs-test
  "What the API says a change did, and a var's or file's history. Makes anew
  databases clodolt_diffs_test and clodolt_diffs_test_registry: project t, max its admin."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.registry :as registry])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_diffs_test")

(defn- setup []
  (let [root (str (Files/createTempDirectory "clodolt-diffs" (make-array FileAttribute 0)))]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "NOTES" "notes\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/drop! dbname)
    (db/drop! (str dbname "_registry"))
    (files/import-dir (clodolt/connect {:database dbname}) root)
    (doto (registry/open {:db (str dbname "_registry")})
      (registry/create! {:name "t" :database dbname :admin "max"} "root"))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(deftest diffs
  (let [reg (setup)
        pull (fn [p] (api/pull reg (who "max") {:projects {:t p}}))
        diff #('d (pull {:diffs {{:change/id %} '?d}}))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {[nil {:change/parents [main]}] '?changes}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))]
    (testing "a change with nothing done holds no entries"
      (is (= {:diff/change x :diff/base main :diff/entries []} (diff x))))
    (testing "a rename is one var changed, both sides there"
      (pull {:vars {[{:change/id x :var/id helper} {:var/name "assist"}] '?vars}})
      (let [{:diff/keys [entries] :as d} (diff x)]
        (is (m/validate (schema/schema ::schema/diff) d))
        (is (= [[:vars :changed "helper" "assist"]]
               (for [{:diff/keys [collection status old new]} entries]
                 [collection status (:var/name old) (:var/name new)])))))
    (testing "an asset changed, compared by its bytes"
      (pull {:assets {[{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "notes\n")}] '?assets}})
      (is (not-any? #(= :assets (:diff/collection %)) (:diff/entries (diff x))) "the same bytes again are no change")
      (pull {:assets {[{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}] '?assets}})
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
        x (:change/id ('changes (pull {:changes {[nil {:change/parents [main]}] '?changes}})))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))
        util (:ns/id ('n (pull {:namespaces {{:change/id x :ns/name "a.util"} '?n}})))
        _ (pull {:vars {[{:change/id x :var/id helper} {:var/name "assist"}] '?vars}})
        _ (pull {:assets {[{:change/id x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}] '?assets}})
        y (:change/id ('changes (pull {:changes {[nil {:change/parents [x]}] '?changes}})))
        _ (pull {:vars {[{:change/id y :var/id helper} {:var/name "aid"}] '?vars}})]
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
