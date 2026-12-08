(ns robertluo.clodolt.store-test
  "Needs the Dolt server (`devenv up`). Each run recreates database clodolt_test."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [next.jdbc :as jdbc]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.view :as view]))

(def ^:private test-db "clodolt_test")
(def ^:dynamic *ds* nil)

(use-fixtures :once
  (fn [run]
    (db/recreate-database! test-db)
    (let [ds (db/datasource test-db)]
      (store/migrate! ds)
      (binding [*ds* ds] (run)))))

(defn- graph-of [& path-texts]
  (graph/build (map (fn [[p t]] {:path p :text t}) (partition 2 path-texts))))

(defn- count-rows [table]
  (-> (jdbc/execute-one! *ds* [(str "SELECT COUNT(*) AS n FROM " table)]) vals first))

(deftest corpus-roundtrip
  (let [g (graph/build (map (fn [[p t]] {:path p :text t}) (corpus/sources)))
        commit (store/save! *ds* g "corpus")
        g2 (store/load-graph *ds*)]
    (is (string? commit) "a save is a Dolt commit")
    (doseq [k [:namespaces :vars :requires :files :units]]
      (is (= (k g) (k g2)) (str k " survive graph -> Dolt -> graph, ids included")))
    (is (= (count (:units g)) (count-rows "units")))
    (is (nil? (store/save! *ds* g2 "again")) "saving the same graph changes nothing")
    (testing "the view printed from the stored graph"
      (let [[id f] (first (filter #(= "src/robertluo/clodolt/graph.clj" (:path (val %))) (:files g)))]
        (is (some? f))
        (is (= (view/render g id) (view/render g2 id)))))))

(deftest a-rename-is-one-row
  (let [g (graph-of "src/a/b.clj" "(ns a.b (:require [x.y :as z]))\n(defn f [] (z/stuff))\n(defn g [] (f))\n"
                    "src/x/y.clj" "(ns x.y)\n(defn stuff [])\n")
        _ (store/save! *ds* g "before")
        f-id (some (fn [[id v]] (when (= "f" (:name v)) id)) (:vars g))
        g2 (assoc-in g [:vars f-id :name] "f2")
        _ (store/save! *ds* g2 "rename f")
        diff (jdbc/execute! *ds* ["SELECT table_name, rows_modified, rows_added, rows_deleted
                                   FROM dolt_diff_stat('HEAD~1', 'HEAD')"])]
    (is (= [{:table_name "vars" :rows_modified 1 :rows_added 0 :rows_deleted 0}]
           (mapv #(update-keys % (comp keyword name)) diff)))
    (is (re-find #"\(defn f2 \[\]" (view/render (store/load-graph *ds*) (some (fn [[id f]] (when (= "src/a/b.clj" (:path f)) id)) (:files g)))))))

(deftest foreign-keys-guard-the-graph
  (let [g (graph-of "src/a/b.clj" "(ns a.b)\n(defn f [] 1)\n(defn g [] (f))\n")
        _ (store/save! *ds* g "ok")
        f-id (some (fn [[id v]] (when (= "f" (:name v)) id)) (:vars g))
        broken (update g :vars dissoc f-id)]
    (is (thrown? Exception (store/save! *ds* broken "dangling reference")))
    (is (= g (dissoc (store/load-graph *ds*) :assets)) "nothing was written")))

(deftest assets-are-stored-whole
  (let [bytes (byte-array (range -128 128))
        g (assoc (graph-of "src/a/b.clj" "(ns a.b)\n")
                 :assets {"bin/run" {:path "bin/run" :content bytes :executable? true}
                          "README.md" {:path "README.md" :content (.getBytes "# hi\n") :executable? false}})
        _ (store/save! *ds* g "with assets")
        loaded (:assets (store/load-graph *ds*))]
    (is (= #{"bin/run" "README.md"} (set (keys loaded))))
    (is (java.util.Arrays/equals bytes ^bytes (get-in loaded ["bin/run" :content])))
    (is (true? (get-in loaded ["bin/run" :executable?])))
    (is (nil? (store/save! *ds* (assoc g :assets loaded) "same")) "unchanged assets change nothing")))

(deftest migrating-again-changes-nothing
  (store/migrate! *ds*)
  (is (nil? (jdbc/execute-one! *ds* ["SELECT 1 FROM dolt_status LIMIT 1"]))))
