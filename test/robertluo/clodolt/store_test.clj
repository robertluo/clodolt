(ns robertluo.clodolt.store-test
  "Snapshots of graphs. Each run makes database clodolt_test anew."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.view :as view]))

(def ^:private test-db "clodolt_test")
(def ^:dynamic *conn* nil)

(use-fixtures :once
  (fn [run]
    (db/drop! test-db)
    (binding [*conn* (ops/open test-db)] (run))))

(defn- empty-snapshot [] (:snapshot (ops/commit *conn* (get (ops/heads *conn*) "main"))))

(defn- save!
  "The snapshot of `g`, made from `base` (one with no code by default)."
  ([g] (save! (empty-snapshot) g))
  ([base g] (db/with-lock test-db #(store/snapshot! *conn* base g))))

(defn- load-graph
  "The graph in snapshot `id`, read from the database, not from memory."
  [id]
  (reset! @#'store/cache {})
  (store/graph-of *conn* id))

(defn- graph-of [& path-texts]
  (graph/build (map (fn [[p t]] {:path p :text t}) (partition 2 path-texts))))

(defn- var-named [g nm] (some (fn [[id v]] (when (= nm (:name v)) id)) (:vars g)))

(deftest corpus-roundtrip
  (let [g (graph/build (map (fn [[p t]] {:path p :text t}) (corpus/sources)))
        id (save! g)
        g2 (load-graph id)]
    (doseq [k [:namespaces :vars :requires :files :units]]
      (is (= (k g) (k g2)) (str k " survive graph -> Datahike -> graph, ids included")))
    (is (= id (save! id g2)) "the same graph is the same snapshot")
    (testing "the view printed from the stored graph"
      (let [[id f] (first (filter #(= "src/robertluo/clodolt/graph.clj" (:path (val %))) (:files g)))]
        (is (some? f))
        (is (= (view/render g id) (view/render g2 id)))))))

(def ^:private two-files
  ["src/a/b.clj" "(ns a.b (:require [x.y :as z]))\n(defn f [] (z/stuff))\n(defn g [] (f))\n"
   "src/x/y.clj" "(ns x.y)\n(defn stuff [])\n"])

(deftest a-rename-is-one-datom
  (let [g (apply graph-of two-files)
        before (save! g)
        after (save! before (assoc-in g [:vars (var-named g "f") :name] "f2"))]
    (is (= {:var/name {:added 1 :removed 1}} (store/changes *conn* before after)))
    (is (= g (dissoc (load-graph before) :assets)) "the snapshot it was made from is as it was")
    (is (re-find #"\(defn f2 \[\]" (let [g (load-graph after)]
                                     (view/render g (some (fn [[id f]] (when (= "src/a/b.clj" (:path f)) id)) (:files g))))))))

(deftest code-is-queried
  (let [g (apply graph-of two-files)
        before (save! g)
        after (save! before (assoc-in g [:vars (var-named g "f") :name] "f2"))
        [old new] (map #(store/snapshot-db *conn* %) [before after])]
    (is (= #{["a.b" "f"]}
           (d/q '[:find ?ns ?name :where [?v :var/name "stuff"] [?u :unit/uses ?v] [?u :unit/var ?w]
                  [?w :var/name ?name] [?w :var/ns ?n] [?n :ns/name ?ns]] old))
        "who uses a var")
    (is (= #{["f" "f2"]}
           (d/q '[:find ?a ?b :in $old $new :where [$old ?v :var/name ?a] [$new ?v :var/name ?b] [(not= ?a ?b)]] old new))
        "across two versions of the code")))

(deftest edges-guard-the-graph
  (let [g (graph-of "src/a/b.clj" "(ns a.b)\n(defn f [] 1)\n(defn g [] (f))\n")
        ok (save! g)
        [f g-id] (map #(var-named g %) ["f" "g"])
        refused #(is (thrown-with-msg? clojure.lang.ExceptionInfo %1 (save! ok %2)))]
    (refused #"Dangling reference" (update g :vars dissoc f))
    (refused #"Dangling reference" (update g :units dissoc (get-in g [:vars f :unit])))
    (refused #"Dangling reference" (-> g (update :vars dissoc f) (update :units dissoc (get-in g [:vars f :unit]))
                                       (update :files update-vals (fn [x] (update x :units (partial filterv #(not= % (get-in g [:vars f :unit]))))))))
    (refused #"are named" (assoc-in g [:vars g-id :name] "f"))
    (is (= g (dissoc (load-graph ok) :assets)) "nothing was written")))

(deftest assets-are-stored-whole
  (let [bytes (byte-array (range -128 128))
        g (assoc (graph-of "src/a/b.clj" "(ns a.b)\n")
                 :assets {"bin/run" {:path "bin/run" :content bytes :executable? true}
                          "README.md" {:path "README.md" :content (.getBytes "# hi\n") :executable? false}})
        id (save! g)
        loaded (:assets (load-graph id))]
    (is (= #{"bin/run" "README.md"} (set (keys loaded))))
    (is (java.util.Arrays/equals bytes ^bytes (get-in loaded ["bin/run" :content])))
    (is (true? (get-in loaded ["bin/run" :executable?])))
    (is (= id (save! id (assoc g :assets loaded))) "unchanged assets change nothing")
    (is (= {:asset/path {:added 0 :removed 1} :asset/content {:added 0 :removed 1} :asset/executable? {:added 0 :removed 1}}
           (store/changes *conn* id (save! id (assoc g :assets (dissoc loaded "README.md"))))))))
