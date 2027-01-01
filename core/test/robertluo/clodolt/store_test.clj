(ns robertluo.clodolt.store-test
  "Snapshots of graphs. Each run makes database clodolt_test anew."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [robertluo.clodolt.clojure.corpus :as corpus]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.rules :as rules]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.clojure.view :as view]))

(def ^:private test-db "clodolt_test")
(def ^:dynamic *conn* nil)

(use-fixtures :once
  (fn [run]
    (db/drop! test-db)
    (binding [*conn* (ops/open test-db)] (run))))

(defn- empty-snapshot [] (:snapshot (ops/commit *conn* (get (ops/heads *conn*) "main"))))

(defn- stored
  "What `(hold value)`, [state id], holds, written to `conn`: its id there."
  [conn dbname hold]
  (db/with-lock dbname #(let [[s id] (hold (ops/value conn))] (store/write-held! conn s id))))

(defn- save!
  "The snapshot of `g`, made from `base` (one with no code by default)."
  ([g] (save! (empty-snapshot) g))
  ([base g] (stored *conn* test-db #(store/hold % base g))))

(defn- load-graph
  "The graph in snapshot `id`, read from the database, not from memory."
  [id]
  (reset! @#'store/cache {})
  (store/graph-of *conn* id))

(defn- graph-of [& path-texts]
  (graph/build (map (fn [[p t]] {:path p :text t}) (partition 2 path-texts))))

(defn- var-named [g nm] (some (fn [[id v]] (when (= nm (:name v)) id)) (:vars g)))

(deftest corpus-roundtrip
  (let [g @corpus/graph
        id (save! g)
        g2 (load-graph id)]
    (doseq [k [:namespaces :vars :requires :files :units]]
      (is (= (k g) (k g2)) (str k " survive graph -> Datahike -> graph, ids included")))
    (is (= id (save! id g2)) "the same graph is the same snapshot")
    (testing "sent to another machine"
      (let [other (do (db/drop! "clodolt_test_other") (ops/open "clodolt_test_other"))
            root (:snapshot (ops/commit other (get (ops/heads other) "main")))
            pack (store/pack *conn* (empty-snapshot) id)
            there (stored other "clodolt_test_other" #(store/unpacked % root pack (store/code-id *conn* id)))]
        (is (= (store/code-id *conn* id) (store/code-id other there)))
        (is (= g2 (store/graph-of other there)))))
    (testing "the view printed from the stored graph"
      (doseq [file (keys (:files g))]
        (is (= (view/render g file) (view/render g2 file)))))))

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

(deftest what-a-snapshot-holds
  (let [g (assoc (apply graph-of two-files) :assets {"bin/run" {:path "bin/run" :content (byte-array (range -128 128)) :executable? true}})
        id (save! g)
        loaded (load-graph id)
        units (:units loaded), ids (conj (keys units) (random-uuid))]
    (is (= (range -128 128) (seq (get-in loaded [:assets "bin/run" :content]))))
    (is (= id (save! id loaded)) "unchanged, it is the same")
    (is (= units (store/units-of *conn* id ids)) "from the graph at hand")
    (reset! @#'store/cache {})
    (is (= units (store/units-of *conn* id ids)) "from the database")
    (is (= things/no-code (store/code-id *conn* (save! id {})) (store/code-id *conn* (empty-snapshot))))
    (is (thrown? clojure.lang.ExceptionInfo (save! id (update g :vars dissoc (var-named g "f")))))))

(deftest rules-are-asked
  (let [g (graph-of "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn- inner [x] x)\n\n(defn open [] (inner 1))\n"
                    "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"
                    "src/b/app.clj" "(ns b.app\n  (:require [a.core :as c] [a.util :as u]))\n\n(defn main [] (c/run (u/helper 1)))\n"
                    "test/a/t.clj" "(ns a.t (:require [a.core :as c] [clojure.test :refer [deftest]]))\n(deftest works (c/run 1))\n")
        ask (store/asking (store/memory-db g))
        name-of (fn [{u :unit/id v :var/id n :ns/id}]
                  (cond u (some #(when (= u (:unit %)) (:name %)) (vals (:vars g))) v (get-in g [:vars v :name]) :else (get-in g [:namespaces n :name])))]
    (doseq [[names where] '{["inner"] [(private ?var)]
                            ["open"] [(uses ?unit ?v) (private ?v)]
                            ["b.app"] [(in-ns ?v ?ns) (named ?v "main")]
                            ["helper" "run"] [(or (named ?var "run") (named ?var "helper")) (not (macro ?var)) (not (external ?var))]
                            ["a.util"] [(requires ?a ?ns) (named ?a ?n) [(= ?n "a.core")]]
                            ["helper"] [(defines ?unit ?v) (named ?v ?n) [(contains? #{"helper"} ?n)]]
                            ["works"] [(test ?unit) (uses ?unit ?v) (named ?v "run")]
                            ["open" "works"] [(or-join [?unit] (and (uses ?unit ?v) (private ?v)) (and (test ?unit) (defines ?unit ?w)))]
                            ["main"] [(uses-ns ?unit ?n) (under ?unit "src/b/") (under ?n "src/a/") (not [?n :ns/name "a.core"])]
                            ["main" "run"] [(uses ?unit ?v) (named ?v "helper") (not-join [?unit] (in-ns ?unit ?n) (named ?n "a.util"))]}]
      (is (= names (distinct (sort (keep name-of (rules/found ask g where))))) (pr-str where)))))
