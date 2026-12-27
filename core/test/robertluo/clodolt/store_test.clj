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

(deftest what-code-is-does-not-depend-on-how-it-was-made
  (let [g (assoc (apply graph-of two-files) :assets {"a.txt" {:path "a.txt" :content (.getBytes "a") :executable? false}})
        named (fn [nm] (assoc-in g [:vars (var-named g "f") :name] nm))
        code #(store/code-id *conn* %)
        direct (save! (named "f3"))
        steps (reduce save! (empty-snapshot) [(dissoc g :assets) (named "f2") (named "f3")])]
    (is (not= direct steps) "two snapshots")
    (is (= (code direct) (code steps)) "of one code")
    (is (not= (code direct) (code (save! direct g))))
    (is (= store/no-code (code (save! direct {})) (code (empty-snapshot))) "nothing left is nothing")))

(deftest packs-are-not-trusted
  (let [g (apply graph-of two-files)
        id (save! g)
        code (store/code-id *conn* id)
        pack (store/pack *conn* (empty-snapshot) id)
        unpack (fn [bytes code] (stored *conn* test-db #(store/unpacked % (empty-snapshot) bytes code)))]
    (is (= code (store/code-id *conn* (unpack pack code))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not what its commit says" (unpack pack store/no-code)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Not a pack" (unpack (.getBytes "x") code)))))

(deftest paths-stay-inside-a-project
  (doseq [path ["../x" "/etc/x" "a/../../x" ".git/hooks/pre-commit" "a/.GIT/config" ".clodolt/x" "a//b" "C:\\x" "a\\..\\b"]]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Not a path in a project"
                          (save! {:assets {path {:path path :content (.getBytes "x") :executable? false}}}))
        path))
  (is (uuid? (save! {:assets {".github/a..b" {:path ".github/a..b" :content (.getBytes "x") :executable? false}}}))))
