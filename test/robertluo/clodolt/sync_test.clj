(ns robertluo.clodolt.sync-test
  "Editing through the file view: export, edit, sync. Needs the Dolt server
  (`devenv up`); each test recreates database clodolt_sync_test."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private files
  {"deps.edn" "{:paths [\"src\"]}\n"
   ".gitignore" ".cpcache/\n"
   ".config/tool.edn" "{:a 1}\n"
   "src/a/util.clj" "(ns a.util)

(defn helper
  \"Helps. See [[helper]].\"
  [x]
  (inc x))

(defn other [x] (helper x))
"
   "src/a/core.clj" "(ns a.core
  (:require [a.util :as u]))

(defn run [x] (u/helper x))

(defn twice [x] (u/helper (u/helper x)))
"})

(def ^:private dbname "clodolt_sync_test")

(defn- temp-dir [prefix]
  (str (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- new-view [] (str (io/file (temp-dir "clodolt-view") "view")))

(defn- setup
  "A fresh database holding the project on main, and a view exported from it."
  ([] (setup files {}))
  ([files opts]
   (let [root (temp-dir "clodolt-project")
         view (new-view)]
     (doseq [[path text] files]
       (io/make-parents (io/file root path))
       (spit (io/file root path) text))
     (db/recreate-database! dbname)
     (let [repo (clodolt/repo {:db dbname})]
       (clodolt/import! repo root opts)
       (clodolt/export! repo "main" view)
       {:repo repo :ds (:ds repo) :view view}))))

(defn- at
  "A datasource on commit `c`, or the commit of `r` (an answer with :commit)."
  [c]
  (db/datasource (str dbname "/" (if (map? c) (:commit c) c))))

(defn- edit! [view path f] (let [file (io/file view path)] (spit file (f (slurp file)))))

(defn- q [ds sql-params] (jdbc/execute! ds sql-params {:builder-fn rs/as-unqualified-lower-maps}))

(defn- parents-of [ds c]
  (mapv :parent_hash (q ds ["SELECT parent_hash FROM dolt_commit_ancestors WHERE commit_hash = ? ORDER BY parent_index" c])))

(defn- diff-stat
  "What commit `c` changed from its first parent, by table."
  [ds c]
  (into {} (map (fn [r] [(:table_name r) (select-keys r [:rows_modified :rows_added :rows_deleted])]))
        (q ds ["SELECT * FROM dolt_diff_stat(?, ?)" (first (parents-of ds c)) c])))

(defn- var-ids [ds]
  (into {} (map (juxt :name :var_id)) (q ds ["SELECT name, var_id FROM vars WHERE NOT external"])))

(deftest nothing-to-sync
  (let [{:keys [repo view]} (setup)]
    (is (nil? (:commit (clodolt/sync! repo view))) "an unedited view changes nothing, hidden files included")
    (spit (io/file view ".scratch") "x")
    (is (nil? (:commit (clodolt/sync! repo view))) "a new hidden file is not taken")
    (edit! view "src/a/util.clj" #(str/replace % "\n\n" "\n\n\n   "))
    (is (nil? (:commit (clodolt/sync! repo view))) "layout is not a change")))

(deftest an-edited-body
  (let [{:keys [repo ds view]} (setup)
        before (var-ids ds)]
    (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
    (let [{:keys [commit units] :as r} (clodolt/sync! repo view)]
      (is (string? commit))
      (is (= {:kept 6 :changed 1 :added 0 :removed 0 :re-resolved 0} units) "deps.edn is a unit too")
      (is (= before (var-ids (at r))) "ids stay")
      (is (= {:rows_modified 0 :rows_added 1 :rows_deleted 1} (get (diff-stat ds commit) "vars"))
          "clojure.core/+ is used now, clojure.core/inc no longer")
      (is (= #{"nodes" "vars"} (set (keys (diff-stat ds commit)))) "otherwise, only the edited unit's nodes"))))

(deftest syncing-again-amends-the-change
  (let [{:keys [repo ds view]} (setup)
        main (get (ops/heads ds) "main")]
    (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
    (let [first-sync (clodolt/sync! repo view)]
      (is (= [main] (parents-of ds (:commit first-sync))) "main is protected: a new change on top of it")
      (is (= main (get (ops/heads ds) "main")) "main stays")
      (edit! view "src/a/util.clj" #(str/replace % "(+ x 2)" "(+ x 3)"))
      (let [second-sync (clodolt/sync! repo view)]
        (is (= (:change first-sync) (:change second-sync)) "the same change, amended")
        (is (= [main] (parents-of ds (:commit second-sync))))
        (is (= [(:change first-sync)] (map :change (remove :immutable? (clodolt/log repo))))
            "one change above main: no second commit")))))

(deftest a-rename-cascades
  (let [{:keys [repo ds view]} (setup)
        before (var-ids ds)]
    ;; renamed in its defn and in one caller; the docstring link and a.core untouched
    (edit! view "src/a/util.clj" #(-> % (str/replace "(defn helper" "(defn assist")
                                      (str/replace "(helper x))" "(assist x))")))
    (let [{:keys [renamed rewritten commit] :as r} (clodolt/sync! repo view)]
      (is (= [["a.util/helper" "a.util/assist"]] renamed))
      (is (= {"vars" {:rows_modified 1 :rows_added 0 :rows_deleted 0}} (diff-stat ds commit))
          "a rename is one row")
      (is (= (get before "helper") (get (var-ids (at r)) "assist")) "the var keeps its id")
      (is (= ["src/a/core.clj" "src/a/util.clj"] rewritten) "files the rename reached are rewritten")
      (is (str/includes? (slurp (io/file view "src/a/core.clj")) "(u/assist (u/assist x))"))
      (is (str/includes? (slurp (io/file view "src/a/util.clj")) "See [[assist]]"))
      (is (nil? (:commit (clodolt/sync! repo view))) "the rewritten view is in sync"))))

(deftest a-rename-by-identical-body
  (let [{:keys [repo view]} (setup)]
    (edit! view "src/a/util.clj" #(str/replace % "(defn other" "(defn another"))
    (is (= [["a.util/other" "a.util/another"]] (:renamed (clodolt/sync! repo view))))))

(deftest deleting-a-used-var-is-refused
  (let [{:keys [repo ds view]} (setup)
        heads (ops/heads ds)]
    (edit! view "src/a/util.clj" #(str/replace % #"(?s)\(defn helper.*?\(inc x\)\)" ""))
    (let [e (try (clodolt/sync! repo view) nil (catch clojure.lang.ExceptionInfo e e))]
      (is (some? e))
      (is (re-find #"a\.util/helper" (ex-message e)))
      (is (= #{"src/a/core.clj" "src/a/util.clj"} (set (map :path (:uses (ex-data e)))))))
    (is (= heads (ops/heads ds)) "nothing was committed")))

(deftest adding-and-renaming-a-namespace
  (let [{:keys [repo ds view]} (setup)
        before (jdbc/execute-one! ds ["SELECT ns_id FROM namespaces WHERE name = 'a.util'"])]
    (edit! view "src/a/util.clj" #(-> % (str/replace "(ns a.util)" "(ns a.helpers)")
                                      (str/replace "(defn other" "(defn more [] 1)\n\n(defn other")))
    (edit! view "src/a/core.clj" #(str/replace % "[a.util :as u]" "[a.helpers :as u]"))
    (let [{:keys [namespaces-renamed units] :as r} (clodolt/sync! repo view)]
      (is (= [["a.util" "a.helpers"]] namespaces-renamed))
      (is (= 1 (:added units)))
      (is (= (:ns_id before)
             (:ns_id (jdbc/execute-one! (at r) ["SELECT ns_id FROM namespaces WHERE name = 'a.helpers'"])))
          "the namespace keeps its id"))))

(deftest a-changed-macro-re-resolves-its-users
  (let [{:keys [repo ds view]} (setup {"deps.edn" "{:paths [\"src\"]}\n"
                                  "src/m/core.clj" "(ns m.core)

(defmacro m [x] `(quote ~x))

(defn helper [] 1)

(defn f [] (m helper))
"}
                                 {:expand? true})
        refs-to-helper #(-> (jdbc/execute-one! % ["SELECT COUNT(*) n FROM nodes n JOIN vars v ON n.target_var_id = v.var_id
                                                   WHERE v.name = 'helper' AND n.role = 'reference'"])
                            vals first)]
    (is (zero? (refs-to-helper ds)) "m quotes its argument: helper is data")
    ;; only the macro is edited: now it evaluates its argument
    (edit! view "src/m/core.clj" #(str/replace % "`(quote ~x)" "x"))
    (let [{:keys [units] :as r} (clodolt/sync! repo view)]
      (is (= 1 (:re-resolved units)) "f was expanded through m")
      (is (= 1 (refs-to-helper (at r))) "and its helper now refers to the var"))))

(deftest adding-a-unit-touches-only-its-rows
  (let [{:keys [repo ds view]} (setup)]
    (edit! view "src/a/util.clj" #(str/replace % "(defn other" "(defn first-new [] 1)\n\n(defn other"))
    (let [stat (diff-stat ds (:commit (clodolt/sync! repo view)))]
      (is (= {:rows_modified 0 :rows_added 1 :rows_deleted 0} (get stat "units"))
          "the units after it keep their order keys")
      (is (every? #(zero? (:rows_modified %)) (vals stat))))))

;; ---------------------------------------------------------------------------
;; Merging

(defn- branch!
  "Branch `b`, at main, and a view of it."
  [repo b]
  (clodolt/set-branch! repo b "main")
  (let [view (new-view)]
    (clodolt/export! repo b view)
    view))

(defn- export-of [repo rev]
  (let [out (new-view)] (clodolt/export! repo rev out) out))

(deftest a-clean-merge
  (let [{:keys [repo ds view]} (setup)
        feature (branch! repo "feature")]
    (edit! feature "src/a/util.clj" #(str/replace % "(defn helper" "(defn assist"))
    (let [f (clodolt/sync! repo feature)]
      (is (= (:commit f) (get (ops/heads ds) "feature")) "a branch that is not protected moves along"))
    (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
    (let [m (clodolt/sync! repo view)
          {:keys [commit conflicts]} (clodolt/new! repo [(:change m) "feature"])
          out (export-of repo commit)]
      (is (empty? conflicts))
      (is (= 2 (count (parents-of ds commit))) "a Dolt merge commit")
      (is (str/includes? (slurp (io/file out "src/a/util.clj")) "(defn assist \"Helps. See [[assist]].\" [x] (+ x 2))"))
      (is (str/includes? (slurp (io/file out "src/a/core.clj")) "(u/assist x)")))))

(deftest a-conflict-is-recorded-then-resolved
  (let [{:keys [repo view]} (setup)
        feature (branch! repo "feature")]
    (edit! feature "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
    (clodolt/sync! repo feature)
    (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 1)"))
    (let [m (clodolt/sync! repo view)
          {:keys [change conflicts]} (clodolt/new! repo [(:change m) "feature"])]
      (is (= [:unit] (map :kind conflicts)) "the merge is made, with the conflict in it")
      (is (= 1 (count (clodolt/conflicts repo change))))
      (let [out (export-of repo change)]
        (testing "an unrelated edit leaves the conflict open"
          (edit! out "src/a/util.clj" #(str/replace % "(defn other [x] (helper x))" "(defn other [x] (helper (helper x)))"))
          (let [r (clodolt/sync! repo out)]
            (is (= change (:change r)) "the merge change is amended")
            (is (= {:resolved 0 :open 1} (:conflicts r))))
          (is (= 1 (count (clodolt/conflicts repo change)))))
        (testing "removing the markers resolves it"
          (edit! out "src/a/util.clj"
                 #(str/replace % #"(?s);; <<<<<<< conflict.*?;; >>>>>>> conflict \w+\n"
                               "(defn helper\n  \"Helps. See [[helper]].\"\n  [x]\n  (+ x 3))\n"))
          (is (= {:resolved 1 :open 0} (:conflicts (clodolt/sync! repo out))))
          (is (empty? (clodolt/conflicts repo change)))
          (is (str/includes? (slurp (io/file out "src/a/util.clj")) "(+ x 3)")))))))

(deftest a-view-follows-its-change-when-rewritten
  (let [{:keys [repo view]} (setup)]
    (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
    (let [{:keys [change]} (clodolt/sync! repo view)
          other (export-of repo change)]
      (edit! other "src/a/core.clj" #(str/replace % "(defn twice" "(defn thrice [x] x)\n\n(defn twice"))
      (clodolt/sync! repo other)
      (edit! view "src/a/util.clj" #(str/replace % "(+ x 2)" "(+ x 3)"))
      (let [r (clodolt/sync! repo view)]
        (is (= change (:change r)))
        (is (empty? (:conflicts (:merged r))) "merged into the change as it is now")
        (is (str/includes? (slurp (io/file view "src/a/core.clj")) "(defn thrice") "the view shows the other edit")
        (is (nil? (:commit (clodolt/sync! repo view))) "and is in sync with the change")))))

(deftest a-merge-re-resolves-what-the-other-side-changed
  (let [{:keys [repo view]} (setup {"deps.edn" "{:paths [\"src\"]}\n"
                                    "src/m/core.clj" "(ns m.core)

(defn m [x] x)

(defn helper [] 1)

(defn f [] (m helper))

(defn g [] 1)
"}
                                   {})
        feature (branch! repo "feature")
        refs-to-helper #(-> (jdbc/execute-one! (at %) ["SELECT COUNT(*) n FROM nodes n JOIN vars v ON n.target_var_id = v.var_id
                                                         WHERE v.name = 'helper' AND n.role = 'reference'"])
                            vals first)]
    ;; feature turns m into a macro that quotes its argument; the other side edits g
    (edit! feature "src/m/core.clj" #(str/replace % "(defn m [x] x)" "(defmacro m [x] `(quote ~x))"))
    (clodolt/sync! repo feature)
    (edit! view "src/m/core.clj" #(str/replace % "(defn g [] 1)" "(defn g [] 2)"))
    (let [m (clodolt/sync! repo view)
          _ (is (= 1 (refs-to-helper m)))
          r (clodolt/new! repo [(:change m) "feature"])]
      (is (empty? (:conflicts r)))
      (is (= 1 (:re-resolved r)) "f called m, which is a macro now")
      (is (zero? (refs-to-helper r)) "helper is an argument of an unknown macro now"))))
