(ns robertluo.clodolt.sync-test
  "What is stored of an edited view, and macros expanded in a JVM of their own.
  What a sync does is tested in `layout-test`, `checkout-test` and
  `api.views-test`. Makes database clodolt_sync_test anew."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.ops :as ops]))

(def ^:private sources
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

(defn- setup
  "A project in memory, and a view exported from it."
  ([] (setup sources))
  ([sources]
   (let [conn (files/project dbname sources)
         view (files/held-dir)]
     (files/export conn "main" view)
     {:repo conn :conn (:conn conn) :view view})))

(defn- at
  "The code of `rev`, or of the commit of `rev` (an answer with :commit), as
  a database value."
  [repo rev]
  (clodolt/code repo (if (map? rev) (:commit rev) rev)))

(defn- edit! [view path f] (files/edit! view path f))

(defn- parents-of [conn c] (:parents (ops/commit conn c)))

(defn- diff-stat
  "What commit `c` changed from its first parent, by attribute."
  [conn c]
  (let [snapshot #(:snapshot (ops/commit conn %))]
    (store/changes conn (snapshot (first (parents-of conn c))) (snapshot c))))

(defn- refs-to
  "How many units use the var named `nm`."
  [db nm]
  (count (d/q '[:find ?u :in $ ?n :where [?v :var/name ?n] [?u :unit/uses ?v]] db nm)))

(deftest a-changed-macro-re-resolves-its-users
  ;; on disk, with a classpath: macros are expanded by a `clojure` started for it
  (let
    [repo
       (files/stored
         dbname
         {"deps.edn" "{:paths [\"src\"]}\n"
          "src/m/core.clj"
            "(ns m.core)

(defmacro m [x] `(quote ~x))

(defn helper [] 1)

(defn f [] (m helper))
"}
         {:expand? true})
     view (files/new-dir)
     refs-to-helper #(refs-to (at repo %) "helper")]
    (files/export repo "main" view)
    (is (zero? (refs-to-helper "main")) "m quotes its argument: helper is data")
    ;; only the macro is edited: now it evaluates its argument
    (let [file (io/file view "src/m/core.clj")]
      (spit file (str/replace (slurp file) "`(quote ~x)" "x")))
    (let [{:keys [units] :as r} (files/sync-dir repo view)]
      (is (= 1 (:re-resolved units)) "f was expanded through m")
      (is (= 1 (refs-to-helper r)) "and its helper now refers to the var"))))

(deftest adding-a-unit-touches-only-its-rows
  ;; it is on no disk, where `clojure` could tell its classpath
  (let [{:keys [repo conn view]} (setup (dissoc sources "deps.edn"))]
    (edit! view "src/a/util.clj" #(str/replace % "(defn other" "(defn first-new [] 1)\n\n(defn other"))
    (let [stat (diff-stat conn (:commit (files/sync-dir repo view)))]
      (is (= {:added 1 :removed 0} (:unit/pos stat)) "the units after it keep their order keys")
      (is (every? #(zero? (:removed %)) (vals stat))))))
