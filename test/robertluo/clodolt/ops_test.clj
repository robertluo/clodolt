(ns robertluo.clodolt.ops-test
  "Needs the Dolt sql-server (`devenv up`); each test recreates database
  clodolt_ops_test and its operation log."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_ops_test")

(defn- temp-dir [prefix]
  (str (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- setup
  "A fresh database holding a small project, and a view exported from it."
  []
  (let [root (temp-dir "clodolt-project")
        view (str (io/file (temp-dir "clodolt-view") "view"))]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "src/a/core.clj" "(ns a.core)\n\n(defn f [x] (inc x))\n\n(defn g [x] (f x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/recreate-database! dbname)
    (let [repo (clodolt/repo {:db dbname})]
      (clodolt/import! repo root)
      (clodolt/export! repo "main" view)
      {:repo repo :ds (:ds repo) :view view})))

(defn- edit! [view f]
  (let [file (io/file view "src/a/core.clj")] (spit file (f (slurp file)))))

(defn- main [ds] (get (ops/heads ds) "main"))

(defn- kinds [ds] (map :kind (ops/log ds 100)))

(deftest operations-are-logged-and-undone
  (let [{:keys [repo ds view]} (setup)
        imported (ops/heads ds)]
    (edit! view #(str/replace % "(inc x)" "(+ x 2)"))
    (let [{:keys [change]} (clodolt/sync! repo view)
          synced (ops/heads ds)]
      (is (= [:sync :import :init] (kinds ds)))
      (is (= [[(str "clodolt/change/" change) nil (synced (str "clodolt/change/" change))]]
             (:changes (first (ops/log ds 1))))
          "main is protected: the edit is a new change on top of it")
      (testing "a sync that changes nothing is no operation"
        (clodolt/sync! repo view)
        (is (= [:sync :import :init] (kinds ds))))
      (testing "undo goes back one operation, then further"
        (is (str/starts-with? (:description (:undone (ops/undo! ds))) "Sync view into change"))
        (is (= imported (ops/heads ds)))
        (ops/undo! ds)
        (is (not= (imported "main") (main ds)) "before the import")
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Nothing to undo" (ops/undo! ds)))
        (is (= [:undo :undo :sync :import :init] (kinds ds))))
      (testing "restore goes to where any operation left the branches"
        (let [sync-op (:id (nth (ops/log ds 100) 2))]
          (ops/restore! ds (subs sync-op 0 8))
          (is (= synced (ops/heads ds)))
          (is (= :restore (first (kinds ds))))))
      (testing "a restore is undone like any operation"
        (ops/undo! ds)
        (is (not= synced (ops/heads ds)))))))

(deftest branches-moved-outside-are-recorded
  (let [{:keys [ds]} (setup)
        imported (main ds)]
    (jdbc/execute! ds ["CALL DOLT_COMMIT('--allow-empty', '-m', 'by hand')"])
    (jdbc/execute! ds ["CALL DOLT_BRANCH('feature')"])
    (ops/undo! ds)
    (is (= [:undo :external :import :init] (kinds ds)))
    (is (= "Outside CloDolt: feature created, main moved" (:description (second (ops/log ds 100)))))
    (is (= imported (main ds)) "the change outside was undone")
    (is (nil? (get (ops/heads ds) "feature")))))

(deftest operations-are-atomic
  (let [{:keys [ds]} (setup)
        before (ops/heads ds)]
    (testing "an operation that fails leaves every branch as it was"
      (is (thrown? clojure.lang.ExceptionInfo
                   (ops/op! ds (constantly {:kind :sync :description "x"})
                            #(do (jdbc/execute! ds ["CALL DOLT_COMMIT('--allow-empty', '-m', 'half way')"])
                                 (jdbc/execute! ds ["CALL DOLT_BRANCH('half')"])
                                 (throw (ex-info "boom" {}))))))
      (is (= before (ops/heads ds)))
      (is (= [:import :init] (kinds ds))))
    (testing "an operation that died half way is rolled back by the next"
      (let [ops-ds (db/datasource (ops/ops-name dbname))]
        (jdbc/execute! ops-ds ["INSERT INTO operations (op_id, kind, description, started_at, state)
                                VALUES ('dead', 'running', '', NOW(6), 'running')"])
        (jdbc/execute! ds ["CALL DOLT_COMMIT('--allow-empty', '-m', 'died')"])
        (ops/op! ds (constantly {:kind :sync :description "after"})
                 #(jdbc/execute! ds ["CALL DOLT_BRANCH('next')"]))
        (is (= (assoc before "next" (get before "main")) (ops/heads ds)))
        (is (= [:sync :import :init] (kinds ds)))))))

(deftest a-view-of-an-undone-commit-is-refused
  (let [{:keys [repo ds view]} (setup)]
    (edit! view #(str/replace % "(inc x)" "(+ x 2)"))
    (clodolt/sync! repo view)
    (ops/undo! ds)
    (edit! view #(str/replace % "(+ x 2)" "(+ x 3)"))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is gone" (clodolt/sync! repo view)))))

(deftest the-log-shows-changes-made-outside-at-once
  (let [{:keys [ds]} (setup)]
    (jdbc/execute! ds ["CALL DOLT_BRANCH('spike')"])
    (is (= [:external :import :init] (kinds ds)))))
