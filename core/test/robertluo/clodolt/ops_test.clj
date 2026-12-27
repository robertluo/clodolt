(ns robertluo.clodolt.ops-test
  "The operation log. Each test makes database clodolt_ops_test anew."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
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
    (db/drop! dbname)
    (let [repo (clodolt/repo {:db dbname})]
      (clodolt/import! repo root)
      (clodolt/export! repo "main" view)
      {:repo repo :conn (:conn repo) :view view})))

(defn- edit! [view f]
  (let [file (io/file view "src/a/core.clj")] (spit file (f (slurp file)))))

(defn- main [conn] (get (ops/heads conn) "main"))

(defn- kinds [conn] (map :kind (ops/log conn 100)))

(deftest operations-are-logged-and-undone
  (let [{:keys [repo conn view]} (setup)
        imported (ops/heads conn)]
    (edit! view #(str/replace % "(inc x)" "(+ x 2)"))
    (let [{:keys [change]} (clodolt/sync! repo view)
          synced (ops/heads conn)]
      (is (= [:sync :import :init] (kinds conn)))
      (is (= [[(str "clodolt/change/" change) nil (synced (str "clodolt/change/" change))]]
             (:changes (first (ops/log conn 1))))
          "main is protected: the edit is a new change on top of it")
      (testing "a sync that changes nothing is no operation"
        (clodolt/sync! repo view)
        (is (= [:sync :import :init] (kinds conn))))
      (testing "undo goes back one operation, then further"
        (is (str/starts-with? (:description (:undone (ops/undo! conn))) "Sync view into change"))
        (is (= imported (ops/heads conn)))
        (ops/undo! conn)
        (is (not= (imported "main") (main conn)) "before the import")
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Nothing to undo" (ops/undo! conn)))
        (is (= [:undo :undo :sync :import :init] (kinds conn))))
      (testing "restore goes to where any operation left the branches"
        (let [sync-op (:id (nth (ops/log conn 100) 2))]
          (ops/restore! conn (subs sync-op 0 8))
          (is (= synced (ops/heads conn)))
          (is (= :restore (first (kinds conn))))))
      (testing "a restore is undone like any operation"
        (ops/undo! conn)
        (is (not= synced (ops/heads conn)))))))

(deftest operations-are-atomic
  (let [{:keys [repo conn]} (setup)
        before (ops/heads conn)]
    (testing "an operation that fails leaves every branch as it was"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom"
                            (ops/op! conn (constantly {:kind :transact :description "x"})
                                              (fn []
                                                (clodolt/new! repo ["main"])
                                                (clodolt/set-branch! repo "half" "main")
                                                (is (not= before (ops/heads conn)) "it sees what it did")
                                                (is (= before @(future (binding [ops/*op* nil] (ops/heads conn)))) "no one else does")
                                                (throw (ex-info "boom" {}))))))
      (is (= before (ops/heads conn)))
      (is (= [:import :init] (kinds conn))))
    (testing "several calls are one operation"
      (ops/op! conn (constantly {:kind :transact :description "two"}) (fn [] (clodolt/set-branch! repo "a" "main") (clodolt/set-branch! repo "b" "main")))
      (is (= [:transact :import :init] (kinds conn)))
      (is (= [["a" nil (main conn)] ["b" nil (main conn)]] (:changes (first (ops/log conn 1)))))
      (ops/undo! conn)
      (is (= before (ops/heads conn))))))

(deftest branches-move-within-operations-only
  (let [{:keys [conn]} (setup)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"within an operation" (ops/move-branch! conn "x" (main conn))))))

(deftest operations-wait-for-each-other
  (let [{:keys [repo conn]} (setup)
        n (count (ops/heads conn))]
    (run! deref (doall (for [i (range 8)] (future (clodolt/set-branch! repo (str "b" i) "main")))))
    (is (= (+ n 8) (count (ops/heads conn))))
    (is (= 8 (count (filter #{:branch} (kinds conn)))))))

(deftest a-view-of-an-undone-commit-is-refused
  (let [{:keys [repo conn view]} (setup)]
    (edit! view #(str/replace % "(inc x)" "(+ x 2)"))
    (clodolt/sync! repo view)
    (ops/undo! conn)
    (edit! view #(str/replace % "(+ x 2)" "(+ x 3)"))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is gone" (clodolt/sync! repo view)))))
