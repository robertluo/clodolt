(ns robertluo.clodolt.project-test
  "Needs the Dolt server (`devenv up`). Each run recreates database
  clodolt_import_test."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.cli :as cli]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.syntax :as syntax])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private test-db "clodolt_import_test")
(def ^:dynamic *repo* nil)

(use-fixtures :once
  (fn [run]
    (db/recreate-database! test-db)
    (binding [*repo* (clodolt/repo {:db test-db})] (run))))

(defn- temp-dir []
  (str (Files/createTempDirectory "clodolt-export" (make-array FileAttribute 0))))

(deftest what-a-project-is
  (is (= ["dev" "resources" "src" "test"] (project/source-paths ".")) "from deps.edn, aliases included")
  (let [paths (set (map :path (project/sources ".")))]
    (is (contains? paths "deps.edn") "files in the root")
    (is (contains? paths "src/robertluo/clodolt/graph.clj"))
    (is (contains? paths "test/robertluo/clodolt/project_test.clj"))
    (is (contains? paths ".clj-kondo/imports/babashka/sci/sci/core.clj") "a Clojure file outside the source paths")
    (is (contains? paths ".clj-kondo/imports/babashka/fs/config.edn") "and EDN")
    (is (not-any? #(re-find #"^\.(devenv|cpcache|jj|git)/" %) paths) "nothing git ignores"))
  (let [{:keys [sources assets]} (project/read-project ".")]
    (is (every? (set (keys assets)) ["README.md" "docs/data-model.md" "devenv.nix" ".gitignore"
                                     "resources/robertluo/clodolt/schema.sql"])
        "other files are assets, hidden ones git tracks included")
    (is (not-any? #(re-find #"\.(clj|cljc|cljs|edn)$" %) (keys assets)) "no Clojure file is stored as text")
    (is (not-any? #(re-find #"^\.(devenv|cpcache|jj|git)/" %) (keys assets)) "ignored files are not")
    (is (= (count (project/project-files ".")) (+ (count sources) (count assets))))))

(deftest import-then-export
  (let [{srcs :sources :keys [assets]} (project/read-project ".")
        result (clodolt/import! *repo* ".")
        dir (temp-dir)
        written (clodolt/export! *repo* "main" dir)]
    (is (string? (:commit result)))
    (is (= [(:change result)] (map :change (filter (comp seq :branches) (clodolt/log *repo*)))) "one change, on main")
    (is (= (count srcs) (:files result)))
    (is (thrown-with-msg? Exception #"already holds a graph" (clodolt/import! *repo* ".")))
    (is (= (count assets) (:assets result)))
    (is (= (project/project-files ".") written) "every file exported, at its path")
    (doseq [[path {:keys [content]}] assets]
      (is (java.util.Arrays/equals ^bytes content (Files/readAllBytes (.toPath (io/file dir path))))
          (str path " exported as it was")))
    (doseq [{:keys [path text]} srcs]
      (testing path
        (is (= (corpus/without-requires (syntax/parse text))
               (corpus/without-requires (syntax/parse (slurp (io/file dir path)))))
            "the export says what the source said, :require aside")))
    (testing "the exported project imports to the same graph"
      (let [externals (project/externals ".")
            exported (for [{:keys [path]} srcs] {:path path :text (slurp (io/file dir path))})]
        (is (= (graph/canonical (graph/build srcs {:externals externals}))
               (graph/canonical (graph/build exported {:externals externals}))))))
    (is (thrown-with-msg? Exception #"empty or new directory" (clodolt/export! *repo* "main" dir)))))

(deftest dependencies-are-known
  (let [ex (project/externals ".")]
    (is (= {:macro? true} (get ex "next.jdbc/with-transaction")) "a library macro")
    (is (= {:macro? false} (get ex "next.jdbc/execute!")) "a library function")
    (is (not (contains? ex "robertluo.clodolt.graph/build")) "the project's own vars are not external")))

(deftest command-line
  (is (= 2 (first (cli/run []))))
  (is (= 2 (first (cli/run ["import"]))))
  (is (= 2 (first (cli/run ["export" "x" "--branch"]))))
  (is (= 2 (first (cli/run ["describe" "x" "-m"]))) "an option without its value")
  (is (= 2 (first (cli/run ["describe" "x"]))) "describe needs -m")
  (is (= 0 (first (cli/run ["op" "log" "--limit" "1"]))) "an option with its value"))
