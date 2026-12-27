(ns robertluo.clodolt.git-test
  "Folders that are Git repositories: this one, imported and exported whole,
  and a new one, linked. Makes anew databases clodolt_git_import and
  clodolt_git_link."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.git :as git]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.working-copy :as wc])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private repo-root
  "This repository, all its components, found from this file."
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/git_test.clj"))) 5))

(defn- temp-dir [] (str (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0))))

(defn- new-repo [dbname]
  (db/drop! dbname)
  (clodolt/repo {:db dbname}))

(defn- without-requires
  "Top-level nodes with the :require clauses of ns forms removed: the one part
  of a file the view prints normalized."
  [nodes]
  (mapv (fn [n]
          (if (= "ns" (:value (first (:children n))))
            (update n :children #(vec (remove (fn [c] (and (= :list (:tag c))
                                                           (= ":require" (:value (first (:children c))))))
                                              %)))
            n))
        nodes))

(deftest what-a-project-is
  (let [paths (set (map :path (project/sources repo-root)))]
    (is (contains? paths "deps.edn") "files in the root")
    (is (contains? paths "core/src/robertluo/clodolt/graph.clj"))
    (is (contains? paths "git-interop/test/robertluo/clodolt/git_test.clj"))
    (is (contains? paths "dev/user.clj") "a Clojure file outside the source paths")
    (is (contains? paths "web/shadow-cljs.edn") "and EDN")
    (is (not-any? #(re-find #"(^|/)(\.(devenv|cpcache|jj|git)|target|\.clj-kondo/imports)/" %) paths) "nothing git ignores"))
  (let [{:keys [sources assets]} (project/read-project repo-root)]
    (is (every? (set (keys assets)) ["README.md" "docs/data-model.md" "devenv.nix" ".gitignore"
                                     "web/resources/public/index.html"])
        "other files are assets, hidden ones git tracks included")
    (is (not-any? #(re-find #"\.(clj|cljc|cljs|edn)$" %) (keys assets)) "no Clojure file is stored as text")
    (is (not-any? #(re-find #"(^|/)(\.(devenv|cpcache|jj|git)|target)/|public/js/" %) (keys assets)) "ignored files are not")
    (is (= (count (project/project-files repo-root)) (+ (count sources) (count assets))))))

(deftest import-then-export
  (let [repo (new-repo "clodolt_git_import")
        {srcs :sources :keys [assets]} (project/read-project repo-root)
        result (clodolt/import! repo repo-root)
        dir (temp-dir)
        written (clodolt/export! repo "main" dir)
        externals (project/externals repo-root)]
    (is (string? (:commit result)))
    (is (= [(:change result)] (map :change (filter (comp seq :branches) (clodolt/log repo)))) "one change, on main")
    (is (= (count srcs) (:files result)))
    (is (thrown-with-msg? Exception #"already holds a graph" (clodolt/import! repo repo-root)))
    (is (= (count assets) (:assets result)))
    (is (= (project/project-files repo-root) written) "every file exported, at its path")
    (doseq [[path {:keys [content]}] assets]
      (is (java.util.Arrays/equals ^bytes content (Files/readAllBytes (.toPath (io/file dir path))))
          (str path " exported as it was")))
    (doseq [{:keys [path text]} srcs]
      (testing path
        (is (= (without-requires (syntax/parse text))
               (without-requires (syntax/parse (slurp (io/file dir path)))))
            "the export says what the source said, :require aside")))
    (testing "the exported project imports to the same graph"
      (let [exported (for [{:keys [path]} srcs] {:path path :text (slurp (io/file dir path))})]
        (is (= (graph/canonical (graph/build srcs {:externals externals}))
               (graph/canonical (graph/build exported {:externals externals}))))))
    (is (not-any? #(contains? externals %) ["robertluo.clodolt.graph/build" "robertluo.clodolt.git/files"])
        "no component's vars are external to the whole")
    (is (= {:macro? true} (get externals "clojure.core.async/go")) "a library's are")
    (is (thrown-with-msg? Exception #"empty or new directory" (clodolt/export! repo "main" dir)))))

(deftest a-linked-clone
  (let [root (temp-dir)
        write (fn [path text] (io/make-parents (io/file root path)) (spit (io/file root path) text))
        _ (write "src/a/core.clj" "(ns a.core)\n\n(defn run [x] (inc x))\n")
        _ (write ".gitignore" "/out/\n")
        _ (write "out/made.clj" "(ns made)\n")
        _ (shell/sh "git" "init" "-q" root)
        repo (new-repo "clodolt_git_link")
        _ (clodolt/import! repo root)
        pull (api/local repo)
        {:keys [change]} (clodolt/new! repo ["main"])
        paths (fn [] (set (concat (map :path (vals (:files (clodolt/graph repo change))))
                                  (keys (:assets (clodolt/graph repo change))))))]
    (is (= #{"src/a/core.clj" ".gitignore"} (paths)) "what git ignores is not the project's")
    (wc/link! pull {:project "clodolt_git_link" :change change :dir root})
    (is (= 1 (count (filter #{".clodolt/"} (str/split-lines (slurp (io/file root ".git/info/exclude")))))))
    (git/exclude-view! root)
    (is (= 1 (count (filter #{".clodolt/"} (str/split-lines (slurp (io/file root ".git/info/exclude")))))) "once")
    (testing "a sync takes what was added, but what git ignores"
      (write "src/a/more.clj" "(ns a.more)\n")
      (write "out/other.clj" "(ns other)\n")
      (wc/sync! pull root)
      (is (= #{"src/a/core.clj" "src/a/more.clj" ".gitignore"} (paths))))))

(deftest a-clone-connected-to
  (let [root (temp-dir)
        write (fn [path text] (io/make-parents (io/file root path)) (spit (io/file root path) text))
        _ (run! (partial apply write) {"src/a/core.clj" "(ns a.core)\n\n(defn   run [x] (inc x))\n" ".gitignore" "/out/\n" "out/made.clj" "(ns made)\n"})
        _ (shell/sh "git" "init" "-q" root)
        _ (new-repo "clodolt_git_link")
        conn (clodolt/connect {:database "clodolt_git_link"})
        dir (clodolt/connect {:directory root})
        {:keys [db-after]} (clodolt/transact conn (clodolt/edits (clodolt/db dir) (clodolt/db conn)))]
    (is (= #{"src/a/core.clj" ".gitignore"} (set (keys (:files (clodolt/db dir))))) "what git ignores is not the project's")
    (is (= [] (:written (clodolt/transact dir (clodolt/view (clodolt/db dir) db-after "main")))))
    (is (some #{".clodolt/"} (str/split-lines (slurp (io/file root ".git/info/exclude")))) "git leaves the view's records alone")
    (is (= "" (:out (shell/sh "git" "status" "--porcelain" ".clodolt" :dir root))))))

(deftest outside-git
  (let [dir (temp-dir)]
    (is (nil? (git/files dir)))
    (git/exclude-view! dir)
    (is (empty? (.list (io/file dir))) "nothing is written")))
