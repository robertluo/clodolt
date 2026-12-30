(ns robertluo.clodolt.git-connected-test
  "That core works beside git, given `git/folder`: a folder that is a Git
  repository, imported, exported and linked. Makes anew database
  clodolt_git_import."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.git :as git])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- temp-dir
  []
  (str (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0))))

(defn- repo
  "A project of two components in a Git repository, what Git is to ignore in it."
  []
    (let [root (io/file (temp-dir))]
      (doseq
        [[path text]
           {"conf.edn" "{:paths [\"src\"]}\n"
            ".gitignore" "target/\n.cpcache/\n/web/public/js/\n"
            "README.md" "# a\n"
            "core/src/a/util.clj"
              "(ns a.util)\n\n(defn   helper [x]\n  ;; adds\n  (inc x))\n"
            "web/src/a/page.cljs"
              "(ns a.page\n  (:require [a.util :as u]))\n\n(defn page [x] (u/helper x))\n"
            "web/public/index.html" "<html></html>\n"
            "target/made.clj" ""
            "core/.cpcache/made.edn" ""
            "web/public/js/made.js" ""}]
        (io/make-parents (io/file root path))
        (spit (io/file root path) text))
      (shell/sh "git" "init" "-q" (str root))
      root))

(defn- show
  [conn path rev]
  (let [dir (clodolt/connect {:directory path :folder git/folder})]
    (:written (clodolt/transact
                dir
                (clodolt/view (clodolt/db dir) (clodolt/db conn) rev)))))

(deftest a-git-repository
  (let [root (repo)
        conn (do (db/drop! "clodolt_git_import") (clodolt/connect {:database "clodolt_git_import"}))
        here (clodolt/connect {:directory root :folder git/folder})
        bring (fn [] (let [effects (clodolt/edits (clodolt/db here) (clodolt/db conn))]
                       (merge (:report effects) (clodolt/transact conn effects))))
        files #{"conf.edn" ".gitignore" "README.md" "core/src/a/util.clj" "web/src/a/page.cljs" "web/public/index.html"}]
    (is (= {:files 3 :assets 3} (select-keys (bring) [:files :assets])) "what git ignores is not the project's, and hidden files are")
    (testing "exported, every file"
      (let [dir (temp-dir)]
        (is (= files (set (show conn dir "main"))))
        (is (= "(ns a.util)\n\n(defn helper\n  [x]\n  ;; adds\n  (inc x))\n" (slurp (io/file dir "core/src/a/util.clj"))))))
    (testing "linked, git leaves the view's records alone"
      (show conn root "main")
      (is (.isDirectory (io/file root ".clodolt")))
      (is (= "" (:out (shell/sh "git" "status" "--porcelain" ".clodolt" :dir root)))))
    (testing "edits take what was added, but what git ignores"
      (spit (io/file root "core/src/a/more.clj") "(ns a.more)\n")
      (spit (io/file root "target/other.clj") "(ns other)\n")
      (let [{:keys [operation db-after]} (bring)]
        (is (= (conj files "core/src/a/more.clj") (set (keys (clodolt/files db-after (:op/change operation))))))))))
