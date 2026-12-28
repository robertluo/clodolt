(ns robertluo.clodolt.git-test
  "Folders that are Git repositories: a small one, imported and exported whole,
  and one linked. Makes anew databases clodolt_git_import and
  clodolt_git_link."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.git :as git]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.project :as project])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- temp-dir
  []
  (str (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0))))

(def ^:private repo-root
  "A project of two components in a Git repository, what Git is to ignore in it."
  (delay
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
            "dev/user.clj" "(ns user)\n"
            "target/made.clj" ""
            "core/.cpcache/made.edn" ""
            "web/public/js/made.js" ""}]
        (io/make-parents (io/file root path))
        (spit (io/file root path) text))
      (shell/sh "git" "init" "-q" (str root))
      root)))

(defn- new-repo [dbname] (db/drop! dbname) (clodolt/connect {:database dbname}))

(defn- import-dir
  "The report of reading `root` into `conn`, with what the transaction did."
  [conn root]
  (let [effects (clodolt/edits (clodolt/db (clodolt/connect {:directory root}))
                               (clodolt/db conn))]
    (merge (:report effects) (clodolt/transact conn effects))))

(defn- show
  [conn path rev]
  (let [dir (clodolt/connect {:directory path})]
    (:written (clodolt/transact
                dir
                (clodolt/view (clodolt/db dir) (clodolt/db conn) rev)))))

(deftest what-a-project-is
  (let [{:keys [sources assets]} (layout/sources-and-assets
                                  (project/read-files @repo-root (project/project-files @repo-root)))]
    (is (= #{"conf.edn" "core/src/a/util.clj" "web/src/a/page.cljs"
             "dev/user.clj"}
           (set (map :path sources)))
        "Clojure files and EDN, wherever they are, but what Git ignores")
    (is (= #{".gitignore" "README.md" "web/public/index.html"}
           (set (keys assets)))
        "other files are assets, hidden ones Git tracks included")))

(deftest import-then-export
  (let [repo (new-repo "clodolt_git_import")
        result (import-dir repo @repo-root)
        dir (temp-dir)
        written (show repo dir "main")
        text (fn [root path] (slurp (io/file root path)))]
    (is (= [(:import (:tempids result))]
           (map :change (filter (comp seq :branches) (clodolt/log repo))))
        "one change, on main")
    (is (= {:files 4 :assets 3} (select-keys result [:files :assets])))
    (is (= (project/project-files @repo-root) written)
        "every file exported, at its path")
    (is (= (text @repo-root "web/public/index.html")
           (text dir "web/public/index.html")))
    (is (= "(ns a.util)\n\n(defn helper\n  [x]\n  ;; adds\n  (inc x))\n"
           (text dir "core/src/a/util.clj")))))

(deftest a-clone-connected-to
  (let [root (temp-dir)
        write (fn [path text]
                (io/make-parents (io/file root path))
                (spit (io/file root path) text))
        _ (run! (partial apply write)
                {"src/a/core.clj" "(ns a.core)\n\n(defn   run [x] (inc x))\n"
                 ".gitignore" "/out/\n"
                 "out/made.clj" "(ns made)\n"})
        _ (shell/sh "git" "init" "-q" root)
        conn (new-repo "clodolt_git_link")
        dir (clodolt/connect {:directory root})
        {:keys [db-after]} (clodolt/transact conn
                                             (clodolt/edits (clodolt/db dir)
                                                            (clodolt/db conn)))]
    (is (= #{"src/a/core.clj" ".gitignore"}
           (set (keys (:files (clodolt/db dir)))))
        "what git ignores is not the project's")
    (is (= []
           (:written (clodolt/transact
                       dir
                       (clodolt/view (clodolt/db dir) db-after "main")))))
    (is (some #{".clodolt/"}
              (str/split-lines (slurp (io/file root ".git/info/exclude"))))
        "git leaves the view's records alone")
    (is (= ""
           (:out (shell/sh "git" "status" "--porcelain" ".clodolt" :dir root))))
    (git/exclude-view! root)
    (is (= 1
           (count (filter #{".clodolt/"}
                    (str/split-lines (slurp (io/file root
                                                     ".git/info/exclude"))))))
        "once")
    (testing "edits take what was added, but what git ignores"
      (write "src/a/more.clj" "(ns a.more)\n")
      (write "out/other.clj" "(ns other)\n")
      (let [{:keys [operation] now :db-after}
              (clodolt/transact conn
                                (clodolt/edits (clodolt/db dir)
                                               (clodolt/db conn)))
            g (clodolt/graph now (:op/change operation))]
        (is (= #{"src/a/core.clj" "src/a/more.clj" ".gitignore"}
               (set (concat (map :path (vals (:files g)))
                            (keys (:assets g))))))))))

(deftest outside-git
  (let [dir (temp-dir)]
    (is (nil? (git/files dir)))
    (git/exclude-view! dir)
    (is (empty? (.list (io/file dir))) "nothing is written")))
