(ns robertluo.clodolt.working-copy-test
  "A directory view over HTTP: checked out from a served project, edited,
  synced back. Needs the Dolt server (`devenv up`); recreates databases
  clodolt_wc_test and clodolt_wc_test_registry: project t, ann its admin,
  rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.server :as server]
            [robertluo.clodolt.working-copy :as wc])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_wc_test")

(defn- temp-dir [prefix] (str (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- setup []
  (let [root (temp-dir "clodolt-wc")]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "README.md" "# t\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/recreate-database! dbname)
    (db/recreate-database! (str dbname "_registry"))
    (clodolt/import! (clodolt/repo {:db dbname}) root)
    (doto (registry/open {:db (str dbname "_registry")})
      (registry/create! {:name "t" :database dbname :admin "ann"} "root")
      (registry/grant! "t" "rita" :reader "ann"))))

(defn- who [request]
  (when-let [u (get-in request [:headers "x-user"])]
    {:user/name u :user/email (str u "@example.com")}))

(defn- edit! [dir path f] (let [file (io/file dir path)] (spit file (f (slurp file)))))

(deftest a-view-over-http
  (let [reg (setup)
        srv (server/start! reg {:port 0 :identity-of who})
        url (str "http://127.0.0.1:" (server/port srv) "/api")
        as (fn [u] (wc/remote url {:headers {"X-User" u}}))
        view (str (io/file (temp-dir "clodolt-wc-view") "view"))]
    (try
      (testing "checking out main"
        (let [{:keys [change branch]} (wc/resolve-rev (as "ann") "t" "main")]
          (is (= "main" branch))
          (is (= 4 (count (wc/checkout! (as "ann") {:project "t" :change (:change/id change) :branch branch :dir view}))))
          (is (str/includes? (slurp (io/file view "src/a/core.clj")) "(u/helper x)"))))
      (testing "a sync: main is immutable, so a new change on top holds it"
        (edit! view "src/a/util.clj" #(str/replace % "(defn helper" "(defn assist"))
        (spit (io/file view "README.md") "# t, edited\n")
        (let [{:keys [change commit renamed rewritten]} (wc/sync! (as "ann") view)
              {c :change} (wc/resolve-rev (as "ann") "t" change)]
          (is (string? commit))
          (is (= [["a.util/helper" "a.util/assist"]] renamed))
          (is (= ["src/a/core.clj"] rewritten) "the rename reached core")
          (is (str/includes? (slurp (io/file view "src/a/core.clj")) "(u/assist x)"))
          (is (= "ann" (:author/name (:change/author c))) "authored by who synced")
          (is (nil? (:commit (wc/sync! (as "ann") view))) "and in sync")))
      (testing "another view of the same change, synced after the first moved on"
        (let [{:keys [change]} (wc/read-state view)
              other (str (io/file (temp-dir "clodolt-wc-other") "view"))]
          (wc/checkout! (as "ann") {:project "t" :change change :dir other})
          (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
          (wc/sync! (as "ann") view)
          (edit! other "src/a/core.clj" #(str/replace % "(defn run" "(defn walk [x] x)\n\n(defn run"))
          (let [r (wc/sync! (as "ann") other)]
            (is (= change (:change r)))
            (is (empty? (:conflicts (:merged r))) "merged into the change as it is now")
            (is (str/includes? (slurp (io/file other "src/a/util.clj")) "(+ x 2)") "the other edit is in this view"))))
      (testing "a reader's sync writes nothing"
        (let [mine (str (io/file (temp-dir "clodolt-wc-r") "view"))
              {:keys [change]} (wc/read-state view)]
          (wc/checkout! (as "rita") {:project "t" :change change :dir mine})
          (edit! mine "src/a/util.clj" #(str/replace % "(defn assist" "(defn aid"))
          (is (thrown? clojure.lang.ExceptionInfo (wc/sync! (as "rita") mine)))))
      (finally (server/stop! srv)))))

(def ^:private odd "(ns a.other)\n\n(defn   z\n   []   1)\n")

(def ^:private kept "(defn   keep-me\n  \"Laid out by hand.\"\n   []   2)\n")

(deftest a-new-project
  (let [reg (setup)
        root (temp-dir "clodolt-new")
        _ (db/recreate-database! "clodolt_wc_new")
        r (clodolt/import! (clodolt/repo {:db "clodolt_wc_new"}) root)
        _ (registry/create! reg {:name "n" :database "clodolt_wc_new" :admin "ann"} "root")
        srv (server/start! reg {:port 0 :identity-of who})
        url (str "http://127.0.0.1:" (server/port srv) "/api")
        pull (wc/remote url {:headers {"X-User" "ann"}})
        in-n (fn [tree] (pull {:projects {:n tree}}))
        main (:change/id (:change (wc/resolve-rev pull "n" "main")))
        mine (:change/id ('changes (in-n {:changes {nil {:change/parents [main]}}})))]
    (try
      (testing "an empty directory, no git in it, starts an empty project"
        (is (zero? (:files r)))
        (is (= mine (:change (wc/link! pull {:project "n" :change mine :dir root :server url}))))
        (is (not (.exists (io/file root ".git")))))
      (testing "the code is written in the change, then into the directory"
        (in-n {:namespaces {nil {:change/id mine :ns/name "hello.core" :ns/file "src/hello/core.clj"}}})
        (in-n {:definitions {nil {:change/id mine :definition/file "src/hello/core.clj"
                                  :definition/code "(defn greet [n] (str \"Hello, \" n))"}}})
        (is (= ["src/hello/core.clj"] (:written (wc/update! pull root mine))))
        (is (str/includes? (slurp (io/file root "src/hello/core.clj")) "(defn greet")))
      (testing "and delivered by moving main to it"
        (in-n {:branches {{:branch/name "main"} {:branch/change mine}}})
        (is (= mine (:change/id (:change (wc/resolve-rev pull "n" "main"))))))
      (finally (server/stop! srv)))))

(deftest a-linked-clone
  (let [reg (setup)
        root (temp-dir "clodolt-clone")
        _ (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                               "src/a/util.clj" (str "(ns a.util)\n\n(defn helper [x] (inc x))\n\n" kept)
                               "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"
                               "src/a/other.clj" odd}]
            (io/make-parents (io/file root path))
            (spit (io/file root path) text))
        _ (.waitFor (.start (ProcessBuilder. ["git" "init" "-q" root])))
        _ (db/recreate-database! "clodolt_wc_clone")
        _ (clodolt/import! (clodolt/repo {:db "clodolt_wc_clone"}) root)
        _ (registry/create! reg {:name "c" :database "clodolt_wc_clone" :admin "ann"} "root")
        srv (server/start! reg {:port 0 :identity-of who})
        url (str "http://127.0.0.1:" (server/port srv) "/api")
        pull (wc/remote url {:headers {"X-User" "ann"}})
        in-c (fn [tree] (pull {:projects {:c tree}}))
        main (:change/id (:change (wc/resolve-rev pull "c" "main")))
        mine (:change/id ('changes (in-c {:changes {nil {:change/parents [main]}}})))
        helper (:var/id ('v (in-c {:vars {{:change/id mine :var/ns "a.util" :var/name "helper"} '?v}})))]
    (try
      (testing "a clone holding the project is linked as it is"
        (is (= mine (:change (wc/link! pull {:project "c" :change mine :dir root :server url}))))
        (is (= odd (slurp (io/file root "src/a/other.clj"))) "nothing rewritten")
        (is (:linked? (wc/read-state root)))
        (is (str/includes? (slurp (io/file root ".git/info/exclude")) ".clodolt/")))
      (testing "the change moves on: a checkout writes what it made differ, nothing else"
        (in-c {:vars {{:change/id mine :var/id helper} {:var/name "assist"}}})
        (in-c {:definitions {nil {:change/id mine :definition/file "src/a/util.clj" :definition/code "(defn added [] 3)"}}})
        (is (= ["src/a/core.clj" "src/a/util.clj"] (:written (wc/update! pull root mine))))
        (is (str/includes? (slurp (io/file root "src/a/core.clj")) "(u/assist x)"))
        (is (= odd (slurp (io/file root "src/a/other.clj"))) "its own layout kept")
        (is (str/includes? (slurp (io/file root "src/a/util.clj")) kept) "in a file it changed too, right next to what it added")
        (is (str/includes? (slurp (io/file root "src/a/util.clj")) "(defn added [] 3)")))
      (testing "a checkout over edits not written back is refused"
        (edit! root "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"holds edits not in change .*sync them first"
                              (wc/update! pull root main))))
      (testing "a sync writes them into the change, rewriting only what changed"
        (let [{:keys [change commit rewritten]} (wc/sync! pull root)]
          (is (= mine change))
          (is (string? commit))
          (is (= [] rewritten) "the folder says it already")
          (is (str/includes? (:definition/code (first (filter #(str/starts-with? (:definition/code %) "(defn assist")
                                                              ('ds (in-c {:definitions {{:change/id mine} '?ds}})))))
                             "(+ x 2)"))
          (is (= odd (slurp (io/file root "src/a/other.clj"))))
          (is (str/includes? (slurp (io/file root "src/a/util.clj")) kept))))
      (testing "a directory that does not hold a change's files is not linked to it"
        (let [other (temp-dir "clodolt-other")]
          (spit (io/file other "deps.edn") "{:paths [\"src\"]}\n")
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"do not say what change"
                                (wc/link! pull {:project "c" :change mine :dir other})))))
      (finally (server/stop! srv)))))
