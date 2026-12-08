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
