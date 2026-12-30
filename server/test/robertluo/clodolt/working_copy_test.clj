(ns robertluo.clodolt.working-copy-test
  "Directories as views of a project served over HTTP: `edits` and `view` with
  a connection to it. Makes anew databases clodolt_wc_test and its _registry:
  project t, ann its admin, rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.http :as http]
            [robertluo.clodolt.server :as server])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_wc_test")

(defn- temp-dir [] (str (Files/createTempDirectory "clodolt-wc" (make-array FileAttribute 0))))
(defn- new-dir [] (str (io/file (temp-dir) "view")))
(defn- who [user] {:user/name user :user/email (str user "@example.com")})
(defn- edit! [dir path f] (let [file (io/file dir path)] (spit file (f (slurp file)))))
(defn- text [dir path] (slurp (io/file dir path)))
(defn- shown [dir] (:view (clodolt/db (clodolt/connect {:directory dir}))))

(defn- with-server
  "Calls `(f as root)`: project t, read from directory `root` holding `files`,
  is served, `(as user)` a connection to it over HTTP."
  [files f]
  (let [root (temp-dir)
        _ (doseq [[path text] files] (io/make-parents (io/file root path)) (spit (io/file root path) text))
        _ (run! db/drop! [dbname (str dbname "_registry")])
        conn (clodolt/connect {:database dbname})
        _ (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))
        projects (clodolt/connect {:registry (str dbname "_registry") :user (who "root") :founder? true})
        _ (clodolt/transact projects [[:registry nil {:project/name "t" :project/database dbname :project/admin "ann"}]])
        _ (clodolt/transact (clodolt/connect {:project "t" :registry projects :user (who "ann")}) [[:grants nil {:grant/user "rita" :grant/role :reader}]])
        srv (server/start! projects {:port 0 :identity-of (fn [r] (some-> (get-in r [:headers "x-user"]) who))})]
    (try (f (fn [u] (clodolt/connect {:reach http/pull :url (str "http://127.0.0.1:" (server/port srv)) :project "t" :headers {"X-User" u}})) root)
         (finally (server/stop! srv)))))

(defn- show
  ([conn path rev] (show conn path rev {}))
  ([conn path rev opts]
   (let [dir (clodolt/connect {:directory path})]
     (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) rev opts)))))

(defn- sync-dir
  "[report operation written]"
  [conn path]
  (let [dir (clodolt/connect {:directory path})
        d (clodolt/db dir)
        {:keys [report tx-data]} (clodolt/edits d (clodolt/db conn))]
    (if (empty? tx-data)
      [report nil []]
      (let [{:keys [operation db-after]} (clodolt/transact conn tx-data)]
        [report operation (:written (clodolt/transact dir (clodolt/view d db-after (:op/change operation) {:edits-taken? true})))]))))

(def ^:private files
  {"conf.edn" "{:paths [\"src\"]}\n"
   "README.md" "# t\n"
   "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
   "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})

(deftest a-view-over-http
  (with-server files
    (fn [as _]
      (let [ann (as "ann")
            view (new-dir)
            main (:change/id (clodolt/change ann "main"))]
        (testing "of main"
          (is (= 4 (count (:written (show ann view "main")))))
          (is (= {:project "t" :change main :branch "main"} (select-keys (shown view) [:project :change :branch])))
          (is (str/ends-with? (:server (shown view)) "/api") "it remembers its server")
          (is (str/includes? (text view "src/a/core.clj") "(u/helper x)")))
        (testing "edited: main is immutable, so a new change on top holds it"
          (edit! view "src/a/util.clj" #(str/replace % "(defn helper" "(defn assist"))
          (spit (io/file view "README.md") "# t, edited\n")
          (let [[{:keys [renamed]} {:op/keys [change]} written] (sync-dir ann view)]
            (is (not= main change))
            (is (= [["a.util/helper" "a.util/assist"]] renamed))
            (is (= ["src/a/core.clj"] written) "the rename reached core")
            (is (str/includes? (text view "src/a/core.clj") "(u/assist x)"))
            (is (= "ann" (:author/name (:change/author (clodolt/change ann change)))) "authored by who brought it")
            (is (nil? (second (sync-dir ann view))) "nothing is left to bring")))
        (testing "a reader brings nothing"
          (let [mine (new-dir)]
            (show (as "rita") mine (:change (shown view)))
            (edit! mine "src/a/util.clj" #(str/replace % "(defn assist" "(defn aid"))
            (is (thrown? ExceptionInfo (sync-dir (as "rita") mine)))))
        (testing "what is not there"
          (is (= :not-found (:type (try (show ann (new-dir) "nope") (catch ExceptionInfo e (ex-data e))))))
          (is (re-find #"no view of a change"
                       (try (clodolt/edits (clodolt/db (clodolt/connect {:directory (temp-dir)})) (clodolt/db ann)) (catch ExceptionInfo e (ex-message e))))))))))
