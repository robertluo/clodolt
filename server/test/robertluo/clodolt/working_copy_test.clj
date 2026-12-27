(ns robertluo.clodolt.working-copy-test
  "Directories as views of a project served over HTTP: `edits` and `view` with
  a connection to it. Makes anew databases clodolt_wc_test and its _registry:
  project t, ann its admin, rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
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
    (try (f (fn [u] (clodolt/connect {:url (str "http://127.0.0.1:" (server/port srv)) :project "t" :headers {"X-User" u}})) root)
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
        (testing "another view of the same change, brought after the first moved on"
          (let [{:keys [change]} (shown view)
                other (new-dir)]
            (show ann other change)
            (edit! view "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
            (sync-dir ann view)
            (edit! other "src/a/core.clj" #(str/replace % "(defn run" "(defn walk [x] x)\n\n(defn run"))
            (is (= change (:op/change (second (sync-dir ann other)))))
            (is (empty? ('cs (clodolt/pull ann {:conflicts {{:change/id change} '?cs}}))) "merged into the change as it is now")
            (is (str/includes? (text other "src/a/util.clj") "(+ x 2)") "the other edit is in this view")))
        (testing "a reader brings nothing"
          (let [mine (new-dir)]
            (show (as "rita") mine (:change (shown view)))
            (edit! mine "src/a/util.clj" #(str/replace % "(defn assist" "(defn aid"))
            (is (thrown? ExceptionInfo (sync-dir (as "rita") mine)))))
        (testing "what is not there"
          (is (= :not-found (:type (try (show ann (new-dir) "nope") (catch ExceptionInfo e (ex-data e))))))
          (is (re-find #"no view of a change"
                       (try (clodolt/edits (clodolt/db (clodolt/connect {:directory (temp-dir)})) (clodolt/db ann)) (catch ExceptionInfo e (ex-message e))))))))))

(deftest a-new-project
  (with-server {}
    (fn [as root]
      (let [ann (as "ann")
            transact (fn [& effects] (clodolt/transact ann (vec effects)))
            _ (transact [:changes nil {:change/parents ["main"]}])
            mine (:change/id (first ('cs (clodolt/pull ann '{:changes ?cs}))))]
        (testing "an empty directory is where it lives"
          (is (= [] (:written (show ann root mine {:linked? true}))))
          (is (:linked? (shown root)))
          (is (not (.exists (io/file root ".git")))))
        (testing "the code is written in the change, then into the directory"
          (transact [:namespaces nil {:change/id mine :ns/name "hello.core" :ns/file "src/hello/core.clj"}])
          (transact [:definitions nil {:change/id mine :definition/file "src/hello/core.clj"
                                       :definition/code "(defn greet [n] (str \"Hello, \" n))"}])
          (is (= ["src/hello/core.clj"] (:written (show ann root mine))))
          (is (str/includes? (text root "src/hello/core.clj") "(defn greet")))
        (testing "and delivered by moving main to it"
          (transact [:branches {:branch/name "main"} {:branch/change mine}])
          (is (= mine (:change/id (clodolt/change ann "main")))))))))

(def ^:private odd "(ns a.other)\n\n(defn   z\n   []   1)\n")
(def ^:private kept "(defn   keep-me\n  \"Laid out by hand.\"\n   []   2)\n")

(deftest a-linked-clone
  (with-server (-> (dissoc files "README.md")
                   (assoc "src/a/other.clj" odd)
                   (update "src/a/util.clj" str "\n" kept))
    (fn [as root]
      (let [ann (as "ann")
            transact (fn [& effects] (clodolt/transact ann (vec effects)))
            _ (transact [:changes nil {:change/parents ["main"]}])
            mine (:change/id (first ('cs (clodolt/pull ann '{:changes ?cs}))))
            helper (:var/id ('v (clodolt/pull ann {:vars {{:change/id mine :var/ns "a.util" :var/name "helper"} '?v}})))]
        (testing "a clone holding the project is a view of it as it is"
          (is (= [] (:written (show ann root mine))))
          (is (= odd (text root "src/a/other.clj")))
          (is (:linked? (shown root))))
        (testing "the change moves on: what it made differ is written, nothing else"
          (transact [:vars {:change/id mine :var/id helper} {:var/name "assist"}])
          (transact [:definitions nil {:change/id mine :definition/file "src/a/util.clj" :definition/code "(defn added [] 3)"}])
          (is (= ["src/a/core.clj" "src/a/util.clj"] (:written (show ann root mine))))
          (is (str/includes? (text root "src/a/core.clj") "(u/assist x)"))
          (is (= odd (text root "src/a/other.clj")) "its own layout kept")
          (is (str/includes? (text root "src/a/util.clj") kept) "in a file it changed too, right next to what it added")
          (is (str/includes? (text root "src/a/util.clj") "(defn added [] 3)")))
        (testing "edits not brought back are not written over"
          (edit! root "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)"))
          (is (thrown-with-msg? ExceptionInfo #"holds edits not in change" (show ann root "main"))))
        (testing "brought back, only what they changed elsewhere is written"
          (let [[_ {:op/keys [change]} written] (sync-dir ann root)]
            (is (= mine change))
            (is (= [] written) "the folder says it already")
            (is (str/includes? ('t (clodolt/pull ann {:files/text {{:change/id mine :file/path "src/a/util.clj"} '?t}})) "(+ x 2)"))
            (is (= odd (text root "src/a/other.clj")))
            (is (str/includes? (text root "src/a/util.clj") kept))))
        (testing "a directory that does not hold a change's files is no view of it"
          (let [other (temp-dir)]
            (spit (io/file other "conf.edn") "{:paths [\"src\"]}\n")
            (is (thrown-with-msg? ExceptionInfo
                                  #"do not say what change"
                                  (show ann other mine)))))))))
