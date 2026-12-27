(ns robertluo.clodolt.directory-test
  "Directories: `edits` and `view`, and transacting them. Makes database
  clodolt_directory_test anew."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_directory_test")

(def ^:private project
  {"conf.edn" "{:paths [\"src\"]}\n"
   "NOTES" "notes\n"
   "src/a/util.clj" "(ns a.util)\n\n(defn   helper [x]\n    (inc x))\n\n(defn other [x] (helper x))\n"
   "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})

(defn- new-dir [] (str (io/file (str (Files/createTempDirectory "clodolt-directory" (make-array FileAttribute 0))) "d")))

(defn- project-dir [files]
  (let [root (new-dir)]
    (.mkdirs (io/file root))
    (doseq [[path text] files] (io/make-parents (io/file root path)) (spit (io/file root path) text))
    root))

(defn- text [dir path] (slurp (io/file dir path)))

(defn- edit! [dir path f] (spit (io/file dir path) (f (text dir path))))

(defn- refusal [f] (try (f) nil (catch ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))

(defn- main [db] (:change/id ('c (clodolt/pull db '{:changes {{:branch/name "main"} ?c}}))))

(defn- on-disk
  "The files under `dir`, but the cache any clojure command leaves in a
  project: {path [modified length]}."
  [dir]
  (into {}
        (for
          [^java.io.File f (file-seq (io/file dir))
           :when (and (.isFile f) (not (str/includes? (str f) "/.cpcache/")))]
          [(str f) [(.lastModified f) (.length f)]])))

(defn- fresh [] (db/drop! dbname) (clodolt/connect {:database dbname}))

(defn- sync-dir
  "Both ways, as a program does it. Answers what each transaction did."
  [conn dir]
  (let [d (clodolt/db dir)
        brought (clodolt/transact conn (clodolt/edits d (clodolt/db conn)))
        change (:op/change (:operation brought))]
    [brought (when change (clodolt/transact dir (clodolt/view d (:db-after brought) change {:edits-taken? true})))]))

(deftest reading-a-project-in
  (let [conn (fresh)
        root (project-dir project)
        was (on-disk root)
        dir (clodolt/connect {:directory root})
        {:keys [report] :as effects} (clodolt/edits (clodolt/db dir) (clodolt/db conn))]
    (is (= {:files 3 :assets 1} (select-keys report [:files :assets])))
    (testing "tried first"
      (let [after (:db-after (clodolt/with (clodolt/db conn) effects))]
        (is (= #{"conf.edn" "src/a/util.clj" "src/a/core.clj"}
               (set (map :path (vals (:files (clodolt/graph after "main")))))))
        (is (empty? (:files (clodolt/graph conn "main"))))))
    (let [{:keys [operation db-after tempids]} (clodolt/transact conn effects)]
      (is (= "Import d" (:op/description operation)))
      (is (= (main db-after) (:import tempids) (:op/change operation)))
      (is (= #{"run" "helper" "other"} (set (map :name (remove :external? (vals (:vars (clodolt/graph db-after "main"))))))))
      (is (= was (on-disk root)) "the directory is read only")
      (testing "where it lives is kept, for its tests"
        (is (= (.getCanonicalPath (io/file root)) (:directory (ops/settings (:conn db-after))))))
      (testing "once"
        (is (re-find #"already holds" (:message (refusal #(clodolt/edits (clodolt/db dir) db-after))))))
      (testing "the project lives there: it becomes a view as it is"
        (let [{:keys [written]} (clodolt/transact dir (clodolt/view (clodolt/db dir) db-after "main"))]
          (is (= [] written))
          (is (= (project "src/a/util.clj") (text root "src/a/util.clj")))
          (is (= [] (:tx-data (clodolt/edits (clodolt/db dir) db-after))))
          (is (= [] (:tx-data (clodolt/view (clodolt/db dir) db-after "main")))))
        (testing "and what is written into it keeps its layout"
          (edit! root "src/a/util.clj" #(str/replace % "defn other" "defn another"))
          (let [[_ {:keys [written]}] (sync-dir conn dir)]
            (is (= [] written) "it said so already"))
          (let [db (clodolt/db conn)
                change (:change/id (first ('cs (clodolt/pull db '{:changes ?cs}))))
                helper (:var/id ('v (clodolt/pull db {:vars {{:change/id change :var/ns "a.util" :var/name "helper"} '?v}})))
                after (:db-after (clodolt/transact conn [[:vars {:change/id change :var/id helper} {:var/name "assist"}]]))]
            (is (= ["src/a/core.clj" "src/a/util.clj"] (:written (clodolt/transact dir (clodolt/view (clodolt/db dir) after change)))))
            (is (str/includes? (text root "src/a/core.clj") "(u/assist x)"))
            (is (str/includes? (text root "src/a/util.clj") "(defn another [x] (assist x))"))))))))

(deftest an-empty-project
  (let [conn (fresh)
        root (project-dir {})
        {:keys [db-after]} (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))]
    (is (= "Import d" (:change/description ('c (clodolt/pull db-after '{:changes {{:branch/name "main"} ?c}})))))))

(defn- with-view
  "[connection view-connection view-path], the view of main in a new directory."
  []
  (let [conn (fresh)
        path (new-dir)
        dir (clodolt/connect {:directory path})]
    (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory (project-dir project)})) (clodolt/db conn)))
    (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) "main"))
    [conn dir path]))

(deftest editing-a-view
  (let [[conn dir path] (with-view)
        was (main (clodolt/db conn))]
    (is (= (set (keys project)) (set (keys (:files (clodolt/db dir))))))
    (edit! path "src/a/util.clj" #(str/replace % "defn helper" "defn assist"))
    (testing "a value holds what was read"
      (let [d (clodolt/db dir)]
        (edit! path "NOTES" (constantly "more\n"))
        (is (= "notes\n" (String. ^bytes (get-in d [:files "NOTES" :content]))))))
    (let [[{:keys [operation]} {:keys [written]}] (sync-dir conn dir)
          change (:op/change operation)]
      (is (= :sync (:op/kind operation)))
      (is (not= was change) "main is protected: a new change on top")
      (is (= ["src/a/core.clj" "src/a/util.clj"] written) "the callers, and the call in the same file")
      (is (str/includes? (text path "src/a/core.clj") "(u/assist x)"))
      (is (= "more\n" (text path "NOTES")))
      (is (= {:change change :branch "main"} (select-keys (:view (clodolt/db dir)) [:change :branch])))
      (is (= [] (:tx-data (clodolt/edits (clodolt/db dir) (clodolt/db conn)))) "nothing is left to bring")
      (testing "back to main: what differs, and what is gone is removed"
        (clodolt/transact conn [[:assets nil {:change/id change :asset/path "bin/x" :asset/content (.getBytes "x") :asset/executable? true}]])
        (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) change))
        (is (.canExecute (io/file path "bin/x")))
        (is (= ["NOTES" "bin/x" "src/a/core.clj" "src/a/util.clj"]
               (:written (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) "main")))))
        (is (not (.exists (io/file path "bin/x"))))
        (is (str/includes? (text path "src/a/core.clj") "(u/helper x)"))))))

(deftest nothing-is-lost
  (let [[conn dir path] (with-view)
        main-change (main (clodolt/db conn))
        helper (:var/id ('v (clodolt/pull (clodolt/db conn) {:vars {{:change/id main-change :var/ns "a.util" :var/name "helper"} '?v}})))
        {:keys [db-after tempids]} (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]
                                                           [:vars {:change/id :x :var/id helper} {:var/name "assist"}]])
        x (:x tempids)]
    (testing "effects tried on a value write nothing"
      (let [was (on-disk path)
            after (:db-after (clodolt/with (clodolt/db dir) (clodolt/view (clodolt/db dir) db-after x)))]
        (is (str/includes? (get-in after [:files "src/a/core.clj" :text]) "(u/assist x)"))
        (is (= was (on-disk path)))))
    (testing "a file edited after it was read is not written over"
      (let [effects (clodolt/view (clodolt/db dir) db-after x)]
        (edit! path "src/a/core.clj" #(str % "\n(def mine 1)\n"))
        (let [was (on-disk path)]
          (is (= :conflict (:type (refusal #(clodolt/transact dir effects)))))
          (is (= was (on-disk path)) "nor is any other"))))
    (testing "a view holding edits shows no other change"
      (let [r (refusal #(clodolt/view (clodolt/db dir) db-after x))]
        (is (= :conflict (:type r)))
        (is (re-find #"holds edits" (:message r)))))
    (testing "a directory saying something else is no view"
      (let [other (clodolt/connect {:directory (project-dir {"src/a/util.clj" "(ns a.util)\n"})})]
        (is (re-find #"do not say" (:message (refusal #(clodolt/view (clodolt/db other) db-after "main")))))))
    (testing "effects stay in the directory, on files of their kind, and off what is there"
      (let [refused #(:type (refusal (fn [] (clodolt/transact dir [%]))))]
        (is (= :invalid-mutation (refused [:assets nil {:asset/path "../x" :asset/content (byte-array 0)}])))
        (is (= :invalid-mutation (refused [:assets nil {:asset/path ".git/hooks/x" :asset/content (byte-array 0)}])))
        (is (= :invalid-mutation (refused [:assets nil {:asset/path "x.clj" :asset/content (byte-array 0)}])))
        (is (= :invalid-mutation (refused [:colours nil {}])))
        (spit (io/file path ".secret") "mine")
        (is (= :conflict (refused [:assets nil {:asset/path ".secret" :asset/content (.getBytes "theirs")}])))
        (is (= "mine" (text path ".secret")))))
    (testing "a value takes no transaction"
      (is (= :forbidden (:type (refusal #(clodolt/transact (clodolt/db dir) []))))))))

(deftest edits-merge-with-what-went-on
  (let [[conn dir path] (with-view)
        x (get-in (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]]) [:tempids :x])
        _ (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) x))
        other (:var/id ('v (clodolt/pull (clodolt/db conn) {:vars {{:change/id x :var/ns "a.util" :var/name "other"} '?v}})))]
    (edit! path "src/a/core.clj" #(str/replace % "(u/helper x)" "(u/helper (inc x))"))
    (clodolt/transact conn [[:vars {:change/id x :var/id other} {:var/name "another"}]])
    (let [[{:keys [operation]} _] (sync-dir conn dir)]
      (is (= x (:op/change operation)))
      (is (str/includes? (text path "src/a/core.clj") "(u/helper (inc x))"))
      (is (str/includes? (text path "src/a/util.clj") "(defn another")))))

(deftest a-view-is-of-one-project
  (let [[_ dir _] (with-view)
        _ (db/drop! (str dbname "_other"))
        other (clodolt/connect {:database (str dbname "_other")})]
    (is (re-find #"is a view of project" (:message (refusal #(clodolt/view (clodolt/db dir) (clodolt/db other) "main")))))))
