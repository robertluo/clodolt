(ns robertluo.clodolt.directory-test
  "That directories are connected: read, written, shown and brought back. Makes
  database clodolt_directory_test anew."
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

(deftest directories-are-connected
  ;; what goes between a directory and a project is tested in `checkout-test`
  (let [conn (fresh)
        root (project-dir project)
        was (on-disk root)
        path (new-dir)
        dir (clodolt/connect {:directory path})
        show! (fn [dir rev] (clodolt/transact dir (clodolt/view (clodolt/db dir) (clodolt/db conn) rev)))
        refused (fn [& effects] (:type (refusal #(clodolt/transact dir (vec effects)))))]
    (testing "a project read in"
      (let [{:keys [operation db-after]} (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))]
        (is (= "Import d" (:op/description operation)))
        (is (= (.getCanonicalPath (io/file root)) (:directory (ops/settings (:conn db-after)))))
        (is (= was (on-disk root)) "the directory is read only")
        (is (= [] (:written (show! (clodolt/connect {:directory root}) "main"))) "it becomes a view as it is")
        (is (= (project "src/a/util.clj") (text root "src/a/util.clj")))))
    (testing "shown elsewhere, edited, and brought back"
      (show! dir "main")
      (let [effects (clodolt/view (clodolt/db dir) (clodolt/db conn) "main")]
        (is (= [] (:tx-data effects)) "what was written is what is read"))
      (edit! path "src/a/util.clj" #(str/replace % "defn helper" "defn assist"))
      (let [[{:keys [operation]} {:keys [written]}] (sync-dir conn dir)
            change (:op/change operation)]
        (is (= :sync (:op/kind operation)))
        (is (= ["src/a/core.clj" "src/a/util.clj"] written))
        (is (str/includes? (text path "src/a/core.clj") "(u/assist x)"))
        (is (= {:change change :branch "main"} (select-keys (:view (clodolt/db dir)) [:change :branch])))
        (is (= [] (:tx-data (clodolt/edits (clodolt/db dir) (clodolt/db conn)))) "nothing is left to bring")
        (clodolt/transact conn [[:assets nil {:change/id change :asset/path "bin/x" :asset/content (.getBytes "x") :asset/executable? true}]])
        (show! dir change)
        (is (.canExecute (io/file path "bin/x")))
        (show! dir "main")
        (is (not (.exists (io/file path "bin/x"))) "what is gone is removed")))
    (testing "refused, nothing is written"
      (spit (io/file path ".secret") "mine")
      (let [was (on-disk path)]
        (is (= :conflict (refused [:assets nil {:asset/path "new" :asset/content (.getBytes "x")}]
                                  [:assets nil {:asset/path ".secret" :asset/content (.getBytes "theirs")}])))
        (is (:db-after (clodolt/with (clodolt/db dir) [[:assets nil {:asset/path "new" :asset/content (.getBytes "x")}]])))
        (is (= :forbidden (:type (refusal #(clodolt/transact (clodolt/db dir) [])))))
        (is (= was (on-disk path)))))
    (testing "a view no more"
      (clodolt/transact dir [[:view {} nil]])
      (is (nil? (:view (clodolt/db dir)))))
    (testing "a plain folder becomes one with the hidden files the change has"
      (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]
                              [:branches nil {:branch/name "hidden" :branch/change :x}]
                              [:assets nil {:change/id :x :asset/path ".secret" :asset/content (.getBytes "mine")}]])
      (is (= [] (:written (show! dir "hidden")))))))
