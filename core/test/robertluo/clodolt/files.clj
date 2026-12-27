(ns robertluo.clodolt.files
  "Files for tests: projects made of them, views edited and synced, by the
  gateway, as a program does it."
  (:require [clojure.java.io :as io]
            [datahike.api :as d]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn temp-dir []
  (str (Files/createTempDirectory "clodolt-test" (make-array FileAttribute 0))))

(defn new-dir "A directory that is not there yet." [] (str (io/file (temp-dir) "view")))

(defn directory
  "A new directory holding `files`, {path text}."
  [files]
  (let [root (temp-dir)]
    (doseq [[path text] files]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    root))

(defn import-dir
  "Reads directory `root` onto main of the project at `conn`. Answers `conn`."
  ([conn root] (import-dir conn root {}))
  ([conn root opts]
   (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn) opts))
   conn))

(defn stored
  "Database `dbname`, made anew on disk, holding `files`: the connection to it.
  For tests of what is stored; others take `project`."
  ([dbname files] (stored dbname files {}))
  ([dbname files opts]
   (db/drop! dbname)
   (import-dir (clodolt/connect {:database dbname}) (directory files) opts)))

(defn held
  "The value of a directory holding `files`, {path text}, which is on no disk. It
  has no classpath, so no `clojure` is started to tell one: that takes
  seconds each time."
  [files]
  {:directory "/held/d"
   :view nil
   :base nil
   :bare? (empty? files)
   :files (into {}
                (for [[path ^String text] files]
                  [path
                   (if (project/graph-file? path)
                     {:text text}
                     {:content (.getBytes text "UTF-8")
                      :executable? false})]))})

(defn memory
  "A connection to a new, empty project called `dbname`, held in memory."
  [dbname]
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write
             :keep-history? false
             :crypto-hash? true
             :max-string-length 0
             :max-bytes-length 0}
        _ (d/create-database cfg)
        conn (d/connect cfg)
        user (System/getProperty "user.name")]
    (#'ops/init! conn)
    ;; its lock goes by its name
    (swap! @#'db/opened assoc (#'db/path-of dbname) conn)
    {:db dbname
     :conn conn
     :immutable #{"main"}
     :name dbname
     :author {:user/name user :user/email (str user "@localhost")}
     :server-admin? (constantly true)}))

(defn project
  "A project in memory called `dbname`, holding `files`: the connection to it."
  [dbname files]
  (let [conn (memory dbname)]
    (clodolt/transact conn (clodolt/edits (held files) (clodolt/db conn)))
    conn))

(defn held-dir
  "A directory in memory, not there yet: `export` and `sync-dir` take it for one."
  []
  (atom (held {})))

(defn edit!
  "Makes the file at `path` of held directory `dir` say `(f text)`."
  [dir path f]
  (swap! dir update-in [:files path :text] f))

(defn text
  "What the file at `path` of held directory `dir` says, nil when it is not there."
  [dir path]
  (get-in @dir [:files path :text]))

(defn- to-directory
  "Does `(effects value)` to directory `dir`, a path or one held."
  [dir effects]
  (if (string? dir)
    (let [d (clodolt/connect {:directory dir})]
      (clodolt/transact d (effects (clodolt/db d))))
    (let [r (clodolt/with @dir (effects @dir))]
      (reset! dir (:db-after r))
      r)))

(defn export
  "Makes `dir`, a path or a held directory, a view of the change at `rev`."
  [conn rev dir]
  (to-directory dir #(clodolt/view % (clodolt/db conn) rev)))

(defn sync-dir
  "Brings the edits of view `dir`, a path or a held directory, to its change, and
  what they changed elsewhere to it: the report of `edits`, with :change,
  :commit (nil when nothing was edited), :rewritten and the conflicts :open in
  the change."
  [conn dir]
  (let [d (if (string? dir)
            (clodolt/db (clodolt/connect {:directory dir}))
            @dir)
        {:keys [report tx-data] :as effects} (clodolt/edits d
                                                            (clodolt/db conn))]
    (if (empty? tx-data)
      (assoc report :change (:change (:view d)) :commit nil :rewritten [])
      (let [{:keys [db-after operation]} (clodolt/transact conn effects)
            change (:op/change operation (:change (:view d)))
            {:keys [written] now :db-after}
              (to-directory
                dir
                (fn [_] (clodolt/view d db-after change {:edits-taken? true})))]
        (assoc report
          :change change
          :commit (:commit (:view now))
          :rewritten written
          :open (clodolt/conflicts db-after change))))))
