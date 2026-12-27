(ns robertluo.clodolt.files
  "Files for tests: projects made of them, views edited and synced, by the
  gateway, as a program does it."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db])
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

(defn project
  "Database `dbname`, made anew, holding `files`: the connection to it."
  ([dbname files] (project dbname files {}))
  ([dbname files opts]
   (db/drop! dbname)
   (import-dir (clodolt/connect {:database dbname}) (directory files) opts)))

(defn export
  "Makes `dir` a view of the change at `rev`."
  [conn rev dir]
  (let [d (clodolt/connect {:directory dir})]
    (clodolt/transact d (clodolt/view (clodolt/db d) (clodolt/db conn) rev))))

(defn sync-dir
  "Brings the edits of view `dir` to its change, and what they changed elsewhere
  to it: the report of `edits`, with :change, :commit (nil when nothing was
  edited), :rewritten and the conflicts :open in the change."
  [conn dir]
  (let [directory (clodolt/connect {:directory dir})
        d (clodolt/db directory)
        {:keys [report tx-data] :as effects} (clodolt/edits d (clodolt/db conn))]
    (if (empty? tx-data)
      (assoc report :change (:change (:view d)) :commit nil :rewritten [])
      (let [{:keys [db-after operation]} (clodolt/transact conn effects)
            change (:op/change operation (:change (:view d)))
            {:keys [written] now :db-after} (clodolt/transact directory (clodolt/view d db-after change {:edits-taken? true}))]
        (assoc report :change change :commit (:commit (:view now)) :rewritten written :open (clodolt/conflicts db-after change))))))
