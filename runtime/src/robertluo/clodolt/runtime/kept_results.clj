(ns robertluo.clodolt.runtime.kept-results
  "Results of tests in files, one each, by key: of this machine, for any project,
  database and process. One that is deleted is run again."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [robertluo.clodolt :as clodolt])
  (:import (java.io File)
           (java.nio.file CopyOption Files StandardCopyOption)))

(def ^:private runner "Raised when a test may come to something else for how it is run." 1)

(defn- file-of
  "Not a name a database has, beside those."
  ^File [key]
  (io/file (clodolt/data-directory) ".results" (str runner "-" (System/getProperty "java.version")) (subs key 0 2) (str key ".edn")))

(defn- look [key]
  (let [f (file-of key)] (when (.exists f) [key (edn/read-string {:default tagged-literal} (slurp f))])))

(defn known "Those kept for `keys`: {key result}." [keys] (into {} (keep look) keys))

(defn- write! [[key result]]
  (let [f (file-of key), _ (io/make-parents f), part (File/createTempFile "part" nil (.getParentFile f))]
    (spit part (pr-str result))
    (Files/move (.toPath part) (.toPath f) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))))

(defn keep! [results] (run! write! results))
