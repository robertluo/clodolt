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
  "Not a name a database has, beside those: of what `ran-by`, a platform's version."
  ^File [ran-by key]
  (io/file (clodolt/data-directory) ".results" (str runner "-" ran-by) (subs key 0 2) (str key ".edn")))

(defn- look [ran-by key]
  (let [f (file-of ran-by key)] (when (.exists f) [key (edn/read-string {:default tagged-literal} (slurp f))])))

(defn known "Those kept for `keys` of what `ran-by`: {key result}." [ran-by keys] (into {} (keep (partial look ran-by)) keys))

(defn- write! [ran-by [key result]]
  (let [f (file-of ran-by key), _ (io/make-parents f), part (File/createTempFile "part" nil (.getParentFile f))]
    (spit part (pr-str result))
    (Files/move (.toPath part) (.toPath f) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE]))))

(defn keep! [ran-by results] (run! (partial write! ran-by) results))
