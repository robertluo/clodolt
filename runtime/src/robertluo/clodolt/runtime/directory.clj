(ns robertluo.clodolt.runtime.directory
  "Directories a project's code runs in, removed once it did."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.run-files :as run-files]
            [robertluo.clodolt.runtime.running :as running])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- delete! [^File f]
  (when (.isDirectory f) (run! delete! (.listFiles f)))
  (.delete f))

(defn temp "A new directory, there until it is ended (`running/end!`)." ^File [prefix]
  (running/begin! (.toFile (Files/createTempDirectory prefix (make-array FileAttribute 0))) delete!))

(defn- write-file! [dir path {:keys [text content executable?]}]
  (let [f (io/file dir path)]
    (io/make-parents f)
    (if text (spit f text) (io/copy ^bytes content f))
    (when executable? (.setExecutable f true))))

(defn write-loader!
  "Resource `from`, of a loader, at `to` in `dir`/clodolt_loader, namespaces, by what
  each begins with, renamed as in `names`, {old new}."
  [dir names from to]
  (let [f (io/file dir "clodolt_loader" to)]
    (io/make-parents f)
    (spit f (code/renamed (slurp (io/resource from)) names))))

(defn in "Directory `at` of the project in `dir`; nil is its own." ^File [^File dir at] (if at (io/file dir at) dir))

(defn write!
  "A new run directory holding `files` (`robertluo.clodolt/files`), its deps.edn
  resolving as in `home`."
  ^File [files home]
  (let [dir (temp "clodolt-run-")]
    (run! (fn [[path file]] (write-file! dir path file)) (run-files/beside files home))
    dir))
