(ns robertluo.clodolt.runtime.directory
  "Directories a project's code runs in, removed once it did."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.runtime.run-files :as run-files])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn delete! [^File f]
  (when (.isDirectory f) (run! delete! (.listFiles f)))
  (.delete f))

(defn temp ^File [prefix]
  (.toFile (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- write-file! [dir path {:keys [text content executable?]}]
  (let [f (io/file dir path)]
    (io/make-parents f)
    (if text (spit f text) (io/copy ^bytes content f))
    (when executable? (.setExecutable f true))))

(defn write!
  "A new run directory holding `files` (`robertluo.clodolt/files`), its deps.edn
  resolving as in `home`."
  ^File [files home]
  (let [dir (temp "clodolt-run-")]
    (run! (fn [[path file]] (write-file! dir path file)) (run-files/beside files home))
    dir))
