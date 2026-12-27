(ns robertluo.clodolt.folder
  "What else keeps the folder a project lives in: another version control, say.

  A library says how to work beside it with a resource named
  `clodolt/folder.edn`, a map of function names, each optional:

  - `:files`, root -> the paths under it that are the project's, or nil
    when the folder is not this library's to tell;
  - `:linked`, dir -> called when `dir` was made a view of a change.

  Being on the classpath is enough, so that every way into a folder (import,
  link, sync) sees the same files. Without any, a folder's files are those
  that are not hidden."
  (:require [clojure.edn :as edn]))

(defn- named
  "The functions the libraries on the classpath name for `k`."
  [k]
  (let [loader (or (.getContextClassLoader (Thread/currentThread)) (ClassLoader/getSystemClassLoader))]
    (for [url (enumeration-seq (.getResources loader "clodolt/folder.edn"))
          :let [f (get (edn/read-string (slurp url)) k)]
          :when f]
      (requiring-resolve f))))

(defn files
  "The paths under `root` that are the project's, as the first library that
  can tell has them; nil when none can."
  [root]
  (some #(% root) (named :files)))

(defn linked!
  "Tells every library that `dir` is now a view of a change."
  [dir]
  (run! #(% dir) (named :linked)))
