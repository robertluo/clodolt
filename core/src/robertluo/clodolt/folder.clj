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
  (:require [robertluo.clodolt.provided :as provided]))

(def ^:private named (partial provided/functions "clodolt/folder.edn"))

(defn files
  "The paths under `root` that are the project's, as the first library that
  can tell has them; nil when none can."
  [root]
  (some #(% root) (named :files)))

(defn linked!
  "Tells every library that `dir` is now a view of a change."
  [dir]
  (run! #(% dir) (named :linked)))
