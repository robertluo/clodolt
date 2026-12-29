(ns robertluo.clodolt.provided
  "What other libraries on the classpath do for CloDolt, which knows none of them.
  A library says so with a resource, an EDN map of function names: being on the
  classpath is enough."
  (:require [clojure.edn :as edn]))

(defn functions
  "The functions the libraries on the classpath name for `k` in their `resource`."
  [resource k]
  (let [loader (or (.getContextClassLoader (Thread/currentThread)) (ClassLoader/getSystemClassLoader))]
    (for [url (enumeration-seq (.getResources loader resource))
          :let [f (get (edn/read-string (slurp url)) k)]
          :when f]
      (requiring-resolve f))))
