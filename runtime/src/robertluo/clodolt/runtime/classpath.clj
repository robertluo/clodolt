(ns robertluo.clodolt.runtime.classpath
  "The classpath of a run directory: asked for once, as that takes seconds."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.runtime.code :as code])
  (:import (java.io File)))

(def ^:private known "The last few, by what they were made of." (atom {}))

(defn of
  "The classpath of the project in `dir`, a run directory for `home`, for
  `platform`, as known from the last time what it follows from (`base`) read as it
  does, unless `fresh`; else what `ask` answers of the directory."
  [platform ^File dir {:keys [home base fresh]} ask]
  (let [k [platform (code/deps-key home base)]
        there (when-not fresh (@known k))]
    (if there
      (code/in-place there (str dir))
      (let [cp (or (ask dir) (throw (ex-info (code/no-deps platform) {:type :not-found})))]
        (swap! known code/remember k (code/anywhere cp [(str dir) (.getCanonicalPath dir)]))
        cp))))

(defn- canonical [dir entry]
  (let [f (io/file entry)] (.getCanonicalPath (if (.isAbsolute f) f (io/file dir entry)))))

(defn roots "The directories of the project in `dir` that are on classpath `cp`, as paths in it." [^File dir cp]
  (code/roots (.getCanonicalPath dir) (map #(canonical dir %) cp)))
