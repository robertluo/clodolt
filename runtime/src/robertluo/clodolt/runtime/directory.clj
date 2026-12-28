(ns robertluo.clodolt.runtime.directory
  "Directories a project's code runs in, removed once it did. Its deps.edn
  resolves as it does in the project's own directory (setting :directory,
  where it was imported from)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.walk :as walk])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- relative-root? [p]
  (and (string? p) (not (.isAbsolute (io/file p)))))

(defn rewrite-deps
  "deps.edn text `text`, of a project at directory `home`, as a run in
  directory `dir` reads it: each relative :local/root that `dir` lacks is
  made absolute against `home`. Answers the text, or nil when nothing
  changed."
  [text home dir]
  (let [deps (edn/read-string {:default tagged-literal} text)
        moved (volatile! false)
        deps' (walk/postwalk
               (fn [x]
                 (if (and (map? x) (relative-root? (:local/root x))
                          (not (.exists (io/file dir (:local/root x)))))
                   (do (vreset! moved true)
                       (assoc x :local/root (str (.normalize (.toPath (io/file home (:local/root x)))))))
                   x))
               deps)]
    (when @moved (pr-str deps'))))

(defn delete! [^File f]
  (when (.isDirectory f) (run! delete! (.listFiles f)))
  (.delete f))

(defn temp ^File [prefix]
  (.toFile (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn write!
  "A new run directory holding `files` (`robertluo.clodolt/files`), its deps.edn
  resolving as in `home`."
  ^File [files home]
  (let [dir (temp "clodolt-run-")]
    (doseq [[path {:keys [text content executable?]}] files :let [f (io/file dir path)]]
      (io/make-parents f)
      (if text (spit f text) (io/copy ^bytes content f))
      (when executable? (.setExecutable f true)))
    (let [deps (io/file dir "deps.edn")]
      (when (and home (.isFile deps))
        (when-let [text (rewrite-deps (slurp deps) home dir)]
          (spit deps text))))
    dir))
