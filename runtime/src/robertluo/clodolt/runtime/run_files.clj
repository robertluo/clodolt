(ns robertluo.clodolt.runtime.run-files
  "The files a project's code runs beside: pure. Its deps.edn resolves as it does
  in the project's own directory (setting :directory, where it was imported from)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]))

(defn- there?
  "Whether `files`, {path file}, have something at relative path `p`."
  [files p]
  (let [p (str (.normalize (.toPath (io/file p))))]
    (or (= "" p) (contains? files p) (boolean (some #(str/starts-with? % (str p "/")) (keys files))))))

(defn rewrite-deps
  "The text of the deps.edn or bb.edn at `path`, of a project at directory `home`, as a
  run that has `files` reads it: each relative :local/root they lack is made absolute
  against where it is in `home`. The text as it was when there is none."
  [text path home files]
  (let [deps (edn/read-string {:default tagged-literal} text)
        parent (.getParent (io/file path))
        from (fn [p] (if parent (str (io/file parent p)) p))
        lacks? (fn [p] (and (string? p) (not (.isAbsolute (io/file p))) (not (there? files (from p)))))
        moved (walk/postwalk (fn [x] (if (and (map? x) (lacks? (:local/root x)))
                                       (update x :local/root #(str (.normalize (.toPath (io/file home (from %))))))
                                       x))
                             deps)]
    (if (= deps moved) text (pr-str moved))))

(defn beside
  "`files` as a run of the project at `home`, if it has one, is to find them: what its deps.edn
  and bb.edn files name."
  [files home]
  (reduce (fn [all path] (cond-> all (and home (get-in all [path :text])) (update-in [path :text] rewrite-deps path home files)))
          files (filter #(contains? #{"deps.edn" "bb.edn"} (.getName (io/file %))) (keys files))))
