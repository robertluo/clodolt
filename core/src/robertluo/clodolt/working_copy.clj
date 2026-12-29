(ns robertluo.clodolt.working-copy
  "What a directory view of a change keeps, under .clodolt/: what it is a view
  of (`working-copy.edn`: project, change, commit, branch, server) and the
  entities it was taken from (`base.transit`); and how an API is asked through a
  pull function: from a pattern to its bindings, or {:errors [...]}.
  `robertluo.clodolt.directory` does the rest."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [sg.flybot.lasagna.remote.format :as format]))

(def state-path ".clodolt/working-copy.edn")
(def ^:private base-path ".clodolt/base.transit")

(def colls [:namespaces :vars :definitions :methods :extensions :files :assets :decisions :platforms :kinds :entities :conflicts])

(def ^:private transit (format/transit-json {:strict? false}))

;; ---------------------------------------------------------------------------
;; The API

(defn ask
  "The bindings of `pattern`; an ex-info for its first error."
  [pull pattern]
  (let [r (pull pattern)]
    (when-let [[e] (:errors r)]
      (throw (ex-info (str (:reason e)) {:type (:code e) :errors (:errors r)})))
    r))

(defn write
  "The pattern of a write on collection `k`, `[query value]`, its answer bound
  to `written`."
  [k q v]
  {k {[q v] '?written}})

(defn in-project
  "`tree` as a pattern inside `project`."
  [project tree]
  {:projects {(keyword project) tree}})

;; ---------------------------------------------------------------------------
;; The view's own files

(defn write-state! [dir st]
  (let [f (io/file dir state-path)]
    (io/make-parents f)
    (spit f (pr-str st))))

(defn read-state
  "What the view in `dir` is a view of: {:project :change :commit :branch
  :server}."
  [dir]
  (let [f (io/file dir state-path)]
    (when-not (.isFile f)
      (throw (ex-info (str "Not a view: no " state-path " (export it again)") {:dir (str dir)})))
    (edn/read-string (slurp f))))

(defn write-base! [dir es]
  (let [f (io/file dir base-path)]
    (io/make-parents f)
    (spit f (format/encode transit (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs)))))))

(defn read-base [dir] (format/decode transit (slurp (io/file dir base-path))))
