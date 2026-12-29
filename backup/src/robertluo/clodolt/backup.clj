(ns robertluo.clodolt.backup
  "Backups: points in time a project can be made anew from (docs/backup.md).

  A place, a directory, holds those of many projects: `PLACE/points/ID.edn` says
  what a point is, `PLACE/stores/STORE/` has the files its project was kept in,
  shared by all the points of one. Such a file never changes, so it is copied
  once, and nothing is locked meanwhile; a point is written when all it needs is there.

    (transact place [[:backups nil {:backup/of (clodolt/db conn)}]])
    (points place)
    (clodolt/connect {:database \"again\" :from (source place id)})"
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt])
  (:import (java.io File)
           (java.nio.file CopyOption Files StandardCopyOption)
           (java.time Instant ZoneOffset)
           (java.time.format DateTimeFormatter)
           (java.util Date)))

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

;; ---------------------------------------------------------------------------
;; What is to be done

(defn- stamp [^Date at]
  (.format (.withZone (DateTimeFormatter/ofPattern "yyyyMMdd-HHmmss-SSS") ZoneOffset/UTC) (Instant/ofEpochMilli (.getTime at))))

(defn point
  "The point that project `name`, kept as `stored` says (`clodolt/stored`), is at `at`."
  {:examples '{["demo" {:id 1 :commit 2 :files {}} #inst "2026-12-29T08:01:02.003"]
               {:backup/id "demo-20261229-080102-003" :backup/name "demo" :backup/at #inst "2026-12-29T08:01:02.003" :backup/store 1 :backup/commit 2}}}
  [name {:keys [id commit]} at]
  {:backup/id (str name "-" (stamp at)) :backup/name name :backup/at at :backup/store id :backup/commit commit})

(defn lacking
  "The names in `here`, {name size}, that `there` has not, or not whole."
  {:examples {[{"a" 1 "b" 2 "c" 3} {"a" 1 "b" 1}] ["b" "c"]}}
  [here there]
  (vec (sort (for [[n size] here :when (not= size (there n))] n))))

(defn in-order
  "`points`, the newest first."
  {:examples '{[[{:backup/id "a" :backup/at #inst "2026-01-01"} {:backup/id "b" :backup/at #inst "2026-01-02"}]]
               [{:backup/id "b" :backup/at #inst "2026-01-02"} {:backup/id "a" :backup/at #inst "2026-01-01"}]}}
  [points]
  (vec (sort-by (juxt :backup/at :backup/id) #(compare %2 %1) points)))

(defn wanted
  "`{:backup point :steps}`: what makes `new` a point, `points` being there, of files
  `here`, {name size}, those `there` being copied: [[:copy name] … [:point new]]. A
  project that is as it was at its last point has that one, and nothing is to be done."
  {:examples '{[[] {:backup/store 1 :backup/commit 2 :backup/name "d"} {"a" 1 "b" 1} {"a" 1}]
               {:backup {:backup/store 1 :backup/commit 2 :backup/name "d"} :steps [[:copy "b"] [:point {:backup/store 1 :backup/commit 2 :backup/name "d"}]]}
               [[{:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2 :backup/name "d"}] {:backup/id "y" :backup/store 1 :backup/commit 2 :backup/name "d"} {"a" 1} {"a" 1}]
               {:backup {:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2 :backup/name "d"} :steps []}}}
  [points new here there]
  (let [same (juxt :backup/store :backup/commit :backup/name)
        last-one (first (in-order (filter #(= (:backup/store new) (:backup/store %)) points)))]
    (if (and last-one (= (same new) (same last-one)))
      {:backup last-one :steps []}
      {:backup new :steps (conj (mapv #(vector :copy %) (lacking here there)) [:point new])})))

(defn the-point
  "That of `points` whose id is `id`, or starts so."
  {:examples {[[{:backup/id "a-1"} {:backup/id "b-1"}] "b"] {:backup/id "b-1"}
              [[{:backup/id "a"} {:backup/id "a-1"}] "a"] {:backup/id "a"}}}
  [points id]
  (let [[p & more] (or (seq (filter #(= id (:backup/id %)) points)) (filter #(str/starts-with? (:backup/id %) id) points))]
    (cond more (refuse :invalid-mutation "More than one backup is " id "…: " (str/join ", " (map :backup/id (cons p more))))
          p p
          :else (refuse :not-found "No backup " id))))

(defn asked
  "The value to be backed up, `effects` being the one there may be."
  {:examples {[[[:backups nil {:backup/of 1}]]] 1}}
  [effects]
  (let [[[k q {:backup/keys [of] :as v}] & more] (when (sequential? effects) effects)]
    (if (and (= :backups k) (nil? q) of (= 1 (count v)) (not more))
      of
      (refuse :invalid-mutation "A place takes one effect, [:backups nil {:backup/of db}]"))))

;; ---------------------------------------------------------------------------
;; Doing it

(defn- points-in ^File [place] (io/file place "points"))
(defn- store-in ^File [place id] (io/file place "stores" (str id)))

(defn- files-in [^File dir] (into {} (map (juxt File/.getName identity)) (.listFiles dir)))
(defn- sizes [files] (update-vals files File/.length))

(defn- ^:impure put!
  "Has `(write file)` write what is to be `to`, which is there whole or not at all."
  [^File to write]
  (io/make-parents to)
  (let [part (io/file (str to ".part"))]
    (write part)
    (Files/move (.toPath part) (.toPath to) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))))

(defn- ^:impure step! [place store files [what x]]
  (case what
    :copy (put! (io/file store x) #(io/copy (files x) %))
    :point (put! (io/file (points-in place) (str (:backup/id x) ".edn")) #(spit % (binding [*print-length* nil, *print-namespace-maps* false] (pr-str x))))))

(defn points
  "The points in directory `place`, the newest first: [{:backup/id :backup/name
  :backup/at :backup/store :backup/commit}]."
  [place]
  (in-order (for [[n file] (files-in (points-in place)) :when (str/ends-with? n ".edn")] (edn/read-string (slurp file)))))

(defn transact
  "Does the one effect in `effects` to directory `place`, made when missing:
  `[:backups nil {:backup/of db}]`, `db` a project's value, as `clodolt/db` answers it.
  Answers {:backup point :copied n}, how many files were new; the last point,
  when the project is as it was then. The project may be written to meanwhile."
  [place effects]
  (let [db (asked effects), {:keys [id files] :as stored} (clodolt/stored db)
        store (store-in place id)
        {:keys [backup steps]} (wanted (points place) (point (:name db) stored (Date.)) (sizes files) (sizes (files-in store)))]
    (run! (partial step! place store files) steps)
    {:backup backup :copied (count (filter #(= :copy (first %)) steps))}))

(defn source
  "The point `id` (or what it starts with) in directory `place` as `clodolt/connect`
  takes it, `:from`."
  [place id]
  (let [{:backup/keys [store commit]} (the-point (points place) id)]
    {:commit commit :files (files-in (store-in place store))}))
