(ns robertluo.clodolt.backup
  "Backups: points in time a project can be made anew from (docs/backup.md).

  A place, a directory, holds those of many projects, and of servers: `PLACE/points/ID.edn` says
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
  "The point that what is kept as `stored` says (`clodolt/stored`) is at
  `at`: project `name`, or a server, which has `:backup/projects`."
  {:examples '{["demo" {:id 1 :commit 2 :files {}} #inst "2026-12-29T08:01:02.003"]
               {:backup/id "demo-20261229-080102-003" :backup/name "demo" :backup/at #inst "2026-12-29T08:01:02.003" :backup/store 1 :backup/commit 2}
               ["x" {:id 1 :commit 2 :files {} :database "reg" :projects {"d" {:id 3 :commit 4 :project "p" :files {}}}} #inst "2026-12-29T08:01:02.003"]
               {:backup/id "server-20261229-080102-003" :backup/name "reg" :backup/at #inst "2026-12-29T08:01:02.003" :backup/store 1 :backup/commit 2
                :backup/projects {"d" {:backup/name "p" :backup/store 3 :backup/commit 4}}}}}
  [name {:keys [id commit database projects]} at]
  (cond-> {:backup/id (str (if projects "server" name) "-" (stamp at)) :backup/name (if projects database name)
           :backup/at at :backup/store id :backup/commit commit}
    projects (assoc :backup/projects (into {} (for [[db {:keys [id commit project]}] projects]
                                                [db {:backup/name project :backup/store id :backup/commit commit}])))))

(defn stores
  "The files that `stored` names, by the store they are in: {store {name file}}."
  {:examples {[{:id 1 :files {"a" 1} :projects {"d" {:id 2 :files {"b" 2}}}}] {1 {"a" 1} 2 {"b" 2}}}}
  [{:keys [projects] :as stored}]
  (into {} (map (juxt :id :files)) (cons stored (vals projects))))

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
  "`{:backup point :steps}`: what makes `new` a point, `points` being there,
  of files `here`, {store {name size}}, those `there` being copied: [[:copy
  store name] … [:point new]]. What is as it was at its last point has that
  one, and nothing is to be done."
  {:examples '{[[] {:backup/store 1 :backup/commit 2 :backup/name "d"} {1 {"a" 1 "b" 1}} {1 {"a" 1}}]
               {:backup {:backup/store 1 :backup/commit 2 :backup/name "d"} :steps [[:copy 1 "b"] [:point {:backup/store 1 :backup/commit 2 :backup/name "d"}]]}
               [[{:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2 :backup/name "d"}] {:backup/id "y" :backup/store 1 :backup/commit 2 :backup/name "d"} {1 {"a" 1}} {1 {"a" 1}}]
               {:backup {:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2 :backup/name "d"} :steps []}}}
  [points new here there]
  (let [what #(dissoc % :backup/id :backup/at)
        last-one (first (in-order (filter #(= (:backup/store new) (:backup/store %)) points)))]
    (if (and last-one (= (what new) (what last-one)))
      {:backup last-one :steps []}
      {:backup new :steps (conj (vec (for [[store files] (sort-by (comp str key) here), n (lacking files (get there store {}))] [:copy store n])) [:point new])})))

(defn the-point
  "That of `points` whose id is `id`, or starts so; for a name alone,
  `server` or a project's, its newest."
  {:examples {[[{:backup/id "a-1"} {:backup/id "b-1"}] "b-"] {:backup/id "b-1"}
              [[{:backup/id "a"} {:backup/id "a-1"}] "a"] {:backup/id "a"}
              [[{:backup/id "a-20260101-000000-000" :backup/at 1} {:backup/id "a-20260102-000000-000" :backup/at 2} {:backup/id "a-b-20260103-000000-000" :backup/at 3}] "a"]
              {:backup/id "a-20260102-000000-000" :backup/at 2}}}
  [points id]
  (let [having (fn [f] (seq (filter #(f (:backup/id %)) points)))
        [p & more] (or (having #{id})
                       (some-> (having #(= id (second (re-matches #"(.+)-\d{8}-\d{6}-\d{3}" %)))) in-order (subvec 0 1))
                       (having #(str/starts-with? % id)))]
    (cond more (refuse :invalid-mutation "More than one backup is " id "…: " (str/join ", " (map :backup/id (cons p more))))
          p p
          :else (refuse :not-found "No backup " id))))

(defn one-project
  "What of `point`, a server's, is the project called `project`: a point of it. A
  project's point is its own."
  {:examples {[{:backup/id "s" :backup/projects {"d" {:backup/name "p" :backup/store 3}}} "p"] {:backup/name "p" :backup/store 3}
              [{:backup/id "x" :backup/name "p"} "p"] {:backup/id "x" :backup/name "p"}}}
  [{:backup/keys [id name projects] :as point} project]
  (or (if projects (first (filter #(= project (:backup/name %)) (vals projects))) (when (= name project) point))
      (refuse :not-found "Backup " id " has no project " project)))

(defn as-stored
  "`point` as `clodolt/stored` told it, `(files store)` being what is there
  of a store."
  {:examples '{[{:backup/commit 2 :backup/store 1 :backup/name "r" :backup/projects {"d" {:backup/name "p" :backup/store 3 :backup/commit 4}}} {1 :a 3 :b}]
               {:commit 2 :files :a :database "r" :projects {"d" {:commit 4 :files :b :project "p"}}}
               [{:backup/commit 2 :backup/store 1 :backup/name "p"} {1 :a}] {:commit 2 :files :a}}}
  [{:backup/keys [commit store name projects]} files]
  (cond-> {:commit commit :files (files store)}
    projects (assoc :database name :projects (into {} (for [[db {:backup/keys [commit store name]}] projects] [db {:commit commit :files (files store) :project name}])))))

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
  "Has `(write file)` write what is to be `to`, which is there whole or not
  at all."
  [^File to write]
  (io/make-parents to)
  (let [part (io/file (str to ".part"))]
    (write part)
    (Files/move (.toPath part) (.toPath to) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))))

(defn- ^:impure step! [place files [what x n]]
  (case what
    :copy (put! (io/file (store-in place x) n) #(io/copy (get-in files [x n]) %))
    :point (put! (io/file (points-in place) (str (:backup/id x) ".edn")) #(spit % (binding [*print-length* nil, *print-namespace-maps* false] (pr-str x))))))

(defn points
  "The points in directory `place`, the newest first: [{:backup/id
  :backup/name :backup/at :backup/store :backup/commit}], a server's with
  `:backup/projects`, {database {:backup/name :backup/store :backup/commit}}."
  [place]
  (in-order (for [[n file] (files-in (points-in place)) :when (str/ends-with? n ".edn")] (edn/read-string (slurp file)))))

(defn point-at
  "The point in directory `place` whose id is `id`, or starts so."
  [place id]
  (the-point (points place) id))

(defn transact
  "Does the one effect in `effects` to directory `place`, made when missing:
  `[:backups nil {:backup/of x}]`, `x` a project's value, as `clodolt/db`
  answers it, or the connection to a server here, for its registry and all
  its projects. Answers {:backup point :copied n}, how many files were new;
  the last point, when all is as it was then. What is backed up may be
  written to meanwhile."
  [place effects]
  (let [x (asked effects), stored (clodolt/stored x), files (stores stored)
        there (into {} (for [id (keys files)] [id (sizes (files-in (store-in place id)))]))
        {:keys [backup steps]} (wanted (points place) (point (:name x) stored (Date.)) (update-vals files sizes) there)]
    (run! (partial step! place files) steps)
    {:backup backup :copied (count (filter #(= :copy (first %)) steps))}))

(defn source
  "The point `id` (or what it starts with) in directory `place` as
  `clodolt/connect` takes it, `:from`, and `clodolt/unsound`; with `project`,
  that one's of a server's."
  ([place id] (as-stored (point-at place id) (comp files-in (partial store-in place))))
  ([place id project] (as-stored (one-project (point-at place id) project) (comp files-in (partial store-in place)))))
