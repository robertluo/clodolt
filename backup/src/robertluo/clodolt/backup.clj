(ns robertluo.clodolt.backup
  "Backups: points in time a project can be made anew from (docs/backup.md).

  A place, a directory, holds those of many projects, and of servers: `PLACE/points/ID.edn` says
  what a point is, `PLACE/stores/STORE/` has the files its project was kept in,
  shared by all the points of one. Such a file never changes, so it is copied
  once, and nothing is locked meanwhile; a point is written when all it needs is there.

    (transact place [[:backups nil {:backup/of (clodolt/db conn)}]])
    (points place)
    (clodolt/connect {:database \"again\" :from (source place id)})

  A place may be elsewhere: a connection to a server that holds one, as
  `collections` has it. What is asked of either is the same (`at`)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt])
  (:import (java.io File)
           (java.nio.file CopyOption Files StandardCopyOption)
           (java.time Instant ZoneOffset)
           (java.time.format DateTimeFormatter)
           (java.util Date)
           (java.util.concurrent Executors ThreadFactory TimeUnit)))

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

(def ^:private at-once "How many bytes, and files, go at one time." [4000000 1000])

(defn batches
  "The names `ns` in order, each so many together that their `sizes` are at most
  `most` bytes, and they `many`; one that is larger goes by itself."
  {:examples {[{"a" 3 "b" 3 "c" 9 "d" 1 "e" 1 "f" 1} ["a" "b" "c" "d" "e" "f"] [6 2]] [["a" "b"] ["c"] ["d" "e"] ["f"]]
              [{} [] [1 1]] []}}
  [sizes ns [most many]]
  (first (reduce (fn [[out total] n]
                   (let [size (sizes n), so-far (peek out)]
                     (if (and so-far (<= (+ total size) most) (< (count so-far) many))
                       [(conj (pop out) (conj so-far n)) (+ total size)]
                       [(conj out [n]) size])))
                 [[] 0] ns)))

(defn- as-it-was "What `point` is of, whenever it was taken." [point] (dissoc point :backup/id :backup/at))

(defn look
  "What is to be done when a server is found to be `now`, at `ms`, by
  `state`, what was seen before: {:done, as it was at its last point, :seen,
  last time, :since, when it was first found to differ}. Answers it as it is
  then, `:due?` when a point is to be made: work paused, nothing being new
  since last time, or has gone on for `at-most` ms."
  {:examples {[{:done 1} 1 0 9] {:done 1}
              [{:done 1} 2 5 9] {:done 1 :seen 2 :since 5}
              [{:done 1 :seen 2 :since 5} 3 6 9] {:done 1 :seen 3 :since 5}
              [{:done 1 :seen 3 :since 5} 3 7 9] {:done 1 :seen 3 :since 5 :due? true}
              [{:done 1 :seen 3 :since 5} 4 14 9] {:done 1 :seen 4 :since 5 :due? true}
              [{:done 1 :seen 3 :since 5} 1 7 9] {:done 1}}}
  [{:keys [done seen since]} now ms at-most]
  (let [since (or since ms)]
    (cond-> {:done done}
      (not= done now) (assoc :seen now :since since)
      (and (not= done now) (or (= seen now) (<= at-most (- ms since)))) (assoc :due? true))))

(defn wanted
  "`{:backup point :steps}`: what makes `new` a point, `points` being there,
  of files `here`, {store {name size}}, those `there` being copied: [[:copy
  store names] … [:point new]]. What is as it was at its last point has that
  one, and one that is there is there: nothing is to be done."
  {:examples '{[[] {:backup/store 1 :backup/commit 2 :backup/name "d"} {1 {"a" 1 "b" 1}} {1 {"a" 1}}]
               {:backup {:backup/store 1 :backup/commit 2 :backup/name "d"}
                :steps [[:copy 1 ["b"]] [:point {:backup/store 1 :backup/commit 2 :backup/name "d"}]]}
               [[{:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2}] {:backup/id "y" :backup/store 1 :backup/commit 2} {1 {"a" 1}} {1 {"a" 1}}]
               {:backup {:backup/id "x" :backup/at 5 :backup/store 1 :backup/commit 2} :steps []}}}
  [points new here there]
  (let [of-it (filter #(= (:backup/store new) (:backup/store %)) points)
        had (or (first (filter #(= (:backup/id new) (:backup/id %)) of-it))
                (first (filter #(= (as-it-was new) (as-it-was %)) (take 1 (in-order of-it)))))]
    (if had
      {:backup had :steps []}
      {:backup new
       :steps (conj (vec (for [[store sizes] (sort-by (comp str key) here), names (batches sizes (lacking sizes (get there store {})) at-once)]
                           [:copy store names]))
                    [:point new])})))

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

(defn stores-of
  "The stores that `point` is in."
  {:examples {[{:backup/store 1 :backup/projects {"d" {:backup/store 2}}}] #{1 2}}}
  [{:backup/keys [store projects]}]
  (into #{store} (map :backup/store) (vals projects)))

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
  "What is to be backed up, `effects` being the one there may be: {:backup/of
  x}, or {:backup/from place :backup/id id}, a point of another place."
  {:examples {[[[:backups nil {:backup/of 1}]]] {:backup/of 1}
              [[[:backups nil {:backup/from 1 :backup/id "a"}]]] {:backup/from 1 :backup/id "a"}}}
  [effects]
  (let [[[k q v] & more] (when (sequential? effects) effects)]
    (if (and (= :backups k) (nil? q) (map? v) (#{#{:backup/of} #{:backup/from :backup/id}} (set (keys v))) (every? some? (vals v)) (not more))
      v
      (refuse :invalid-mutation "A place takes one effect, [:backups nil {:backup/of db}] or {:backup/from place :backup/id id}"))))

;; ---------------------------------------------------------------------------
;; What a place elsewhere is asked

(def ^:private a-point
  (let [of [[:backup/name :string] [:backup/store :uuid] [:backup/commit :uuid]]]
    (into [:map {:closed true} [:backup/id [:re "^[a-z][a-z0-9_-]*-[0-9]{8}-[0-9]{6}-[0-9]{3}$"]] [:backup/at inst?]
           [:backup/projects {:optional true} [:map-of :string (into [:map {:closed true}] of)]]]
          of)))

(def ^:private a-name "A file's: it leads nowhere else." [:re "^[0-9a-f-]{36}\\.ksv$"])

(def ^:private schemas
  {:backups [:or [:vector a-point]
             [:map-of [:orn [:create [:tuple :nil a-point]]] a-point]]
   :backup-files [:map-of [:orn
                           [:sizes [:map {:closed true} [:backup/store :uuid]]]
                           [:read [:map {:closed true} [:backup/store :uuid] [:backup/files [:vector a-name]]]]
                           [:create [:tuple :nil [:map {:closed true} [:backup/store :uuid] [:backup/files [:map-of a-name bytes?]]]]]]
                  [:or [:map-of a-name :int] [:map-of a-name bytes?]]]})

;; ---------------------------------------------------------------------------
;; Doing it

(defn- points-in ^File [place] (io/file place "points"))
(defn- store-in ^File [place id] (io/file place "stores" (str id)))

(defn- files-in [^File dir] (into {} (map (juxt File/.getName identity)) (.listFiles dir)))
(defn- sizes [files] (update-vals files File/.length))
(defn- bytes-of [files names] (into {} (for [n names] [n (Files/readAllBytes (.toPath ^File (files n)))])))

(defn- ^:impure put!
  "Has `(write file)` write what is to be `to`, which is there whole or not
  at all."
  [^File to write]
  (io/make-parents to)
  (let [part (io/file (str to ".part"))]
    (write part)
    (Files/move (.toPath part) (.toPath to) (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))))

(defn- directory
  "The place in directory `dir`: {:points :sizes :read :write :add}, functions."
  [dir]
  {:points (fn [] (in-order (for [[n file] (files-in (points-in dir)) :when (str/ends-with? n ".edn")] (edn/read-string (slurp file)))))
   :sizes (fn [store] (sizes (files-in (store-in dir store))))
   :read (fn [store names] (bytes-of (files-in (store-in dir store)) names))
   :write (fn [store contents] (doseq [[n content] contents] (put! (io/file (store-in dir store) n) #(io/copy content %))))
   :add (fn [point] (put! (io/file (points-in dir) (str (:backup/id point) ".edn"))
                          #(spit % (binding [*print-length* nil, *print-namespace-maps* false] (pr-str point)))))})

(defn- ask
  "What the server at `conn`, which holds a place, answers for `query` of
  `collection`."
  [conn collection query]
  (let [{[{:keys [code reason]}] :errors :as r}
        (try (clodolt/pull conn {collection query})
             (catch java.io.IOException e (refuse :not-found "No answer from " (:url (:server conn)) " (" (.getSimpleName (class e)) ")")))]
    (cond (= :schema-violation code) (refuse :forbidden "The server there takes no backups, or not from you: `serve --takes-backups` does, from its admin")
          code (refuse code reason)
          :else ('r r))))

(defn- elsewhere
  "The place that the server at `conn` holds, like `directory`."
  [conn]
  {:points (fn [] (in-order (ask conn :backups '?r)))
   :sizes (fn [store] (ask conn :backup-files {{:backup/store store} '?r}))
   :read (fn [store names] (ask conn :backup-files {{:backup/store store :backup/files (vec names)} '?r}))
   :write (fn [store contents] (ask conn :backup-files {[nil {:backup/store store :backup/files contents}] '?r}))
   :add (fn [point] (ask conn :backups {[nil point] '?r}))})

(defn- at "The place `x` is: a directory, or what a server holds." [x] (if (:server x) (elsewhere x) (directory x)))

(defn points
  "The points in `place`, the newest first: [{:backup/id :backup/name
  :backup/at :backup/store :backup/commit}], a server's with
  `:backup/projects`, {database {:backup/name :backup/store :backup/commit}}."
  [place]
  ((:points (at place))))

(defn point-at
  "The point in `place` whose id is `id`, or starts so."
  [place id]
  (the-point (points place) id))

(defn- told
  "What is to be backed up, as `asked`: {:point :here :read}, `:here` {store
  {name size}}."
  [{:backup/keys [of from id]}]
  (if of
    (let [stored (clodolt/stored of), files (stores stored)]
      {:point (point (:name of) stored (Date.)) :here (update-vals files sizes) :read (fn [store names] (bytes-of (files store) names))})
    (let [{:keys [sizes read]} (at from), point (point-at from id)]
      {:point point :here (into {} (for [s (stores-of point)] [s (sizes s)])) :read read})))

(defn transact
  "Does the one effect in `effects` to `place`, a directory, made when
  missing, or a connection to a server that takes backups:

  - `[:backups nil {:backup/of x}]`, `x` a project's value, as `clodolt/db`
    answers it, or the connection to a server here, for its registry and all
    its projects. What is backed up may be written to meanwhile;
  - `[:backups nil {:backup/from other :backup/id id}]`: a point of another place.

  Answers {:backup point :copied n}, how many files were new; the last point,
  when all is as it was then."
  [place effects]
  (let [{new :point :keys [here read]} (told (asked effects))
        {:keys [points sizes write add]} (at place)
        {:keys [backup steps]} (wanted (points) new here (into {} (for [s (keys here)] [s (sizes s)])))]
    (doseq [[what x names] steps]
      (case what
        :copy (write x (read x names))
        :point (add x)))
    {:backup backup :copied (count (mapcat #(when (= :copy (first %)) (peek %)) steps))}))

(defn source
  "The point `id` (or what it starts with) in directory `place` as
  `clodolt/connect` takes it, `:from`, and `clodolt/unsound`; with `project`,
  that one's of a server's. A point elsewhere is brought to a directory first."
  ([place id] (source place id nil))
  ([place id project]
   (when (:server place) (refuse :forbidden "Bring the backup to a directory first ({:backup/from place :backup/id id})"))
   (as-stored (cond-> (point-at place id) project (one-project project)) (comp files-in (partial store-in place)))))

;; ---------------------------------------------------------------------------
;; By itself

(defn- there!
  "Throws unless `place` is there, with its points if it `had` some: a disk
  that is not there is not to be taken for a new place. One elsewhere says so
  itself."
  [place had]
  (when-not (or (:server place) (.isDirectory ^File (if had (points-in place) (io/file place))))
    (refuse :not-found "Backups go to " place ", which is not there")))

(defn collections
  "What a server that takes backups holds, in directory `dir`, which is to be
  there: for `clodolt/connect`, `:server-collections`."
  [dir]
  (let [{:keys [points sizes read write add]} (directory dir)]
    (there! dir false)
    {:backups {:schema (:backups schemas)
               :read (fn [_] (there! dir false) (points))
               :write (fn [_ point] (there! dir false) (add point) point)}
     :backup-files {:schema (:backup-files schemas)
                    :read (fn [{:backup/keys [store files]}] (there! dir false) (if files (read store files) (sizes store)))
                    :write (fn [_ {:backup/keys [store files]}] (there! dir false) (write store files) (update-vals files alength))}}))

(defn- ^:impure look!
  "One look at `server`; answers the state after it, as `look` has it."
  [server place at-most tell {:keys [done failed] :as state}]
  (try
    (there! place done)
    (let [now (as-it-was (point nil (clodolt/stored server) (Date.)))
          {:keys [due?] :as state} (look state now (System/currentTimeMillis) at-most)]
      (if due?
        (let [{:keys [backup] :as made} (transact place [[:backups nil {:backup/of server}]])]
          (tell made)
          {:done (as-it-was backup)})
        state))
    (catch Exception e
      (let [message (or (ex-message e) (str (class e)))]
        ;; once, not each time it is tried
        (when (not= failed message) (tell {:failed message}))
        (assoc state :failed message)))))

(defn keep-up
  "Backs up `server`, a connection to one here, to `place`, a directory,
  which is to be there, or a server that takes backups, from now on: when it
  changed, once nothing more did for `:every-ms` (a minute), and at the
  latest `:at-most-ms` (an hour) after. `:tell` is called with each backup,
  as `transact` answers it, or {:failed message}; it is tried again. Answers
  a function that ends it."
  [server place {:keys [every-ms at-most-ms tell] :or {every-ms 60000 at-most-ms 3600000 tell (constantly nil)}}]
  (there! place false)
  (let [{:keys [id]} (clodolt/stored server) ; refused here, when it is not the asker's to have
        state (atom {:done (some-> (first (filter #(= id (:backup/store %)) (points place))) as-it-was)})
        timer (Executors/newSingleThreadScheduledExecutor
               (reify ThreadFactory (newThread [_ r] (doto (Thread. r "clodolt-backup") (.setDaemon true)))))]
    (.scheduleWithFixedDelay timer (fn [] (reset! state (look! server place at-most-ms tell @state)))
                             (long every-ms) (long every-ms) TimeUnit/MILLISECONDS)
    (fn [] (.shutdown timer) (.awaitTermination timer 60 TimeUnit/SECONDS) nil)))
