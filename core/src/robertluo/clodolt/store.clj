(ns robertluo.clodolt.store
  "The graph in Datahike: a commit's code is a *snapshot*, an immutable
  database value that `write-held!` writes and `snapshot-db` answers, to be
  queried with Datalog; `graph-of` reads the graph back from it. What one says is
  `robertluo.clodolt.things`'. See docs/data-model.md, Storage.

  A unit's tree is one value, `:unit/body`; its edges are references beside
  it, so \"who uses this var\" is a query. Snapshots share what they have in
  common: writing one costs what it changes."
  (:require [clojure.java.io :as io]
            [datahike.api :as d]
            [datahike.audit :as audit]
            [datahike.blob :as blob]
            [datahike.experimental.diff :as diff]
            [datahike.versioning :as versioning]
            [hasch.core :as hasch]
            [konserve.core :as k]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.value :as value]))

(defn- ^:impure read-blob [store id]
  (k/bget store id
          ;; bytes, where the store is in memory
          (fn [{:keys [input-stream]}] (.readAllBytes (io/input-stream input-stream)))
          {:sync? true}))

(def ^:private scratch
  "The Datahike branch snapshots are written through: `force-branch!` writes
  a value under its own id and points a branch at it. Where it points means
  nothing."
  :clodolt/snapshot)

(defn- pending
  "Snapshot `id` as value `conn` holds it, written nowhere: {:db (a
  delay) :loaded :base :blobs}; nil for one that is stored."
  [conn id]
  (get-in (value/state-of conn) [:snapshots id]))

(defn snapshot-db
  "The database value of snapshot `id`."
  [conn id]
  (or (some-> (pending conn id) :db force)
      (versioning/commit-as-db (:store @conn) id)
      (throw (ex-info (str "No snapshot " id) {:snapshot id}))))

(defn asking
  "What answers queries that take rules on code database `db`, as `rules/found`
  asks them."
  [db]
  (fn [query rules] (d/q {:query query :args [db rules]})))

(defn ^:impure memory-db
  "The database value a snapshot of graph `g` would be, in memory and in no
  project."
  [g]
  (things/check g nil)
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? false
                :max-string-length 0 :max-bytes-length 0}]
    (d/create-database config)
    (try
      (let [conn (d/connect config)]
        (try (-> @conn (d/db-with (vec things/schema))
                 (as-> db (reduce d/db-with db (map vec (things/transactions {} (things/things g {:units {} :requires {}}))))))
             (finally (d/release conn))))
      (finally (d/delete-database config)))))

;; snapshots never change: the last few loaded, or written
(defonce ^:private cache (atom {}))

(defn- remember! [id x]
  (swap! cache #(assoc (if (> (count %) 8) {} %) id x))
  x)

(defn- loaded [conn id]
  (or (:loaded (pending conn id))
      (@cache id) (remember! id (things/read-back (partial read-blob (:store @conn)) (d/datoms (snapshot-db conn id) :eavt)))))

(defn graph-of
  "The graph in snapshot `id`."
  [conn id]
  (:graph (loaded conn id)))

(defn units-of
  "The units `ids` of snapshot `id` that are in its files, {unit-id unit}: read
  by themselves, when its graph is not at hand."
  [conn id ids]
  (if-let [{:keys [units graph]} (or (:loaded (pending conn id)) (@cache id))]
    (into {} (for [uid ids :when (units uid)] [uid (get-in graph [:units uid])]))
    (let [db (snapshot-db conn id)]
      (into {} (for [uid ids
                     :let [e (:e (first (d/datoms db :avet :unit/id uid)))
                           unit (when e (d/pull db '[:unit/kind :unit/anchor :unit/body :unit/pos {:unit/file [:file/id]} {:unit/var [:var/id]}
                                                     {:unit/ns [:ns/id]} {:unit/macros [:var/id]}]
                                                e))]
                     :when (:unit/pos unit)]
                 [uid (things/unit-in uid unit)])))))

(defn code-id
  "What the code in snapshot `id` is, whoever stored it and how: a hash of
  all it says, the same on every machine."
  [conn id]
  (things/id-of-sum (if-let [p (pending conn id)]
                      (:sum (:loaded p))
                      (things/sum-in (:v (first (d/datoms (snapshot-db conn id) :aevt :code/sum)))))))

(defn- whole?
  "Whether all of database value `db`, in `store`, is there and is what its
  hash says."
  [store db]
  (try (and
        ;; its attributes, which a process that read them once has at hand: the audit
        ;; does not miss them
        (let [id (:schema-meta-key (k/get store (versioning/commit-id db) nil {:sync? true}))]
          (= id (hasch/uuid (k/get store id nil {:sync? true}))))
        (audit/ok? (audit/verify-chain db nil {:deep? true :limit 1})))
       (catch Exception _ false)))

(defn unsound
  "What of `snapshots`, ids, or of the files they hold, is not there or not
  what its hash says: a set of ids; `:log` for what holds the commits. Reads
  it all."
  [conn snapshots]
  (let [store (:store @conn)
        db-of (fn [id] (try (versioning/commit-as-db store id) (catch Exception _ nil)))
        blobs (fn [id] (map :v (some-> (db-of id) (d/datoms :aevt :asset/content))))
        bad? (fn [id] (not (some->> (db-of id) (whole? store))))
        bad (into #{} (filter bad?) (distinct snapshots))]
    (-> (into bad (remove #(try (= % (blob/blob-id (read-blob store %))) (catch Exception _ false)))
              (distinct (mapcat blobs (remove bad snapshots))))
        (cond-> (not (whole? store @conn)) (conj :log)))))

(defn told
  "What a commit says of its code, which is in snapshot `id`: {:snapshot
  :code}, and the :kinds declared in it, where there are any."
  [conn id]
  (let [kinds (keys (:kinds (graph-of conn id)))]
    (cond-> {:snapshot id :code (code-id conn id)} kinds (assoc :kinds (set kinds)))))

;; ---------------------------------------------------------------------------
;; Graph -> snapshot

(defn- ^:impure write-blobs! [conn contents]
  (let [store (:store @conn)]
    (doseq [^bytes content contents
            :let [id (blob/blob-id content)]
            :when (not (k/exists? store id {:sync? true}))]
      (k/bassoc store id content {:sync? true}))))

(defn- ^:impure write-db!
  "Writes database value `db` as a snapshot made from `base`. Answers its id."
  [conn base db]
  (versioning/force-branch! db scratch #{base})
  (versioning/commit-id (versioning/branch-as-db (:store @conn) scratch)))

(defn write-held!
  "Writes snapshot `id`, which `state` (a value's) may hold, to
  connection `conn`. Answers the id it is stored under. Within the lock of the
  database."
  [conn state id]
  (letfn [(held [id] (get-in state [:snapshots id]))]
    (if-let [{:keys [db loaded]} (held id)]
      ;; those it was made from are written as part of it
      (let [line (take-while some? (iterate (comp held :base) (held id)))]
        (write-blobs! conn (mapcat :blobs line))
        (let [stored (write-db! conn (:base (last line)) @db)]
          (remember! stored loaded)
          stored))
      id)))

(defn- holding
  "[state id]: the state of value `v` with what was `made` (`things/made`) of
  snapshot `base` as a snapshot; `base` itself when that is nothing."
  [v base {:keys [txs loaded blobs]}]
  (if-not txs
    [(value/state-of v) base]
    (let [id (random-uuid)
          ;; made only when asked for: it may never be stored
          db (delay (let [base-db (snapshot-db v base)
                          missing (remove #(contains? (d/schema base-db) (:db/ident %)) things/schema)]
                      (reduce d/db-with base-db (cond->> txs (seq missing) (cons (vec missing))))))]
      [(assoc-in (value/state-of v) [:snapshots id] {:base base :db db :blobs blobs :loaded loaded}) id])))

(defn hold
  "[state id]: the state of value `v` holding graph `g` as a snapshot made from
  snapshot `base`; nothing is written (`write-held!` does). Throws when `g` is
  not consistent."
  [v base g]
  (holding v base (things/made (loaded v base) g)))

(defn pack
  "What snapshot `id` changes from snapshot `base`, as bytes `unpacked` takes
  on another machine."
  ^bytes [conn base id]
  (things/pack (loaded conn base) (loaded conn id)))

(defn unpacked
  "[state id]: the state of value `v` holding the snapshot that `pack` (bytes)
  makes of snapshot `base`. Throws unless its `code-id` is `code`."
  [v base pack code]
  (holding v base (things/unpacked (loaded v base) pack code)))

;; ---------------------------------------------------------------------------
;; What a snapshot is, told without its graph

(defn changes
  "How snapshot `b` differs from snapshot `a`: {attribute {:added n :removed
  n}}, their sums aside. A value replaced counts on both sides. Reads only
  what differs."
  [conn a b]
  (let [{:keys [added removed]} (update-vals (diff/diff (snapshot-db conn a) (snapshot-db conn b))
                                              (fn [datoms] (remove #(contains? #{:code/key :code/sum} (:a %)) datoms)))
        count-by (fn [side datoms] (update-vals (group-by :a datoms) #(hash-map side (count %))))]
    (merge-with merge
                (update-vals (group-by :a (concat added removed)) (constantly {:added 0 :removed 0}))
                (count-by :added added) (count-by :removed removed))))

(defn- facts "What number `e` holds in `db`: [[attribute value]]." [db e]
  (map (juxt :a :v) (d/datoms db :eavt e)))

(defn touched
  "What snapshot `b` may differ from snapshot `a` in, as `things/touched` has it. Reads
  only what differs."
  [conn a b]
  (let [;; Datahike asks for the older first; which of them is a's says nothing here
        [was is] (sort-by :max-tx (map (partial snapshot-db conn) [a b]))]
    (things/touched (diff/diff was is) (partial facts was) (partial facts is))))

(defn says
  "What the thing with `id`, of a kind the project declares, holds in snapshot `s`:
  [[attribute value]], a reference as the id it is to; nil when it is not there."
  [conn s id]
  (let [db (snapshot-db conn s)]
    (when-let [e (some #(:e (first (d/datoms db :avet % id))) (filter kinds/own-id? (keys (:schema db))))]
      (for [[a v] (facts db e)]
        [a (if (= :db.type/ref (:db/valueType (get (:schema db) a)))
             (some (fn [[a v]] (when (or (= "id" (name a)) (= :asset/path a)) v)) (facts db v))
             v)]))))

(defonce ^:private conflicted (atom {}))

(defn conflicts?
  "Whether the code in snapshot `id` holds open conflicts."
  [conn id]
  (let [known @conflicted]
    (cond
      (contains? known id) (known id)
      (pending conn id) (boolean (seq (:conflicts (graph-of conn id))))
      :else
      (let [x (boolean (seq (d/datoms (snapshot-db conn id) :aevt :conflict/id)))]
        (swap! conflicted #(assoc (if (> (count %) 10000) {} %) id x))
        x))))
