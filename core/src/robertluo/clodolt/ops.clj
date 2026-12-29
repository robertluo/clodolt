(ns robertluo.clodolt.ops
  "Commits, branches and the operation log in a project's database: read as the
  state `robertluo.clodolt.changes` works on, and written from it. What an
  operation makes of the state is one Datahike transaction, so it happens
  whole or not at all. No logic is here: that is `changes`."
  (:require [clojure.edn :as edn]
            [datahike.api :as d]
            [datahike.versioning :as versioning]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.value :as value])
  (:import (java.util Date)))

(def ^:private schema
  (for [[ident type & flags]
        [[:commit/id :string :id]
         [:commit/code :string]          ; its code, by what it says (store/code-id),
         [:commit/snapshot :uuid]        ; and where this database holds it
         [:commit/kinds :keyword :many]  ; the kinds declared in it (kinds.clj)
         [:commit/parent :ref]           ; its first parent,
         [:commit/merged :ref]           ; and a merge's second
         [:commit/change :string :index] [:commit/description :string]
         [:commit/author :string] [:commit/email :string] [:commit/date :instant]

         [:branch/name :string :id] [:branch/commit :ref]

         [:op/id :string :id] [:op/seq :long :index] [:op/kind :keyword] [:op/description :string]
         [:op/user :string] [:op/time :instant]
         [:op/undoes :ref] [:op/restores :ref]
         [:op/change :string]            ; the change it is about, when one
         [:op/moves :ref :many :component]
         [:move/branch :string] [:move/from :ref] [:move/to :ref]

         ;; the project's own, outside its history: its directory, its test command
         [:setting/name :keyword :id] [:setting/value :string]]
        :let [flags (set flags)]]
    (cond-> {:db/ident ident
             :db/valueType (keyword "db.type" (name type))
             :db/cardinality (if (flags :many) :db.cardinality/many :db.cardinality/one)}
      (flags :id) (assoc :db/unique :db.unique/identity)
      (flags :index) (assoc :db/index true)
      (flags :component) (assoc :db/isComponent true))))

;; ---------------------------------------------------------------------------
;; What is stored

(defn- read-commits [db]
  (into {} (for [c (d/q '[:find [(pull ?c [:db/id * {:commit/parent [:commit/id] :commit/merged [:commit/id]}]) ...]
                          :where [?c :commit/id]] db)]
             [(:commit/id c)
              (cond-> {:commit (:commit/id c) :at (:db/id c) :code (:commit/code c) :snapshot (:commit/snapshot c)
               :parents (into [] (keep :commit/id) [(:commit/parent c) (:commit/merged c)])
               :change (:commit/change c) :description (:commit/description c)
               :author (:commit/author c) :email (:commit/email c) :date (:commit/date c)}
                (:commit/kinds c) (assoc :kinds (set (:commit/kinds c))))])))

(defn- read-heads [db]
  (into (sorted-map) (d/q '[:find ?n ?h :where [?b :branch/name ?n] [?b :branch/commit ?c] [?c :commit/id ?h]] db)))

(defn- read-ops
  "The operations, newest first, each with where the branches were after it."
  [db heads]
  (let [ops (sort-by (comp - :op/seq)
                     (d/q '[:find [(pull ?o [* {:op/undoes [:op/id] :op/restores [:op/id]
                                                :op/moves [:move/branch {:move/from [:commit/id] :move/to [:commit/id]}]}]) ...]
                            :where [?o :op/id]] db))]
    (loop [[o & more] ops, heads heads, out []]
      (if-not o
        out
        (let [changes (vec (sort-by first (map (fn [m] [(:move/branch m) (get-in m [:move/from :commit/id])
                                                        (get-in m [:move/to :commit/id])])
                                               (:op/moves o))))]
          (recur more (changes/before-moves heads changes)
                 (conj out {:id (:op/id o) :kind (:op/kind o) :description (:op/description o)
                            :user (:op/user o) :time (some-> ^Date (:op/time o) .toInstant)
                            :heads heads :changes changes
                            :undoes (get-in o [:op/undoes :op/id]) :restores (get-in o [:op/restores :op/id])
                            :change (:op/change o)})))))))

;; connection -> [transaction, what it left], read when asked for
(defonce ^:private stored (java.util.Collections/synchronizedMap (java.util.WeakHashMap.)))

(defn- stored-in
  "What `db`, the database at `conn`, holds: {:heads :commits :ops}, delays."
  [conn db]
  (let [[tx state] (.get ^java.util.Map stored conn)]
    (if (= tx (:max-tx db))
      state
      (let [heads (delay (read-heads db))
            state {:heads heads :commits (delay (read-commits db)) :ops (delay (read-ops db @heads))}]
        (.put ^java.util.Map stored conn [(:max-tx db) state])
        state))))

(defn- current
  "What there is now: {:heads :commits :ops}, each perhaps a delay."
  [conn]
  (or (value/state-of conn) (stored-in conn @conn)))

(defn value
  "The project database at `conn` as it is now, a value: what reads one takes
  it for `conn`."
  [conn]
  (if (value/value? conn) conn (let [db @conn] (value/->Value db (stored-in conn db)))))

(defn state
  "What `changes` reads of the database at `conn`, or of a value."
  [conn]
  (current conn))

(defn heads
  "Where every branch of the database at `conn` is: {branch commit}."
  [conn]
  (changes/heads (current conn)))

(defn commit
  "Commit `id`, whether a branch reaches it or not, or nil: {:commit :code
  :snapshot :parents :change :description :author :email :date}, and `:at`, a
  number greater for one that got here later."
  [conn id]
  (changes/commit (current conn) id))

(defn versions
  "The commits change `change` has had here, whether a branch reaches them or
  not, in the order they got here."
  [conn change]
  (changes/versions (current conn) change))

;; ---------------------------------------------------------------------------
;; Settings

(defn settings
  "The settings of the database at `conn`, which no operation records and
  undo does not touch: {name value}, keywords to EDN values."
  [conn]
  (into {} (remove (comp nil? val))
        (merge (into {} (map (fn [[k v]] [k (edn/read-string v)]))
                     (d/q '[:find ?k ?v :where [?s :setting/name ?k] [?s :setting/value ?v]] @conn))
               (:settings (value/state-of conn)))))

(defn remotes
  "The remotes of the project at `conn`: {name {:url :project}}."
  [conn]
  (or (:remotes (settings conn)) {}))

(defn- setting-tx [conn k v]
  (cond
    (some? v) [{:setting/name k :setting/value (pr-str v)}]
    (contains? (settings conn) k) [[:db/retractEntity [:setting/name k]]]))

(defn ^:impure set-setting!
  "Sets setting `k` (a keyword) of the database at `conn` to `v`, an EDN
  value; nil removes it."
  [conn k v]
  (value/writable! conn)
  (some->> (setting-tx conn k v) (d/transact conn))
  nil)

;; ---------------------------------------------------------------------------
;; The log

(defn- user [] (System/getProperty "user.name"))

(defn- known [m] (into {} (remove (comp nil? val)) m))

(defn- commit-tx
  "Commit `c` as an entity; `at` answers how another is referred to."
  [{:keys [commit code snapshot kinds parents change description author email date]} at]
  (known {:db/id (at commit) :commit/id commit :commit/code code :commit/snapshot snapshot
          :commit/kinds (some-> (seq kinds) vec) :commit/parent (at (first parents)) :commit/merged (at (second parents))
          :commit/change change :commit/description description
          :commit/author author :commit/email email :commit/date date}))

(defn- operation-tx
  "The transaction recording operation `entry`, which took the branches from
  `before` to `after`, with those of the commits it made that they reach."
  [{:keys [id seq kind description user time undoes restores change]} before after made]
  (let [new (changes/reached made (vals after))
        at #(when % (if (contains? new %) (str "commit " %) [:commit/id %]))]
    (concat
     (map #(commit-tx % at) (vals new))
     (for [[b _ to] (changes/moves before after)]
       (if to {:branch/name b :branch/commit (at to)} [:db/retractEntity [:branch/name b]]))
     [(known {:op/id id :op/seq seq :op/kind kind :op/description description :op/user user :op/time (or time (Date.))
              :op/undoes (when undoes [:op/id undoes]) :op/restores (when restores [:op/id restores])
              :op/change change
              :op/moves (vec (for [[b from to] (changes/moves before after)]
                               (known {:move/branch b :move/from (at from) :move/to (at to)})))})])))

(defn- lacking "The attributes that `db`, made by an older CloDolt, has not." [db]
  (vec (remove #(contains? (d/schema db) (:db/ident %)) schema)))

(defn- ^:impure complete!
  "Gives the database at `conn` the attributes it lacks."
  [conn]
  (some->> (not-empty (lacking @conn)) (d/transact conn)))

(defn ^:impure keep-commits!
  "Stores the commits that `(f value state)` adds to the state of the database at
  `conn`, before any branch reaches them: no operation, since no branch moves.
  Answers whether there were any."
  [conn f]
  (value/writable! conn)
  (db/with-lock (db/name-of conn)
    #(let [v (value conn)
           s (f @v (value/state-of v))]
       (complete! conn)
       (doseq [{id :commit :as c} (sort-by :at (vals (:made s)))]
         (d/transact conn {:tx-data [(commit-tx (update c :snapshot (partial store/write-held! conn s))
                                                (fn [p] (when p (if (= id p) "commit" [:commit/id p]))))]}))
       (boolean (seq (:made s))))))

(defn- next-seq [conn] (inc (or (d/q '[:find (max ?s) . :where [_ :op/seq ?s]] @conn) 0)))

(defn log
  "The operations on the database at `conn`, newest first, at most `limit`:
  [{:id :kind :description :user :time :heads :changes :undoes :restores
  :change}]: :time an Instant, :heads where every branch is after it,
  :changes how branches moved, [[branch from to]]."
  [conn limit]
  (vec (take limit (force (:ops (current conn))))))

(defn since
  "The operations on the database at `conn` done after operation `id`,
  oldest first, as `log` answers them; with nil `id`, only the newest."
  [conn id]
  (let [ops (force (:ops (current conn)))]
    (vec (reverse (if id (take-while #(not= id (:id %)) ops) (take 1 ops))))))

;; ---------------------------------------------------------------------------
;; Values

(defn finish
  "What value `before` is with state `s`, what was done to get there one operation
  by `who`: [value operation], as `changes/finished` has it."
  [before s who description]
  (let [was (value/state-of before)
        [s op] (changes/finished was s {:id (str (random-uuid)) :time (.toInstant (Date.))
                                        :user (or who (user)) :description description})]
    [(if (identical? s was) before (value/->Value @before s)) op]))

(defn ^:impure record!
  "Makes what value `after` says so in the database at `conn`: `op` is the
  operation (as `finish` answers it), if any, that made it of `before`, the
  value of `conn` now. Its snapshots are written first; its commits, branches and
  record are one transaction. Within the lock of the database."
  [conn before after op]
  (let [{:keys [made heads settings] :as state} (value/state-of after)
        heads (force heads)
        made (update-vals (changes/reached (or made {}) (vals heads)) (fn [c] (update c :snapshot #(store/write-held! conn state %))))]
    (complete! conn)
    (d/transact conn {:tx-data (vec (concat
                                     (when op
                                       (operation-tx (assoc op :seq (next-seq conn) :time (Date/from (:time op)))
                                                     (force (:heads (value/state-of before))) heads made))
                                     (mapcat (fn [[k v]] (setting-tx conn k v)) settings)))})
    nil))

;; ---------------------------------------------------------------------------
;; Operations

(defn op!
  "Does operation `f` of `changes`, `(f database-value state)`, on behalf of user
  `who` (a name; the process's user by default), and answers its result."
  [conn who f]
  (value/writable! conn)
  (db/with-lock (db/name-of conn)
    #(let [before (value conn)
           {:keys [state result]} (changes/step (value/state-of before) (partial f @before))
           [after op] (finish before state who nil)]
       (when-not (identical? before after) (record! conn before after op))
       result)))

(defn undo!
  "`changes/undo` on the database at `conn`, on behalf of `who` (see `op!`)."
  ([conn] (undo! conn nil))
  ([conn who] (op! conn who (fn [_ s] (changes/undo s)))))

(defn restore!
  "`changes/restore` on the database at `conn`, on behalf of `who`."
  ([conn prefix] (restore! conn prefix nil))
  ([conn prefix who] (op! conn who (fn [_ s] (changes/restore s prefix)))))

;; ---------------------------------------------------------------------------
;; A project's database

(defn- ^:impure init!
  "Gives a new database its schema and its first commit, which holds no
  code: `main` is there. It is the same commit in every database, so any
  two have a common ancestor."
  [conn]
  (d/transact conn (vec things/schema))
  (let [root {:code things/no-code :snapshot (versioning/commit-id @conn) :parents [] :change (apply str (repeat 32 "z"))
              :description "" :author "CloDolt" :email "" :date (Date. 0)}
        id (changes/commit-id root)]
    (d/transact conn (vec schema))
    (d/transact conn {:tx-data (vec (operation-tx {:id (str (random-uuid)) :seq 1 :kind :init :user (user)
                                                   :description "Start the operation log"}
                                                  {} {"main" id} {id (assoc root :commit id)}))})))

(defn open
  "The connection to project database `dbname`, made when missing."
  [dbname]
  (db/ensure! dbname init!))

(defn project-database?
  "Whether the database at `conn` holds a project."
  [conn]
  (contains? (d/schema @conn) :commit/id))
