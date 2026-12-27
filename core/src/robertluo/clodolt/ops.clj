(ns robertluo.clodolt.ops
  "Commits, branches and the operation log, as in jj (see
  docs/data-model.md, Operation log): what a project's database holds
  besides the snapshots of its code.

  Every command that moves branches is one operation. Its commits, where it
  moved the branches and its record in the log are one Datahike
  transaction, so an operation happens whole or not at all: until then
  what it does is seen by itself only."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.versioning :as versioning]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.value :as value])
  (:import (java.security MessageDigest)
           (java.util Date HexFormat)))

(def ^:dynamic *op*
  "The operation running in this thread: {:conn :heads atom :commits atom},
  the branches as it moved them and the commits it made; or nil."
  nil)

(def ^:private schema
  (for [[ident type & flags]
        [[:commit/id :string :id]
         [:commit/code :string]          ; its code, by what it says (store/code-id),
         [:commit/snapshot :uuid]        ; and where this database holds it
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
              {:commit (:commit/id c) :at (:db/id c) :code (:commit/code c) :snapshot (:commit/snapshot c)
               :parents (into [] (keep :commit/id) [(:commit/parent c) (:commit/merged c)])
               :change (:commit/change c) :description (:commit/description c)
               :author (:commit/author c) :email (:commit/email c) :date (:commit/date c)}])))

(defn- read-heads [db]
  (into (sorted-map) (d/q '[:find ?n ?h :where [?b :branch/name ?n] [?b :branch/commit ?c] [?c :commit/id ?h]] db)))

(defn- before-moves [heads changes]
  (reduce (fn [m [b from _]] (if from (assoc m b from) (dissoc m b))) heads changes))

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
          (recur more (before-moves heads changes)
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

(defn- own [conn] (when (and *op* (identical? conn (:conn *op*))) *op*))

(defn heads
  "Where every branch of the database at `conn` is: {branch commit}."
  [conn]
  (if-let [op (own conn)] @(:heads op) (force (:heads (current conn)))))

(defn commit
  "Commit `id`, whether a branch reaches it or not, or nil: {:commit :code
  :snapshot :parents :change :description :author :email :date}, and `:at`, a
  number greater for one that got here later."
  [conn id]
  (or (when-let [op (own conn)] (get @(:commits op) id))
      (get (:made (value/state-of conn)) id)
      (get (force (:commits (current conn))) id)))

(defn versions
  "The commits change `change` has had here, whether a branch reaches them or
  not, in the order they got here."
  [conn change]
  (sort-by :at (filter #(= change (:change %))
                       (vals (merge (force (:commits (current conn)))
                                    (:made (value/state-of conn))
                                    (some-> (own conn) :commits deref))))))

(def ^:private not-stored "Where `:at` starts for commits not stored yet: after any that is." (bit-shift-left 1 60))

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

(defn- setting-tx [conn k v]
  (cond
    (some? v) [{:setting/name k :setting/value (pr-str v)}]
    (contains? (settings conn) k) [[:db/retractEntity [:setting/name k]]]))

(defn set-setting!
  "Sets setting `k` (a keyword) of the database at `conn` to `v`, an EDN
  value; nil removes it."
  [conn k v]
  (if (value/draft? conn)
    (value/update-draft! conn assoc-in [:settings k] v)
    (do (value/writable! conn)
        (some->> (setting-tx conn k v) (d/transact conn))))
  nil)

;; ---------------------------------------------------------------------------
;; Making commits and moving branches, within an operation

(defn- the-op [conn]
  (or (own conn) (throw (ex-info "Branches move within an operation only" {}))))

(defn- commit-id
  "A hash of what commit `c` says, its code and its parents included, and
  nothing of how it is stored: the same on every machine."
  [{:keys [code parents change description author email ^Date date]}]
  (let [text (binding [*print-length* nil, *print-level* nil]
               (pr-str [code (vec parents) change description author email (.getTime date)]))]
    (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-1") (.getBytes ^String text "UTF-8")))))

(defn add-commit!
  "Makes a commit of `c`, all of `commit`'s keys but :commit and :code, which
  follow. Answers its id."
  [conn c]
  (let [c (assoc c :code (store/code-id conn (:snapshot c)))
        id (commit-id c)]
    ;; one there already is the same, wherever it is stored
    (when-not (commit conn id)
      (let [keep #(assoc % id (assoc c :commit id :at (+ not-stored (count %))))]
        (if (value/draft? conn)
          (value/update-draft! conn update :made keep)
          (swap! (:commits (the-op conn)) keep))))
    id))

(defn move-branch!
  "Points `branch` at commit `c`, making it when missing; nil deletes it."
  [conn branch c]
  (when (and c (nil? (commit conn c))) (throw (ex-info (str "No commit " c) {:commit c})))
  (let [move #(if c (assoc % branch c) (dissoc % branch))]
    (if (value/draft? conn)
      (value/update-draft! conn update :heads move)
      (swap! (:heads (the-op conn)) move)))
  nil)

;; ---------------------------------------------------------------------------
;; The log

(defn- user [] (System/getProperty "user.name"))

(defn- moves
  "How branches go from `a` to `b`: [[branch from to]], nil for a branch
  missing on that side."
  [a b]
  (for [br (sort (distinct (concat (keys a) (keys b))))
        :when (not= (get a br) (get b br))]
    [br (get a br) (get b br)]))

(defn- reached
  "The commits of `made` ({id commit}) reached from commits `ids`."
  [made ids]
  (loop [[id & more :as todo] (filter made ids), seen {}]
    (cond (empty? todo) seen
          (seen id) (recur more seen)
          :else (recur (into (vec more) (filter made (:parents (made id)))) (assoc seen id (made id))))))

(defn- known [m] (into {} (remove (comp nil? val)) m))

(defn- commit-tx
  "Commit `c` as an entity; `at` answers how another is referred to."
  [{:keys [commit code snapshot parents change description author email date]} at]
  (known {:db/id (at commit) :commit/id commit :commit/code code :commit/snapshot snapshot
          :commit/parent (at (first parents)) :commit/merged (at (second parents))
          :commit/change change :commit/description description
          :commit/author author :commit/email email :commit/date date}))

(defn- operation-tx
  "The transaction recording operation `entry`, which took the branches from
  `before` to `after`, with those of the commits it made that they reach."
  [{:keys [id seq kind description user time undoes restores change]} before after made]
  (let [new (reached made (vals after))
        at #(when % (if (contains? new %) (str "commit " %) [:commit/id %]))]
    (concat
     (map #(commit-tx % at) (vals new))
     (for [[b _ to] (moves before after)]
       (if to {:branch/name b :branch/commit (at to)} [:db/retractEntity [:branch/name b]]))
     [(known {:op/id id :op/seq seq :op/kind kind :op/description description :op/user user :op/time (or time (Date.))
              :op/undoes (when undoes [:op/id undoes]) :op/restores (when restores [:op/id restores])
              :op/change change
              :op/moves (vec (for [[b from to] (moves before after)]
                               (known {:move/branch b :move/from (at from) :move/to (at to)})))})])))

(defn keep-commit!
  "Stores commit `c` (as `commit` answers it), made on another machine, whose
  parents are here, before any branch reaches it: no operation, since no
  branch moves. Its code comes from `(write-code)`, which answers the
  snapshot. Throws, storing nothing, unless its id is what it says. Answers
  whether it was new."
  [conn {:keys [parents] id :commit :as c} write-code]
  (let [refuse #(throw (ex-info % {:type :invalid-mutation :commit id}))]
    (letfn [(keep! [store!]
              (cond
                (commit conn id) false
                (not= id (commit-id c)) (refuse (str "Commit " id " is not what it says it is"))
                (not (<= 1 (count parents) 2)) (refuse (str "Commit " id " needs one or two parents"))
                (not-every? #(commit conn %) parents) (refuse (str "The parents of commit " id " are not here"))
                :else (do (store! (assoc c :snapshot (write-code))) true)))]
      (if (value/draft? conn)
        (keep! #(value/update-draft! conn (fn [s] (-> s (assoc-in [:made id] (assoc % :at (+ not-stored (count (:made s))))) (assoc :received? true)))))
        (do (value/writable! conn)
            (db/with-lock (db/name-of conn)
              (fn [] (keep! (fn [c] (d/transact conn {:tx-data [(commit-tx c #(when % (if (= id %) "commit" [:commit/id %])))]}))))))))))

(defn- next-seq [conn] (inc (or (d/q '[:find (max ?s) . :where [_ :op/seq ?s]] @conn) 0)))

(defn op!
  "Runs `f` as an operation on the database at `conn`, under its lock, on
  behalf of user `who` (a name; the process's user by default). `entry`
  takes what `f` answers and answers {:kind :description :undoes :restores
  :change}. An operation that moves no branch is not recorded. When `f`
  throws, nothing happened. Within an operation, `f` is just called. In a
  draft it is one of the things done to it, all of them one operation."
  ([conn entry f] (op! conn entry f nil))
  ([conn entry f who]
   (cond
     (own conn) (f)

     (value/draft? conn)
     (if (:doing? (value/state-of conn))
       (f)
       (let [before (heads conn)
             _ (value/update-draft! conn assoc :doing? true)
             result (f)]
         (value/update-draft! conn dissoc :doing?)
         (when (not= before (heads conn)) (value/update-draft! conn update :entries conj (entry result)))
         result))

     (value/value? conn) (value/writable! conn)

     :else
     (db/with-lock (db/name-of conn)
       (fn []
         (let [before (heads conn)
               op {:conn conn :heads (atom before) :commits (atom {})}
               result (binding [*op* op] (f))
               after @(:heads op)]
           (when (not= before after)
             (d/transact conn {:tx-data (vec (operation-tx (assoc (entry result) :id (str (random-uuid)) :seq (next-seq conn)
                                                                  :user (or who (user)))
                                                           before after @(:commits op)))}))
           result))))))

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

(defn- entry-of
  "The one entry of the log for `entries`, the things done to a draft."
  [entries description]
  (let [[e & more] entries
        about (distinct (map :change entries))]
    (cond-> (if more
              {:kind :transact
               :change (when (= 1 (count about)) (first about))
               :description (str (count entries) " effects: " (str/join "; " (map :description (take 3 entries)))
                                 (when (> (count entries) 3) "; …"))}
              e)
      description (assoc :description description))))

(defn finish
  "The value that draft `conn`, made from value `before`, has become, what was
  done to it one operation by `who` (as for `op!`), described as `description`
  if given. Answers [value operation], the operation as `log` has it, nil
  when no branch moved; `before` itself when nothing changed at all."
  [conn before who description]
  (let [{:keys [heads entries ops made commits snapshots settings received?]} (value/state-of conn)
        was (value/state-of before)
        moved (vec (moves (force (:heads was)) heads))]
    (cond
      (and (empty? moved) (= settings (:settings was)) (not received?)) [before nil]
      (empty? moved) [(value/->Value @conn (assoc was :settings settings :made made :snapshots snapshots)) nil]
      :else
      (let [op (merge {:undoes nil :restores nil :change nil}
                      (entry-of entries description)
                      {:id (str (random-uuid)) :user (or who (user)) :time (.toInstant (Date.)) :heads heads :changes moved})]
        [(value/->Value @conn {:heads heads :commits commits :made made :snapshots snapshots :settings settings
                               :ops (delay (into [op] (force ops)))})
         op]))))

(defn record!
  "Makes what value `after` says so in the database at `conn`: `op` is the
  operation (as `finish` answers it), if any, that made it of `before`, the
  value of `conn` now. Its snapshots are written first; its commits, branches and
  record are one transaction. Within the lock of the database."
  [conn before after op]
  (let [{:keys [made heads settings] :as state} (value/state-of after)
        heads (force heads)
        made (update-vals (reached (or made {}) (vals heads)) (fn [c] (update c :snapshot #(store/write-held! conn state %))))]
    (d/transact conn {:tx-data (vec (concat
                                     (when op
                                       (operation-tx (assoc op :seq (next-seq conn) :time (Date/from (:time op)))
                                                     (force (:heads (value/state-of before))) heads made))
                                     (mapcat (fn [[k v]] (setting-tx conn k v)) settings)))})
    nil))

;; ---------------------------------------------------------------------------
;; Commands

(defn- set-heads!
  "Puts every branch where `target` has it. Answers how they moved."
  [conn target]
  (let [ms (vec (moves (heads conn) target))]
    (doseq [[b _ to] ms] (move-branch! conn b to))
    ms))

(defn- undo-target
  "The operation an undo undoes: the newest not undone yet, so that undoing
  again walks further back, as in jj."
  [ops]
  (loop [[o & more] ops, undone #{}]
    (cond (nil? o) nil
          (undone (:id o)) (recur more undone)
          (= :undo (:kind o)) (recur more (conj undone (:undoes o)))
          (= :init (:kind o)) nil
          :else o)))

(defn- short-id [id] (subs id 0 8))

(defn undo!
  "Puts every branch of the database at `conn` back to where it was before
  the last operation not undone yet, on behalf of `who` (see `op!`).
  Answers {:undone {:id :description} :changes}."
  ([conn] (undo! conn nil))
  ([conn who]
   (op! conn
        (fn [{:keys [undone]}]
          {:kind :undo :undoes (:id undone)
           :description (str "Undo " (short-id (:id undone)) ": " (:description undone))})
        (fn []
          (let [target (or (undo-target (log conn Long/MAX_VALUE)) (throw (ex-info "Nothing to undo" {})))]
            {:undone (select-keys target [:id :description])
             :changes (set-heads! conn (before-moves (:heads target) (:changes target)))}))
        who)))

(defn restore!
  "Puts every branch of the database at `conn` where operation `prefix` (its
  id or a prefix of it) left them, on behalf of `who` (see `op!`). Answers
  {:restored {:id :description} :changes}."
  ([conn prefix] (restore! conn prefix nil))
  ([conn prefix who]
   (op! conn
        (fn [{:keys [restored]}]
          {:kind :restore :restores (:id restored)
           :description (str "Restore to " (short-id (:id restored)) ": " (:description restored))})
        (fn []
          (let [found (filter #(str/starts-with? (:id %) prefix) (log conn Long/MAX_VALUE))]
            (case (count found)
              0 (throw (ex-info (str "No operation " prefix) {}))
              1 nil
              (throw (ex-info (str "Operation " prefix " is ambiguous") {})))
            {:restored (select-keys (first found) [:id :description])
             :changes (set-heads! conn (:heads (first found)))}))
        who)))

;; ---------------------------------------------------------------------------
;; A project's database

(defn- init!
  "Gives a new database its schema and its first commit, which holds no
  code: `main` is there. It is the same commit in every database, so any
  two have a common ancestor."
  [conn]
  (d/transact conn (vec store/schema))
  (let [root {:code store/no-code :snapshot (versioning/commit-id @conn) :parents [] :change (apply str (repeat 32 "z"))
              :description "" :author "CloDolt" :email "" :date (Date. 0)}
        id (commit-id root)]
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
