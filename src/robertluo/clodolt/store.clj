(ns robertluo.clodolt.store
  "The graph in Datahike: a commit's code is a *snapshot*, an immutable
  database value that `snapshot!` writes and `snapshot-db` answers, to be
  queried with Datalog; `graph-of` reads the graph back from it. See
  docs/data-model.md, Storage.

  A unit's tree is one value, `:unit/body`; its edges are references beside
  it, so \"who uses this var\" is a query. Snapshots share what they have in
  common: writing one costs what it changes."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [datahike.api :as d]
            [datahike.blob :as blob]
            [datahike.experimental.diff :as diff]
            [datahike.versioning :as versioning]
            [konserve.core :as k]
            [robertluo.clodolt.order :as order]))

;; ---------------------------------------------------------------------------
;; Schema

(def schema
  "The attributes of code. Every entity is known by its first one."
  (for [[ident type & flags]
        [[:ns/id :uuid :id] [:ns/name :string :index] [:ns/external? :boolean]

         [:var/id :uuid :id] [:var/ns :ref] [:var/name :string :index] [:var/macro? :boolean]
         [:var/external? :boolean] [:var/unit :ref]

         [:file/id :uuid :id] [:file/path :string :index] [:file/dialect :keyword] [:file/ns :ref]

         [:unit/id :uuid :id] [:unit/file :ref] [:unit/pos :string] [:unit/kind :keyword]
         [:unit/var :ref] [:unit/ns :ref] [:unit/anchor :long]
         [:unit/body :string]            ; its items, as EDN
         [:unit/defines :ref :many]      ; the edges in the body: vars its nodes define,
         [:unit/uses :ref :many]         ; vars they refer to,
         [:unit/uses-ns :ref :many]      ; and namespaces
         [:unit/macros :ref :many]       ; macros it was expanded through

         ;; a namespace's :require entries: an edge, or a libspec kept literal
         [:require/id :string :id] [:require/ns :ref] [:require/pos :string] [:require/target :ref]
         [:require/item :string]         ; the entry, as EDN
         [:require/refers :ref :many]    ; the vars in it

         [:asset/path :string :id] [:asset/content :store-ref] [:asset/executable? :boolean]

         [:conflict/id :uuid :id] [:conflict/kind :keyword] [:conflict/unit :ref] [:conflict/var :ref]
         [:conflict/item :string]        ; the conflict, as EDN
         [:conflict/units :ref :many]]   ; its sides
        :let [flags (set flags)]]
    (cond-> {:db/ident ident
             :db/valueType (keyword "db.type" (name type))
             :db/cardinality (if (flags :many) :db.cardinality/many :db.cardinality/one)}
      (flags :id) (assoc :db/unique :db.unique/identity)
      (flags :index) (assoc :db/index true))))

(def ^:private many (set (keep #(when (= :db.cardinality/many (:db/cardinality %)) (:db/ident %)) schema)))

;; ---------------------------------------------------------------------------
;; Nodes

(def ^:private node-keys
  #{:tag :children :value :ns :name :auto-resolved? :trailing?
    :role :target-var :target-ns :spelling :derived :resolved-by})

(def ^:private may-be-empty
  "Tags of nodes that have children even when there are none."
  #{:list :vector :map :set :fn :doc})

(defn- canonical-node
  "Node `n` with nothing in it that says nothing, so that equal code is
  stored equal."
  [n]
  (when-let [extra (seq (remove node-keys (keys n)))]
    (throw (ex-info (str "Cannot store a node with keys " (vec extra)) {:value n})))
  (let [children (mapv canonical-node (:children n))]
    (cond-> (into {} (filter (fn [[k v]] (and v (not= :children k)
                                              (not= [:resolved-by :static] [k v])
                                              (not (and (= :derived k) (empty? v))))))
                  n)
      (or (seq children) (may-be-empty (:tag n))) (assoc :children children))))

(defn- write-edn [x]
  (binding [*print-length* nil, *print-level* nil, *print-meta* false, *print-namespace-maps* false]
    (pr-str x)))

(defn- unit-edges
  "The edges in a unit's tree: {:defines :uses :uses-ns}, sets of ids."
  [{:keys [items]}]
  (reduce (fn [acc {:keys [role target-var target-ns derived]}]
            (cond-> acc
              target-var (update (if (= :definition role) :defines :uses) conj target-var)
              target-ns (update :uses-ns conj target-ns)
              derived (update :defines into derived)))
          {:defines #{} :uses #{} :uses-ns #{}}
          (mapcat #(tree-seq :children :children %) items)))

;; ---------------------------------------------------------------------------
;; Consistency

(defn- check!
  "Throws unless every edge of graph `g` leads to something in it and every
  name is one thing's. Datahike checks neither. `base` is a graph known to
  be consistent: units it has too are read only when something is gone."
  [g base]
  (let [{:keys [namespaces vars files units requires conflicts]} g
        fail (fn [msg data] (throw (ex-info msg (assoc data :type :invalid-mutation))))
        need (fn [m id what from]
               (when (and id (not (contains? m id)))
                 (fail (str "Dangling reference: " from " refers to " what " " id ", which is not in the graph")
                       {:dangling id :what what})))
        distinct! (fn [what ks]
                    (when-let [[k] (first (filter #(> (val %) 1) (frequencies ks)))]
                      (fail (str "Two " what " are named " (pr-str k)) {:name k})))
        gone? (some (fn [k] (some #(not (contains? (k g) %)) (keys (k base)))) [:namespaces :vars])]
    (distinct! "namespaces" (map :name (vals namespaces)))
    (distinct! "vars of a namespace" (map (juxt :ns :name) (vals vars)))
    (distinct! "files" (map :path (vals files)))
    (doseq [v (vals vars), :let [from (str "var " (:name v))]]
      (when-not (:ns v) (fail (str from " has no namespace") {:var (:id v)}))
      (need namespaces (:ns v) "namespace" from)
      (need units (:unit v) "unit" from))
    (doseq [f (vals files)]
      (need namespaces (:ns f) "namespace" (str "file " (:path f)))
      (distinct! "units of a file" (:units f))
      (doseq [u (:units f)] (need units u "unit" (str "file " (:path f)))))
    (doseq [[id u] units, :let [from (str "unit " id)]]
      (when-not (:file u) (fail (str from " has no file") {:unit id}))
      (need files (:file u) "file" from)
      (need vars (:var u) "var" from)
      (need namespaces (:ns u) "namespace" from)
      (when (or gone? (not (identical? u (get-in base [:units id]))))
        (let [{:keys [defines uses uses-ns]} (unit-edges u)]
          (doseq [v (concat defines uses (:macros u))] (need vars v "var" from))
          (doseq [n uses-ns] (need namespaces n "namespace" from)))))
    (doseq [[ns-id items] requires, :let [from (str "the :require of " (get-in namespaces [ns-id :name] ns-id))]]
      (need namespaces ns-id "namespace" from)
      (distinct! (str "entries of " from) (keep (comp :target :edge) items))
      (doseq [{:keys [target refers]} (keep :edge items)]
        (need namespaces target "namespace" from)
        (doseq [r refers :when (uuid? r)] (need vars r "var" from))))
    (doseq [c (vals conflicts), :let [from (str "conflict " (:id c))]]
      (need units (:unit c) "unit" from)
      (need vars (:var c) "var" from)
      (doseq [u (vals (:sides c))] (need units u "unit" from)))))

;; ---------------------------------------------------------------------------
;; Graph -> entities

(defrecord Ref [attr id])
(defn- ref-to [attr id] (when id (->Ref attr id)))
(defn- refs-to [attr ids] (into #{} (map #(->Ref attr %)) ids))

(defn- require-ids
  "Items of namespace `ns-id`'s :require, each with what identifies it
  across snapshots: its target, or its text."
  [ns-id items]
  (first (reduce (fn [[out seen] {:keys [edge] :as item}]
                   (let [k (str ns-id "/" (if edge (:target edge) (write-edn (:literal item))))
                         n (get seen k 0)]
                     [(conj out [(if (zero? n) k (str k "#" n)) item]) (assoc seen k (inc n))]))
                 [[] {}] items)))

(defn- things
  "What graph `g` is made of, by the identity of the entity storing it:
  {[attr id] thing}, enough to tell what differs between two graphs.
  `existing` holds the order keys stored, {:units {id pos} :requires {id
  pos}}: they are kept where the order allows."
  [{:keys [namespaces vars files units requires assets conflicts]} existing]
  (let [pos (into {} (mapcat (fn [f] (map vector (:units f) (order/keep-or-fill (map (:units existing) (:units f))))))
                  (vals files))]
    (-> {}
        (into (map (fn [[id x]] [[:ns/id id] x])) namespaces)
        (into (map (fn [[id x]] [[:var/id id] x])) vars)
        (into (map (fn [[id x]] [[:file/id id] (dissoc x :units)])) files)
        ;; one without a position is a side of a conflict, in no file's order
        (into (map (fn [[id x]] [[:unit/id id] [x (get pos id)]])) units)
        (into (mapcat (fn [[ns-id items]]
                        (let [items (require-ids ns-id items)]
                          (map (fn [[id item] p] [[:require/id id] [ns-id item p]])
                               items (order/keep-or-fill (map (comp (:requires existing) first) items))))))
              requires)
        (into (map (fn [[path x]] [[:asset/path path] x])) assets)
        (into (map (fn [[id x]] [[:conflict/id id] x])) conflicts))))

(defn- same? [a b]
  (or (identical? a b)
      (if (and (map? a) (:content a) (map? b))
        (and (java.util.Arrays/equals ^bytes (:content a) ^bytes (:content b))
             (= (dissoc a :content) (dissoc b :content)))
        (= a b))))

(defn- entity
  "The attributes of the entity storing `thing`."
  [[attr id] thing]
  (into {attr id}
        (remove (fn [[_ v]] (or (nil? v) (and (set? v) (empty? v)))))
        (case attr
          :ns/id {:ns/name (:name thing) :ns/external? (boolean (:external? thing))}
          :var/id {:var/ns (ref-to :ns/id (:ns thing)) :var/name (:name thing)
                   :var/macro? (boolean (:macro? thing)) :var/external? (boolean (:external? thing))
                   :var/unit (ref-to :unit/id (:unit thing))}
          :file/id {:file/path (:path thing) :file/dialect (:dialect thing) :file/ns (ref-to :ns/id (:ns thing))}
          :unit/id (let [[u pos] thing
                         {:keys [defines uses uses-ns]} (unit-edges u)]
                     {:unit/file (ref-to :file/id (:file u)) :unit/pos pos :unit/kind (:kind u)
                      :unit/var (ref-to :var/id (:var u)) :unit/ns (ref-to :ns/id (:ns u))
                      :unit/anchor (some-> (:anchor u) long)
                      :unit/body (write-edn (mapv canonical-node (:items u)))
                      :unit/defines (refs-to :var/id defines) :unit/uses (refs-to :var/id uses)
                      :unit/uses-ns (refs-to :ns/id uses-ns) :unit/macros (refs-to :var/id (:macros u))})
          :require/id (let [[ns-id item pos] thing, edge (:edge item)]
                        {:require/ns (ref-to :ns/id ns-id) :require/pos pos
                         :require/target (ref-to :ns/id (:target edge))
                         :require/item (write-edn item)
                         :require/refers (refs-to :var/id (filter uuid? (:refers edge)))})
          :asset/path {:asset/content (blob/blob-id (:content thing)) :asset/executable? (boolean (:executable? thing))}
          :conflict/id {:conflict/kind (:kind thing) :conflict/unit (ref-to :unit/id (:unit thing))
                        :conflict/var (ref-to :var/id (:var thing)) :conflict/item (write-edn thing)
                        :conflict/units (refs-to :unit/id (remove nil? (vals (:sides thing))))})))

(defn- transaction
  "The transaction taking what `old` holds to what `new` holds (`things`)."
  [old new]
  (let [at (fn [[attr id :as k]] (if (contains? old k) k (str attr " " id)))
        value (fn [v] (if (instance? Ref v) (at [(:attr v) (:id v)]) v))
        values (fn [v] (if (set? v) (mapv value v) (value v)))]
    (concat
     (mapcat (fn [[k x]]
               (if-not (contains? old k)
                 [(assoc (update-vals (entity k x) values) :db/id (at k))]
                 (when-not (same? x (old k))
                   (let [was (entity k (old k)), is (entity k x)]
                     (for [a (distinct (concat (keys was) (keys is)))
                           :let [w (was a), i (is a)]
                           :when (not= w i)
                           op (if (many a)
                                (concat (for [v (set/difference (or w #{}) (or i #{}))] [:db/retract k a (value v)])
                                        (for [v (set/difference (or i #{}) (or w #{}))] [:db/add k a (value v)]))
                                (if (some? i) [[:db/add k a (value i)]] [[:db/retract k a (value w)]]))]
                       op)))))
             new)
     ;; last: retracting an entity takes along the references to it, and
     ;; by now no one has any
     (for [k (keys old) :when (not (contains? new k))] [:db/retractEntity k]))))

;; ---------------------------------------------------------------------------
;; Entities -> graph

(defn- read-blob [store id]
  (k/bget store id (fn [{:keys [input-stream]}] (.readAllBytes ^java.io.InputStream input-stream)) {:sync? true}))

(defn- load-snapshot
  "What snapshot `db` holds: {:graph :units {id pos} :requires {id pos}}."
  [store db]
  (let [wanted (disj (set (map :db/ident schema)) :unit/defines :unit/uses :unit/uses-ns :require/refers :conflict/units)
        entities (persistent!
                  (reduce (fn [m datom]
                            (let [a (:a datom)]
                              (if-not (wanted a)
                                m
                                (let [e (get m (:e datom) {})]
                                  (assoc! m (:e datom) (if (many a) (update e a (fnil conj #{}) (:v datom)) (assoc e a (:v datom))))))))
                          (transient {}) (d/datoms db :eavt)))
        having (fn [attr] (filter attr (vals entities)))
        id-of (fn [attr] (into {} (keep (fn [[e m]] (when-let [id (attr m)] [e id]))) entities))
        [ns-id var-id file-id unit-id] (map id-of [:ns/id :var/id :file/id :unit/id])
        units-in (group-by :unit/file (sort-by :unit/pos (filter :unit/pos (having :unit/id))))
        conflicts (into {} (map (fn [c] [(:conflict/id c) (edn/read-string (:conflict/item c))])) (having :conflict/id))]
    {:units (into {} (map (juxt :unit/id :unit/pos)) (filter :unit/pos (having :unit/id)))
     :requires (into {} (map (juxt :require/id :require/pos)) (having :require/id))
     :graph
     (cond->
      {:namespaces (into {} (for [{:ns/keys [id name external?]} (having :ns/id)]
                              [id {:id id :name name :external? external?}]))
       :vars (into {} (for [{:var/keys [id ns name macro? external? unit]} (having :var/id)]
                        [id (cond-> {:id id :ns (ns-id ns) :name name :macro? macro? :external? external?}
                              unit (assoc :unit (unit-id unit)))]))
       :requires (update-vals (group-by (comp ns-id :require/ns) (sort-by :require/pos (having :require/id)))
                              #(mapv (comp edn/read-string :require/item) %))
       :files (into {} (for [[e {:file/keys [id path dialect ns]}] entities :when id]
                         [id {:id id :path path :dialect dialect :ns (some-> ns ns-id)
                              :units (mapv :unit/id (get units-in e))}]))
       :assets (into {} (for [{:asset/keys [path content executable?]} (having :asset/path)]
                          [path {:path path :content (read-blob store content) :executable? executable?}]))
       :units (into {} (for [{:unit/keys [id file kind var ns anchor body macros]} (having :unit/id)]
                         [id (cond-> {:id id :file (file-id file) :kind kind :anchor anchor :items (edn/read-string body)}
                               var (assoc :var (var-id var))
                               ns (assoc :ns (ns-id ns))
                               macros (assoc :macros (into #{} (map var-id) macros)))]))}
       (seq conflicts) (assoc :conflicts conflicts))}))

;; ---------------------------------------------------------------------------
;; Snapshots

(def ^:private scratch
  "The Datahike branch snapshots are written through: `force-branch!` writes
  a value under its own id and points a branch at it. Where it points means
  nothing."
  :clodolt/snapshot)

(defn snapshot-db
  "The database value of snapshot `id`."
  [conn id]
  (or (versioning/commit-as-db (:store @conn) id)
      (throw (ex-info (str "No snapshot " id) {:snapshot id}))))

;; snapshots never change: the last few loaded, or written
(defonce ^:private cache (atom {}))

(defn- remember! [id x]
  (swap! cache #(assoc (if (> (count %) 8) {} %) id x))
  x)

(defn- loaded [conn id]
  (or (@cache id) (remember! id (load-snapshot (:store @conn) (snapshot-db conn id)))))

(defn graph-of
  "The graph in snapshot `id`."
  [conn id]
  (:graph (loaded conn id)))

(defn snapshot!
  "Writes graph `g` as a snapshot made from snapshot `base`, and answers its
  id: `base` when they hold the same. Throws, writing nothing, when `g` is
  not consistent (see `check!`). Within the lock of the database
  (`db/with-lock`)."
  [conn base g]
  (let [{old :graph :as existing} (loaded conn base)
        _ (check! g old)
        base-db (snapshot-db conn base)
        missing (remove #(contains? (d/schema base-db) (:db/ident %)) schema)
        tx (transaction (things old existing) (things g existing))]
    (if (and (empty? tx) (empty? missing))
      base
      (let [store (:store @conn)]
        (doseq [[path {:keys [^bytes content]}] (:assets g)
                :when (not (identical? content (get-in old [:assets path :content])))
                :let [id (blob/blob-id content)]
                :when (not (k/exists? store id {:sync? true}))]
          (k/bassoc store id content {:sync? true}))
        (versioning/force-branch! (cond-> base-db
                                    (seq missing) (d/db-with (vec missing))
                                    true (d/db-with (vec tx)))
                                  scratch #{base})
        (versioning/commit-id (versioning/branch-as-db store scratch))))))

(defn changes
  "How snapshot `b` differs from snapshot `a`: {attribute {:added n :removed
  n}}. A value replaced counts on both sides. Reads only what differs."
  [conn a b]
  (let [{:keys [added removed]} (diff/diff (snapshot-db conn a) (snapshot-db conn b))
        count-by (fn [side datoms] (update-vals (group-by :a datoms) #(hash-map side (count %))))]
    (merge-with merge
                (update-vals (group-by :a (concat added removed)) (constantly {:added 0 :removed 0}))
                (count-by :added added) (count-by :removed removed))))

(defonce ^:private conflicted (atom {}))

(defn conflicts?
  "Whether the code in snapshot `id` holds open conflicts."
  [conn id]
  (let [known @conflicted]
    (if (contains? known id)
      (known id)
      (let [x (boolean (seq (d/datoms (snapshot-db conn id) :aevt :conflict/id)))]
        (swap! conflicted #(assoc (if (> (count %) 10000) {} %) id x))
        x))))
