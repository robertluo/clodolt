(ns robertluo.clodolt.store
  "The graph in Datahike: a commit's code is a *snapshot*, an immutable
  database value that `snapshot!` writes and `snapshot-db` answers, to be
  queried with Datalog; `graph-of` reads the graph back from it. See
  docs/data-model.md, Storage.

  A unit's tree is one value, `:unit/body`; its edges are references beside
  it, so \"who uses this var\" is a query. Snapshots share what they have in
  common: writing one costs what it changes."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.blob :as blob]
            [datahike.experimental.diff :as diff]
            [datahike.versioning :as versioning]
            [konserve.core :as k]
            [robertluo.clodolt.order :as order]
            [robertluo.clodolt.value :as value])
  (:import (java.math BigInteger)
           (java.security MessageDigest)
           (java.util HexFormat)))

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
         [:conflict/units :ref :many]    ; its sides

         [:decision/id :uuid :id] [:decision/name :string :index] [:decision/why :string]
         [:decision/about :ref :many]    ; vars and namespaces
         [:decision/where :string]       ; its rule, as EDN
         [:decision/enforced? :boolean]

         ;; one entity: what all of it adds up to (see `code-id`)
         [:code/key :keyword :id] [:code/sum :string]]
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

(defn- sorted
  "`x` with its maps and sets in one order, so that equal data is written
  equal, on any machine."
  [x]
  (cond (map? x) (into (sorted-map) (map (fn [[k v]] [k (sorted v)])) x)
        (set? x) (into (sorted-set-by #(compare (pr-str %1) (pr-str %2))) (map sorted) x)
        ;; a clause of a rule; no other list is told from a vector
        (and (seq? x) (symbol? (first x))) (apply list (map sorted x))
        (sequential? x) (mapv sorted x)
        :else x))

(defn- write-edn [x]
  (binding [*print-length* nil, *print-level* nil, *print-meta* false, *print-namespace-maps* false
            *print-dup* false, *print-readably* true]
    (pr-str (sorted x))))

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

(defn outside?
  "Whether `path` is not one a project may hold: it leads out of a view's
  directory, or into what a tool keeps there and may run."
  [path]
  (let [parts (str/split path #"[/\\\\]" -1)]
    (or (some #{"" "." ".."} parts)
        (re-find #"^[A-Za-z]:|\p{Cntrl}" path)
        (some #{".git" ".jj" ".clodolt"} (map str/lower-case parts)))))

(defn- check!
  "Throws unless every edge of graph `g` leads to something in it and every
  name is one thing's. Datahike checks neither. `base` is a graph known to
  be consistent: units it has too are read only when something is gone."
  [g base]
  (let [{:keys [namespaces vars files units requires conflicts decisions]} g
        fail (fn [msg data] (throw (ex-info msg (assoc data :type :invalid-mutation))))
        need (fn [m id what from]
               (when (and id (not (contains? m id)))
                 (fail (str "Dangling reference: " from " refers to " what " " id ", which is not in the graph")
                       {:dangling id :what what})))
        distinct! (fn [what ks]
                    (when-let [[k] (first (filter #(> (val %) 1) (frequencies ks)))]
                      (fail (str "Two " what " are named " (pr-str k)) {:name k})))
        gone? (some (fn [k] (some #(not (contains? (k g) %)) (keys (k base)))) [:namespaces :vars])]
    (doseq [path (concat (map :path (vals files)) (keys (:assets g)))]
      (when (outside? path) (fail (str "Not a path in a project: " (pr-str path)) {:path path})))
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
    (distinct! "decisions" (map :name (vals decisions)))
    (doseq [d (vals decisions), [kind id] (:about d)]
      (case kind
        :var (need vars id "var" (str "decision " (:name d)))
        :ns (need namespaces id "namespace" (str "decision " (:name d)))))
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
  [{:keys [namespaces vars files units requires assets conflicts decisions]} existing]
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
        (into (map (fn [[id x]] [[:decision/id id] x])) decisions)
        (into (map (fn [[id x]] [[:conflict/id id] x])) conflicts))))

(defn- same? [a b]
  (or (identical? a b)
      (if (and (map? a) (:content a) (map? b))
        (and (java.util.Arrays/equals ^bytes (:content a) ^bytes (:content b))
             (= (dissoc a :content) (dissoc b :content)))
        (= a b))))

(defn- said [m] (into {} (remove (fn [[_ v]] (or (nil? v) (and (set? v) (empty? v))))) m))

(defn- stated
  "What `thing` says, as attributes: all that is told of it to another
  machine, and what the id of the code is a hash of. Changing what this
  answers changes the id of every commit."
  [[attr id] thing]
  (said
   (assoc
    (case attr
      :ns/id {:ns/name (:name thing) :ns/external? (boolean (:external? thing))}
      :var/id {:var/ns (ref-to :ns/id (:ns thing)) :var/name (:name thing)
               :var/macro? (boolean (:macro? thing)) :var/external? (boolean (:external? thing))
               :var/unit (ref-to :unit/id (:unit thing))}
      :file/id {:file/path (:path thing) :file/dialect (:dialect thing) :file/ns (ref-to :ns/id (:ns thing))}
      :unit/id (let [[u pos] thing]
                 {:unit/file (ref-to :file/id (:file u)) :unit/pos pos :unit/kind (:kind u)
                  :unit/var (ref-to :var/id (:var u)) :unit/ns (ref-to :ns/id (:ns u))
                  :unit/anchor (some-> (:anchor u) long)
                  :unit/body (write-edn (mapv canonical-node (:items u)))
                  :unit/macros (refs-to :var/id (:macros u))})
      :require/id (let [[ns-id item pos] thing]
                    {:require/ns (ref-to :ns/id ns-id) :require/pos pos
                     :require/target (ref-to :ns/id (:target (:edge item)))
                     :require/item (write-edn item)})
      :asset/path {:asset/content (blob/blob-id (:content thing)) :asset/executable? (boolean (:executable? thing))}
      :decision/id {:decision/name (:name thing) :decision/why (:why thing)
                    :decision/about (into #{} (map (fn [[kind id]] (->Ref (case kind :var :var/id :ns :ns/id) id))) (:about thing))
                    :decision/where (some-> (:where thing) write-edn) :decision/enforced? (when (:enforced? thing) true)}
      :conflict/id {:conflict/kind (:kind thing) :conflict/unit (ref-to :unit/id (:unit thing))
                    :conflict/var (ref-to :var/id (:var thing)) :conflict/item (write-edn thing)})
    attr id)))

(defn- entity
  "The attributes of the entity storing `thing`: what it says, and the edges
  in it."
  [[attr :as k] thing]
  (merge (stated k thing)
         (said (case attr
                 :unit/id (let [{:keys [defines uses uses-ns]} (unit-edges (first thing))]
                            {:unit/defines (refs-to :var/id defines) :unit/uses (refs-to :var/id uses)
                             :unit/uses-ns (refs-to :ns/id uses-ns)})
                 :require/id {:require/refers (refs-to :var/id (filter uuid? (:refers (:edge (second thing)))))}
                 :conflict/id {:conflict/units (refs-to :unit/id (remove nil? (vals (:sides thing))))}
                 nil))))

(defn- differing
  "The identities at which `old` and `new` (`things`) differ: {:put :drop}."
  [old new]
  {:put (for [[k x] new :when (not (and (contains? old k) (same? x (old k))))] k)
   :drop (for [k (keys old) :when (not (contains? new k))] k)})

;; ---------------------------------------------------------------------------
;; What code adds up to

(def ^:private modulus (.shiftLeft BigInteger/ONE 2048))

(defn- weight
  "A number of 2048 bits standing for `thing`: hashes of what it says."
  ^BigInteger [k thing]
  (let [plain (update-vals (stated k thing)
                           (fn [v] (cond (instance? Ref v) (:id v) (set? v) (into #{} (map :id) v) :else v)))
        text (.getBytes ^String (write-edn plain) "UTF-8")
        out (byte-array 256)]
    (dotimes [i 4]
      (let [md (MessageDigest/getInstance "SHA-512")]
        (.update md (byte i))
        (System/arraycopy (.digest md text) 0 out (* 64 i) 64)))
    (BigInteger. 1 out)))

(defn- sum-of
  "The sum for `new`, given `sum`, that of `old`: the weights of all things
  added up, so that it takes only those that differ to tell."
  ^BigInteger [^BigInteger sum old new]
  (let [{:keys [put drop]} (differing old new)
        add (fn [^BigInteger a k x] (.add a (weight k x)))]
    (.mod ^BigInteger (as-> sum sum
                        (reduce (fn [s k] (add s k (get new k))) sum put)
                        (reduce (fn [^BigInteger s k] (.subtract s (weight k (old k)))) sum
                                (concat drop (filter #(contains? old %) put))))
          modulus)))

(defn- id-of-sum [^BigInteger sum]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (.toString sum 16) "UTF-8"))))

(def no-code
  "The `code-id` of a snapshot holding nothing."
  (id-of-sum BigInteger/ZERO))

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
  (k/bget store id
          ;; bytes, where the store is in memory
          (fn [{:keys [input-stream]}] (.readAllBytes (io/input-stream input-stream)))
          {:sync? true}))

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
        conflicts (into {} (map (fn [c] [(:conflict/id c) (edn/read-string (:conflict/item c))])) (having :conflict/id))
        decisions (into {} (for [{:decision/keys [id name why about where enforced?]} (having :decision/id)]
                             [id (cond-> {:id id :name name :why why
                                          :about (into #{} (map #(if-let [v (var-id %)] [:var v] [:ns (ns-id %)])) about)}
                                   where (assoc :where (edn/read-string where))
                                   enforced? (assoc :enforced? true))]))]
    {:sum (BigInteger. ^String (or (:code/sum (first (having :code/key))) "0") 16)
     :units (into {} (map (juxt :unit/id :unit/pos)) (filter :unit/pos (having :unit/id)))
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
       (seq decisions) (assoc :decisions decisions)
       (seq conflicts) (assoc :conflicts conflicts))}))

;; ---------------------------------------------------------------------------
;; Snapshots

(def ^:private scratch
  "The Datahike branch snapshots are written through: `force-branch!` writes
  a value under its own id and points a branch at it. Where it points means
  nothing."
  :clodolt/snapshot)

(defn- pending
  "Snapshot `id` as value or draft `conn` holds it, written nowhere: {:db (a
  delay) :loaded :base :blobs}; nil for one that is stored."
  [conn id]
  (get-in (value/state-of conn) [:snapshots id]))

(defn snapshot-db
  "The database value of snapshot `id`."
  [conn id]
  (or (some-> (pending conn id) :db force)
      (versioning/commit-as-db (:store @conn) id)
      (throw (ex-info (str "No snapshot " id) {:snapshot id}))))

(defn memory-db
  "The database value a snapshot of graph `g` would be, in memory and in no
  project."
  [g]
  (check! g nil)
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? false
                :max-string-length 0 :max-bytes-length 0}]
    (d/create-database config)
    (try
      (let [conn (d/connect config)]
        (try (-> @conn (d/db-with (vec schema)) (d/db-with (vec (transaction {} (things g {:units {} :requires {}})))))
             (finally (d/release conn))))
      (finally (d/delete-database config)))))

;; snapshots never change: the last few loaded, or written
(defonce ^:private cache (atom {}))

(defn- remember! [id x]
  (swap! cache #(assoc (if (> (count %) 8) {} %) id x))
  x)

(defn- loaded [conn id]
  (or (:loaded (pending conn id))
      (@cache id) (remember! id (load-snapshot (:store @conn) (snapshot-db conn id)))))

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
      (into {}
            (for [uid ids
                  :let [e (:e (first (d/datoms db :avet :unit/id uid)))]
                  :when e
                  :let [{:unit/keys [kind anchor body pos file var ns macros]}
                        (d/pull db '[:unit/kind :unit/anchor :unit/body :unit/pos {:unit/file [:file/id]} {:unit/var [:var/id]}
                                     {:unit/ns [:ns/id]} {:unit/macros [:var/id]}]
                                e)]
                  :when pos]
              [uid (cond-> {:id uid :file (:file/id file) :kind kind :anchor anchor :items (edn/read-string body)}
                     var (assoc :var (:var/id var))
                     ns (assoc :ns (:ns/id ns))
                     macros (assoc :macros (into #{} (map :var/id) macros)))])))))

(defn code-id
  "What the code in snapshot `id` is, whoever stored it and how: a hash of
  all it says, the same on every machine."
  [conn id]
  (if-let [p (pending conn id)]
    (id-of-sum (:sum (:loaded p)))
    (let [sum (some-> (first (d/datoms (snapshot-db conn id) :aevt :code/sum)) :v)]
      (id-of-sum (BigInteger. ^String (or sum "0") 16)))))

;; ---------------------------------------------------------------------------
;; Graph -> snapshot

(defn- as-read
  "`thing` as it is read back once stored."
  [[attr] thing]
  (case attr
    :ns/id (update (select-keys thing [:id :name :external?]) :external? boolean)
    :var/id (let [{:keys [id ns name macro? external? unit]} thing]
              (cond-> {:id id :ns ns :name name :macro? (boolean macro?) :external? (boolean external?)}
                unit (assoc :unit unit)))
    :file/id (let [{:keys [id path dialect ns]} thing] {:id id :path path :dialect dialect :ns ns})
    :unit/id (let [[{:keys [id file kind var ns anchor items macros]} pos] thing]
               [(cond-> {:id id :file file :kind kind :anchor anchor :items (mapv canonical-node items)}
                  var (assoc :var var)
                  ns (assoc :ns ns)
                  (seq macros) (assoc :macros (set macros)))
                pos])
    :asset/path (update (select-keys thing [:path :content :executable?]) :executable? boolean)
    thing))

(defn- graph-from
  "The graph made of `things`."
  [things]
  (let [of (fn [attr] (keep (fn [[[a id] x]] (when (= attr a) [id x])) things))
        units (of :unit/id)
        in-file (update-vals (group-by (comp :file first second) (sort-by (comp second second) (filter (comp second second) units)))
                             #(mapv first %))
        requires (group-by first (sort-by peek (map second (of :require/id))))
        conflicts (into {} (of :conflict/id))]
    (cond-> {:namespaces (into {} (of :ns/id))
             :vars (into {} (of :var/id))
             :files (into {} (for [[id f] (of :file/id)] [id (assoc f :units (get in-file id []))]))
             :units (into {} (for [[id [u]] units] [id u]))
             :requires (update-vals requires #(mapv second %))
             :assets (into {} (of :asset/path))}
      (seq (of :decision/id)) (assoc :decisions (into {} (of :decision/id)))
      (seq conflicts) (assoc :conflicts conflicts))))

(defn- new-blobs
  "The contents in graph `g` that `old-graph` does not hold."
  [old-graph g]
  (for [[path {:keys [content]}] (:assets g)
        :when (not (identical? content (get-in old-graph [:assets path :content])))]
    content))

(defn- write-blobs! [conn contents]
  (let [store (:store @conn)]
    (doseq [^bytes content contents
            :let [id (blob/blob-id content)]
            :when (not (k/exists? store id {:sync? true}))]
      (k/bassoc store id content {:sync? true}))))

(defn- write-db!
  "Writes database value `db` as a snapshot made from `base`. Answers its id."
  [conn base db]
  (versioning/force-branch! db scratch #{base})
  (versioning/commit-id (versioning/branch-as-db (:store @conn) scratch)))

(defn- hold!
  "Keeps in draft `conn` the snapshot `write-snapshot!` would write. Answers
  the id it has there."
  [conn base old-graph old new sum db]
  (let [{:keys [put]} (differing old new)
        new (reduce (fn [m k] (update m k #(as-read k %))) new put)
        g (graph-from new)
        id (random-uuid)]
    (value/update-draft! conn assoc-in [:snapshots id]
                         {:base base :db db :blobs (vec (new-blobs old-graph g))
                          :loaded {:sum sum :graph g
                                   :units (into {} (keep (fn [[[a id] x]] (when (and (= :unit/id a) (second x)) [id (second x)]))) new)
                                   :requires (into {} (keep (fn [[[a id] x]] (when (= :require/id a) [id (peek x)]))) new)}})
    id))

(defn write-held!
  "Writes snapshot `id`, which `state` (a value's or a draft's) may hold, to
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

(defn- write-snapshot!
  "Writes graph `g`, whose things are `new`, as a snapshot made from `base`,
  whose are `old`; in a draft, holds it. `expected`, when given, is the
  `code-id` it must have."
  [conn base {old-graph :graph sum :sum} old new g expected]
  (check! g old-graph)
  (let [held? (value/draft? conn)
        ;; made only when asked for: a draft may never be
        base-db (delay (snapshot-db conn base))
        missing (delay (remove #(contains? (d/schema @base-db) (:db/ident %)) schema))
        tx (transaction old new)
        sum (sum-of sum old new)
        db (delay (cond-> @base-db
                    (seq @missing) (d/db-with (vec @missing))
                    true (d/db-with (conj (vec tx) {:code/key :code :code/sum (.toString ^BigInteger sum 16)}))))]
    (when (and expected (not= expected (id-of-sum sum)))
      (throw (ex-info "The code is not what its commit says it is" {:type :invalid-mutation :expected expected})))
    (cond
      (and (empty? tx) (or held? (empty? @missing))) base
      held? (hold! conn base old-graph old new sum db)
      :else (do (write-blobs! conn (new-blobs old-graph g))
                (write-db! conn base @db)))))

(defn snapshot!
  "Writes graph `g` as a snapshot made from snapshot `base`, and answers its
  id: `base` when they hold the same. Throws, writing nothing, when `g` is
  not consistent (see `check!`). Within the lock of the database
  (`db/with-lock`); a draft holds it instead, and writes nothing."
  [conn base g]
  (let [{old :graph :as existing} (loaded conn base)]
    (write-snapshot! conn base existing (things old existing) (things g existing) g nil)))

;; ---------------------------------------------------------------------------
;; Between machines

(def ^:private pack-format 1)

(defn- sent
  "`thing` as another machine is told it: plain data, an asset's bytes in."
  [[attr] thing]
  (case attr
    :unit/id (update-in thing [0 :items] #(mapv canonical-node %))
    :asset/path (update thing :content #(.encodeToString (java.util.Base64/getEncoder) ^bytes %))
    thing))

(defn- received [[attr] thing]
  (case attr
    :asset/path (update thing :content #(.decode (java.util.Base64/getDecoder) ^String %))
    thing))

(defn pack
  "What snapshot `id` changes from snapshot `base`, as bytes `unpack!` takes
  on another machine."
  ^bytes [conn base id]
  (let [[old new] (map #(let [x (loaded conn %)] (things (:graph x) x)) [base id])
        {:keys [put drop]} (differing old new)
        out (java.io.ByteArrayOutputStream.)]
    (with-open [w (io/writer (java.util.zip.GZIPOutputStream. out) :encoding "UTF-8")]
      (.write w ^String (write-edn {:format pack-format
                                    :put (into {} (map (fn [k] [k (sent k (get new k))])) put)
                                    :drop (vec drop)})))
    (.toByteArray out)))

(defn- check-things!
  "Throws unless every thing in `put` is one its identity may name: a pack
  comes from outside."
  [put]
  (doseq [[[attr id :as k] x] put]
    (when-not (and (vector? k) (= 2 (count k))
                   (case attr
                     (:ns/id :var/id :file/id :conflict/id :decision/id) (and (uuid? id) (map? x) (= id (:id x)))
                     :unit/id (and (uuid? id) (vector? x) (= id (:id (first x))) (or (nil? (second x)) (string? (second x))))
                     :require/id (and (string? id) (vector? x) (= 3 (count x)) (uuid? (first x)) (string? (peek x)))
                     :asset/path (and (string? id) (map? x) (= id (:path x)) (bytes? (:content x)))
                     false)
                   (case attr
                     (:ns/id :var/id) (string? (:name x))
                     :decision/id (and (string? (:name x)) (string? (:why x)) (set? (:about x))
                                       (every? #(and (vector? %) (#{:var :ns} (first %))) (:about x)))
                     :file/id (string? (:path x))
                     true))
      (throw (ex-info "Not a pack CloDolt reads" {:type :invalid-mutation :thing k})))))

(defn unpack!
  "Writes the snapshot that `pack` (bytes) makes of snapshot `base`, and
  answers its id. Throws, writing nothing, unless its `code-id` is `code`.
  Within the lock of the database."
  [conn base ^bytes pack code]
  (let [{:keys [put drop] :as p}
        (try (with-open [r (java.io.PushbackReader. (io/reader (java.util.zip.GZIPInputStream. (java.io.ByteArrayInputStream. pack))
                                                               :encoding "UTF-8"))]
               (edn/read {:eof nil} r))
             (catch Exception e (throw (ex-info "Not a pack CloDolt reads" {:type :invalid-mutation} e))))
        _ (when (not= pack-format (:format p))
            (throw (ex-info (str "A pack of format " (:format p) ": this CloDolt reads " pack-format) {:type :invalid-mutation})))
        put (into {} (map (fn [[k x]] [k (received k x)])) put)
        _ (check-things! put)
        existing (loaded conn base)
        old (things (:graph existing) existing)
        new (into (apply dissoc old drop) put)]
    (write-snapshot! conn base existing old new (graph-from new) code)))

(defn changes
  "How snapshot `b` differs from snapshot `a`: {attribute {:added n :removed
  n}}, their sums aside. A value replaced counts on both sides. Reads only what differs."
  [conn a b]
  (let [{:keys [added removed]} (update-vals (diff/diff (snapshot-db conn a) (snapshot-db conn b))
                                              (fn [datoms] (remove #(contains? #{:code/key :code/sum} (:a %)) datoms)))
        count-by (fn [side datoms] (update-vals (group-by :a datoms) #(hash-map side (count %))))]
    (merge-with merge
                (update-vals (group-by :a (concat added removed)) (constantly {:added 0 :removed 0}))
                (count-by :added added) (count-by :removed removed))))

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
