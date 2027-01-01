(ns robertluo.clodolt.things
  "A graph as what a database holds of it, and as what another machine is told:
  pure. A graph is made of *things*, {[attribute id] thing}, one for each
  entity; what two graphs differ in is worked out from theirs, as a transaction
  (`made`) or as a pack (`pack`, `unpacked`). What code adds up to, its id, is a
  hash of all that things say. `robertluo.clodolt.store` keeps them."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [datahike.blob :as blob]
            [robertluo.clodolt.data :as data]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.order :as order]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.twins :as twins])
  (:import (java.math BigInteger)
           (java.security MessageDigest)
           (java.util HexFormat)))

;; ---------------------------------------------------------------------------
;; Schema

(defn- attributes
  "`[ident type & flags]`, each as Datahike has an attribute."
  [specs]
  (for [[ident type & flags] specs
        :let [flags (set flags)]]
    (cond-> {:db/ident ident
             :db/valueType (keyword "db.type" (name type))
             :db/cardinality (if (flags :many) :db.cardinality/many :db.cardinality/one)}
      (flags :id) (assoc :db/unique :db.unique/identity)
      (flags :index) (assoc :db/index true))))

(def schema
  "The attributes of code. Every entity is known by its first one. Those of the kinds a
  project declares are beside them (`schema-of`)."
  (attributes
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
         [:require/on :keyword]          ; the branch of a conditional it is in,
         [:require/unless :keyword :many] ; and those tried before

         [:asset/path :string :id] [:asset/content :store-ref] [:asset/executable? :boolean]

         [:conflict/id :uuid :id] [:conflict/kind :keyword] [:conflict/unit :ref] [:conflict/var :ref]
         [:conflict/item :string]        ; the conflict, as EDN
         [:conflict/units :ref :many]    ; its sides

         [:decision/id :uuid :id] [:decision/name :string :index] [:decision/why :string]
         [:decision/about :ref :many]    ; vars and namespaces
         [:decision/where :string]       ; its rule, as EDN
         [:decision/enforced? :boolean]
         [:decision/reports :string] [:decision/passes :string] ; examples of the rule, as EDN

         [:platform/name :keyword :id] [:platform/in :string :many] ; directories

         [:kind/name :keyword :id] [:kind/item :string] ; a kind the project declares, as EDN

         ;; one entity: what all of it adds up to (see `id-of-sum`)
         [:code/key :keyword :id] [:code/sum :string]]))

(defn schema-of
  "The attributes of the entities of `kinds`, by name."
  [kinds]
  (attributes (for [[a {:keys [type many? id?]}] (kinds/stored kinds)] (cond-> [a type] many? (conj :many) id? (conj :id)))))

(def ^:private many (set (keep #(when (= :db.cardinality/many (:db/cardinality %)) (:db/ident %)) schema)))

;; ---------------------------------------------------------------------------
;; Nodes

(def ^:private node-keys
  #{:tag :children :value :ns :name :auto-resolved? :trailing?
    :role :target-var :target-ns :targets :spelling :derived :resolved-by})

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
                                              (not (and (#{:derived :targets} k) (empty? v))))))
                  n)
      (or (seq children) (may-be-empty (:tag n))) (assoc :children children))))

(defn- write-edn [x] (data/printed (data/ordered x)))

(defn- unit-edges
  "The edges in a unit's tree: {:defines :uses :uses-ns}, sets of ids."
  [{:keys [items]}]
  (reduce (fn [acc {:keys [role target-var targets target-ns derived]}]
            (cond-> acc
              target-var (update (if (= :definition role) :defines :uses) conj target-var)
              targets (update :uses into (vals targets))
              target-ns (update :uses-ns conj target-ns)
              derived (update :defines into derived)))
          {:defines #{} :uses #{} :uses-ns #{}}
          (mapcat #(tree-seq :children :children %) items)))

;; ---------------------------------------------------------------------------
;; Consistency

(defn check
  "Throws unless every edge of graph `g` leads to something in it and every
  name is one thing's. Datahike checks neither. `base` is a graph known to
  be consistent: units it has too are read only when something is gone."
  [g base]
  (let [{:keys [namespaces vars files units requires conflicts decisions platforms]} g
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
      (when (layout/outside? path) (fail (str "Not a path in a project: " (pr-str path)) {:path path})))
    (doseq [{:keys [name in]} (vals platforms), dir (:in (platforms/made name in))]
      (when (layout/outside? dir) (fail (str "Not a directory in a project: " (pr-str dir)) {:path dir})))
    ;; what a directory has them as (`robertluo.clodolt.formats`)
    (doseq [{:keys [name format]} (vals (:kinds g)) :when format
            :let [at (kinds/path-key (get-in g [:kinds name])), paths (keep at (vals (get-in g [:entities name])))]]
      (distinct! (str (clojure.core/name name) " at one path") paths)
      ;; what is in one file is in no other, and there once
      (distinct! (str "place of one of what " (clojure.core/name name) " are made of") (mapcat (fn [e] (mapcat #(when (vector? %) %) (vals e))) (vals (get-in g [:entities name]))))
      (doseq [path paths]
        (when (or (layout/outside? path) (layout/graph-file? path)) (fail (str "Not a path of one of " name ": " (pr-str path)) {:path path}))
        (when (get-in g [:assets path]) (fail (str path " is one of " name ", and a file beside them") {:path path}))))
    ;; several of one name are told apart by their files
    (let [homes (twins/homes g)]
      (distinct! "namespaces" (for [[nm ns] (group-by :name (vals namespaces)) :when (some (comp nil? homes :id) ns), _ ns] nm)))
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
      (distinct! (str "entries of " from) (map requires/edge-key (keep :edge items)))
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
      (doseq [u (vals (:sides c))] (need units u "unit" from)))
    (kinds/check g base)))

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

(defn- marked
  "Entity `e` with what it has in attribute `a`, which is data, told from what else a map,
  a vector or a string is: {:edn value}."
  [e a]
  (cond-> e (contains? e a) (update a #(hash-map :edn %))))

(defn things
  "What graph `g` is made of, by the identity of the entity storing it:
  {[attr id] thing}, enough to tell what differs between two graphs.
  `existing` holds the order keys stored, {:units {id pos} :requires {id
  pos}}: they are kept where the order allows."
  [{:keys [namespaces vars files units requires assets conflicts decisions platforms kinds entities]} existing]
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
        (into (map (fn [[name x]] [[:platform/name name] x])) platforms)
        (into (map (fn [[name x]] [[:kind/name name] x])) kinds)
        (into (mapcat (fn [[name es]] (let [k (get kinds name), as (kinds/data-in k)] (map (fn [[id x]] [[(kinds/id-key k) id] (reduce marked x as)]) es)))) entities)
        (into (map (fn [[id x]] [[:conflict/id id] x])) conflicts))))

(defn- plain "`thing` with the data in it, which `things` marked, as it is." [thing]
  (update-vals thing #(if (and (map? %) (contains? % :edn)) (:edn %) %)))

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
                     :require/on (:on (:edge item))
                     :require/item (write-edn item)})
      :asset/path {:asset/content (blob/blob-id (:content thing)) :asset/executable? (boolean (:executable? thing))}
      :decision/id {:decision/name (:name thing) :decision/why (:why thing)
                    :decision/about (into #{} (map (fn [[kind id]] (->Ref (case kind :var :var/id :ns :ns/id) id))) (:about thing))
                    :decision/where (some-> (:where thing) write-edn) :decision/enforced? (when (:enforced? thing) true)
                    :decision/reports (some-> (:reports thing) write-edn) :decision/passes (some-> (:passes thing) write-edn)}
      :platform/name {:platform/in (:in thing)}
      :kind/name {:kind/item (write-edn thing)}
      :conflict/id {:conflict/kind (:kind thing) :conflict/unit (ref-to :unit/id (:unit thing))
                    :conflict/var (ref-to :var/id (:var thing)) :conflict/item (write-edn thing)}
      ;; an entity of a kind of the project's: it is its attributes, a map in one being
      ;; what it refers to, or data, and a vector a text
      (let [value #(cond (and (map? %) (contains? % :edn)) (write-edn (:edn %))
                         (map? %) (let [[attr id] (first %)] (->Ref attr id)) (vector? %) (write-edn %) :else %)]
        (update-vals thing #(if (set? %) (into #{} (map value) %) (value %)))))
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
                 :require/id {:require/refers (refs-to :var/id (filter uuid? (:refers (:edge (second thing)))))
                              :require/unless (set (:unless (:edge (second thing))))}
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
                           (fn [v] (cond (instance? Ref v) (:id v) (set? v) (into #{} (map #(if (instance? Ref %) (:id %) %)) v) :else v)))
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

(defn id-of-sum [^BigInteger sum]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") (.getBytes (.toString sum 16) "UTF-8"))))

(def no-code
  "The id of a snapshot holding nothing."
  (id-of-sum BigInteger/ZERO))

(defn transaction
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
                           op (if (or (set? w) (set? i))
                                (concat (for [v (set/difference (or w #{}) (or i #{}))] [:db/retract k a (value v)])
                                        (for [v (set/difference (or i #{}) (or w #{}))] [:db/add k a (value v)]))
                                (if (some? i) [[:db/add k a (value i)]] [[:db/retract k a (value w)]]))]
                       op)))))
             new)
     ;; last: retracting an entity takes along the references to it, and
     ;; by now no one has any
     (for [k (keys old) :when (not (contains? new k))] [:db/retractEntity k]))))

(defn- kinds-in [things] (into {} (keep (fn [[[a id] x]] (when (= :kind/name a) [id x]))) things))

(defn transactions
  "The transactions, one after the other, that take what `old` holds to what `new`
  holds. An attribute of a kind is declared before it is used, and nothing has it when
  it is declared anew, as something else: Datahike would refuse that."
  [old new]
  (let [[was is] (map #(into {} (map (juxt :db/ident identity)) (schema-of (kinds-in %))) [old new])
        declared (for [[a x] is :when (not= x (was a))] x)
        anew (filter was (map :db/ident declared))
        freed (if (empty? anew) old (into {} (for [[[a :as k] x] old] [k (if (kinds/own-id? a) (apply dissoc x anew) x)])))]
    (filterv seq [(transaction old freed) (vec declared) (transaction freed new)])))

;; ---------------------------------------------------------------------------
;; Entities -> graph

(defn sum-in
  "The sum that text `s` in a database stands for; nil is nothing."
  ^BigInteger [s]
  (BigInteger. ^String (or s "0") 16))

(defn read-back
  "What a database says whose datoms are `datoms`: {:graph :sum :units {id pos}
  :requires {id pos}}. `content` answers the bytes of an asset by their id."
  [content datoms]
  (let [kinds (into {} (comp (filter #(= :kind/item (:a %))) (map #(edn/read-string (:v %))) (map (juxt :name identity))) datoms)
        own (kinds/stored kinds)
        many (into many (keep (fn [[a {:keys [many?]}]] (when many? a))) own)
        wanted (disj (into (set (map :db/ident schema)) (keys own)) :unit/defines :unit/uses :unit/uses-ns :require/refers :require/unless :conflict/units)
        entities (persistent!
                  (reduce (fn [m datom]
                            (let [a (:a datom)]
                              (if-not (wanted a)
                                m
                                (let [e (get m (:e datom) {})]
                                  (assoc! m (:e datom) (if (many a) (update e a (fnil conj #{}) (:v datom)) (assoc e a (:v datom))))))))
                          (transient {}) datoms))
        having (fn [attr] (filter attr (vals entities)))
        id-of (fn [attr] (into {} (keep (fn [[e m]] (when-let [id (attr m)] [e id]))) entities))
        [ns-id var-id file-id unit-id] (map id-of [:ns/id :var/id :file/id :unit/id])
        units-in (group-by :unit/file (sort-by :unit/pos (filter :unit/pos (having :unit/id))))
        conflicts (into {} (map (fn [c] [(:conflict/id c) (edn/read-string (:conflict/item c))])) (having :conflict/id))
        decisions (into {} (for [{:decision/keys [id name why about where enforced? reports passes]} (having :decision/id)]
                             [id (cond-> {:id id :name name :why why
                                          :about (into #{} (map #(if-let [v (var-id %)] [:var v] [:ns (ns-id %)])) about)}
                                   where (assoc :where (edn/read-string where))
                                   enforced? (assoc :enforced? true)
                                   reports (assoc :reports (edn/read-string reports))
                                   passes (assoc :passes (edn/read-string passes)))]))
        platforms (into {} (for [{:platform/keys [name in]} (having :platform/name)]
                             [name (cond-> {:name name} in (assoc :in in))]))
        refs (for [[a {:keys [type]}] own :when (= :ref type)] a)
        link (when (seq refs)
               (into {} (for [a (into [:ns/id :var/id] (keep (fn [[a {:keys [id?]}]] (when id? a))) own), [e id] (id-of a)] [e {a id}])))
        linked (fn [e] (reduce (fn [e a] (cond-> e (contains? e a) (update a #(if (set? %) (into #{} (map link) %) (link %))))) e refs))
        texts (for [[a {:keys [edn?]}] own :when edn?] a)
        read (fn [e] (reduce (fn [e a] (cond-> e (contains? e a) (update a edn/read-string))) e texts))
        of-kinds (into {} (for [[n k] kinds, :let [id (kinds/id-key k)]] [n (into {} (map (juxt id (comp read linked))) (having id))]))]
    {:sum (sum-in (:code/sum (first (having :code/key))))
     :units (into {} (map (juxt :unit/id :unit/pos)) (filter :unit/pos (having :unit/id)))
     :requires (into {} (map (juxt :require/id :require/pos)) (having :require/id))
     :graph
     (cond->
      (kinds/with-kinds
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
       :assets (into {} (for [{:asset/keys [path executable?] content-id :asset/content} (having :asset/path)]
                          [path {:path path :content (content content-id) :executable? executable?}]))
       :units (into {} (for [{:unit/keys [id file kind var ns anchor body macros]} (having :unit/id)]
                         [id (cond-> {:id id :file (file-id file) :kind kind :anchor anchor :items (edn/read-string body)}
                               var (assoc :var (var-id var))
                               ns (assoc :ns (ns-id ns))
                               macros (assoc :macros (into #{} (map var-id) macros)))]))}
       kinds of-kinds)
       (seq decisions) (assoc :decisions decisions)
       (seq platforms) (assoc :platforms platforms)
       (seq conflicts) (assoc :conflicts conflicts))}))

(defn unit-in
  "Unit `id` as its entity `e` says it, what it refers to pulled along."
  [id {:unit/keys [kind anchor body file var ns macros]}]
  (cond-> {:id id :file (:file/id file) :kind kind :anchor anchor :items (edn/read-string body)}
    var (assoc :var (:var/id var))
    ns (assoc :ns (:ns/id ns))
    macros (assoc :macros (into #{} (map :var/id) macros))))

;; ---------------------------------------------------------------------------
;; What it takes to hold a graph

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
        conflicts (into {} (of :conflict/id))
        kinds (into {} (of :kind/name))
        kind-of (into {} (map (fn [[n k]] [(kinds/id-key k) n])) kinds)
        ;; one of no kind is under nil, which `check` refuses
        entities (reduce (fn [m [[a id] x]] (if (kinds/own-id? a) (assoc-in m [(kind-of a) id] (plain x)) m)) {} things)]
    (cond-> {:namespaces (into {} (of :ns/id))
             :vars (into {} (of :var/id))
             :files (into {} (for [[id f] (of :file/id)] [id (assoc f :units (get in-file id []))]))
             :units (into {} (for [[id [u]] units] [id u]))
             :requires (update-vals requires #(mapv second %))
             :assets (into {} (of :asset/path))}
      (seq (of :decision/id)) (assoc :decisions (into {} (of :decision/id)))
      (seq (of :platform/name)) (assoc :platforms (into {} (of :platform/name)))
      true (kinds/with-kinds kinds entities)
      (seq conflicts) (assoc :conflicts conflicts))))

(defn- new-blobs
  "The contents in graph `g` that `old-graph` does not hold."
  [old-graph g]
  (for [[path {:keys [content]}] (:assets g)
        :when (not (identical? content (get-in old-graph [:assets path :content])))]
    content))

(defn- made-of
  [{old-graph :graph sum :sum} old new g expected]
  (check g old-graph)
  (let [txs (transactions old new)
        sum (sum-of sum old new)
        new (reduce (fn [m k] (update m k #(as-read k %))) new (:put (differing old new)))
        g (graph-from new)]
    (when (and expected (not= expected (id-of-sum sum)))
      (throw (ex-info "The code is not what its commit says it is" {:type :invalid-mutation :expected expected})))
    (when (seq txs)
      {:txs (conj txs [{:code/key :code :code/sum (.toString ^BigInteger sum 16)}])
       :blobs (vec (new-blobs old-graph g))
       :loaded {:sum sum :graph g
                :units (into {} (keep (fn [[[a id] x]] (when (and (= :unit/id a) (second x)) [id (second x)]))) new)
                :requires (into {} (keep (fn [[[a id] x]] (when (= :require/id a) [id (peek x)]))) new)}})))

(defn made
  "What takes a database that says `existing` (`read-back`) to graph `g`: {:txs
  :blobs :loaded}, transactions, contents to be there, and what it says then;
  nil when it does already. Throws when `g` is not consistent (`check`)."
  [{old :graph :as existing} g]
  (made-of existing (things old existing) (things g existing) g nil))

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

(defn ^{:impure false} pack
  "What `is` changes from `was` (both as `read-back` answers), as bytes
  `unpacked` takes on another machine."
  ^bytes [was is]
  (let [[old new] (map #(things (:graph %) %) [was is])
        {:keys [put drop]} (differing old new)
        out (java.io.ByteArrayOutputStream.)]
    (with-open [w (io/writer (java.util.zip.GZIPOutputStream. out) :encoding "UTF-8")]
      (.write w ^String (write-edn {:format pack-format
                                    :put (into {} (map (fn [k] [k (sent k (get new k))])) put)
                                    :drop (vec drop)})))
    (.toByteArray out)))

(defn- check-things
  "Throws unless every thing in `put` is one its identity may name: a pack
  comes from outside."
  [put]
  (doseq [[[attr id :as k] x] put]
    (when-not (and (vector? k) (= 2 (count k))
                   (case attr
                     (:ns/id :var/id :file/id :conflict/id :decision/id) (and (uuid? id) (map? x) (= id (:id x)))
                     :unit/id (and (uuid? id) (vector? x) (= id (:id (first x))) (or (nil? (second x)) (string? (second x))))
                     :require/id (and (string? id) (vector? x) (= 3 (count x)) (uuid? (first x)) (string? (peek x)))
                     :platform/name (and (keyword? id) (map? x) (= id (:name x)) (every? #{:name :in} (keys x))
                                         (or (nil? (:in x)) (and (set? (:in x)) (seq (:in x)) (every? string? (:in x)))))
                     :asset/path (and (string? id) (map? x) (= id (:path x)) (bytes? (:content x)))
                     :kind/name (and (keyword? id) (map? x) (= id (:name x)) (every? #{:name :attributes :merge :format :part-of} (keys x)) (map? (:attributes x))
                                     (or (nil? (:merge x)) (string? (:merge x))))
                     (and (kinds/own-id? attr) (uuid? id) (map? x) (= id (get x attr))))
                   (case attr
                     (:ns/id :var/id) (string? (:name x))
                     :decision/id (and (string? (:name x)) (string? (:why x)) (set? (:about x))
                                       (every? #(and (vector? %) (#{:var :ns} (first %))) (:about x)))
                     :file/id (string? (:path x))
                     true))
      (throw (ex-info "Not a pack CloDolt reads" {:type :invalid-mutation :thing k})))))

(defn ^{:impure false} unpacked
  "`made`, of the graph that `pack` (bytes) makes of `existing`. Throws unless its
  id is `code`."
  [existing ^bytes pack code]
  (let [{:keys [put drop] :as p}
        (try (with-open [r (java.io.PushbackReader. (io/reader (java.util.zip.GZIPInputStream. (java.io.ByteArrayInputStream. pack))
                                                               :encoding "UTF-8"))]
               (edn/read {:eof nil} r))
             (catch Exception e (throw (ex-info "Not a pack CloDolt reads" {:type :invalid-mutation} e))))
        _ (when (not= pack-format (:format p))
            (throw (ex-info (str "A pack of format " (:format p) ": this CloDolt reads " pack-format) {:type :invalid-mutation})))
        put (into {} (map (fn [[k x]] [k (received k x)])) put)
        _ (check-things put)
        old (things (:graph existing) existing)
        new (into (apply dissoc old drop) put)]
    (made-of existing old new (graph-from new) code)))

;; ---------------------------------------------------------------------------
;; What a difference may be about, told without the graphs

(def ^:private known-by #{:ns/id :var/id :file/id :unit/id :asset/path})
(defn- id-of? [a] (or (contains? known-by a) (kinds/own-id? a)))

(def ^:private towards
  "The references by which what differs is about something else too."
  #{:unit/var :unit/defines :unit/file :unit/ns :file/ns :var/ns :var/unit :require/ns})

(defn- far-reaching?
  "Whether datom `d`, of `{:added :removed}`, may change what the API tells of things that
  have no datom there themselves."
  [there? d]
  (let [a (:a d)]
    (or (= "conflict" (namespace a))
        ;; of a file that is still there, or a number that is another thing's now
        (and (or (id-of? a) (contains? #{:file/path :file/dialect :file/ns} a)) (there? (:e d))))))

(defn- reached
  "The ids of the things numbered `es` and of those they are about, as `facts`, `(fn
  [number])`, has what each holds: [[attribute value]]."
  [facts es]
  (loop [[e & more] es, seen #{}, ids #{}]
    (cond (nil? e) ids
          (seen e) (recur more seen ids)
          :else (let [held (facts e)]
                  (recur (into more (keep (fn [[a v]] (when (towards a) v))) held) (conj seen e)
                         (into ids (keep (fn [[a v]] (when (id-of? a) v))) held))))))

(defn touched
  "What two snapshots that differ by datoms `{:added :removed}` may differ in: the ids of
  its namespaces, vars, files, units, assets (a path) and things of the project's own
  kinds, and `:told` when that may be how any thing of these kinds is told; or `:all`, where
  the datoms do not say it. `was` and `is` answer what a number holds in the one before and
  the one after, [[attribute value]]."
  [{:keys [added removed]} was is]
  (let [all (concat added removed), es (distinct (map :e all))
        there? (fn [e] (some (fn [[a _]] (id-of? a)) (is e)))]
    (if (or (< 5000 (bounded-count 5001 all)) (some (partial far-reaching? there?) removed)
            (some (partial far-reaching? (constantly false)) added))
      :all
      (cond-> (into (reached was es) (reached is es))
        ;; how short a text names something, and what a kind has, is told of others
        (some #(or (= :ns/name (:a %)) (= "kind" (namespace (:a %)))) all) (conj :told)))))

(defn may-touch?
  "Whether what is `touched` may be, or say something of, the thing with `id`. For one of
  the project's own, whose texts have names of others in them, `says` is what it holds in
  either snapshot, [[attribute value]], a reference as the id it is to."
  {:examples {[:all 1 nil] true, [#{1} 1 nil] true, [#{2} 1 nil] false
              [#{2 :told} 1 nil] false, [#{:told} 1 [[:t/id 1]]] true
              [#{2} 1 [[:t/id 1] [:t/about 2]]] true, [#{2} 1 [[:t/id 1] [:t/text "[{:var/id 2}]"]]] true
              [#{3} 1 [[:t/id 1] [:t/text "[{:var/id 2}]"]]] false}}
  [touched id says]
  (or (= :all touched)
      (contains? touched id)
      (boolean (and (seq says)
                    (or (contains? touched :told)
                        (some (fn [[_ v]] (or (contains? touched v) (and (string? v) (some #(str/includes? v (str %)) touched)))) says))))))
