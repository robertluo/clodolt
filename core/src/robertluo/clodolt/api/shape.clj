(ns robertluo.clodolt.api.shape
  "The graph of a change in the shapes of the API's schema (docs/api.md):
  pure functions from the internal graph to entities and nodes, and from
  nodes back to those of a graph, still open (docs/clojure.md)."
  (:require [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.clojure.platforms :as runs]))

;; ---------------------------------------------------------------------------
;; Nodes

(def ^:private items-kinds #{:list :vector :set :map :fn})

(def ^:private form-kinds
  {:quote :quote :syntax-quote :syntax-quote :unquote :unquote
   :unquote-splicing :unquote-splicing :var :var :deref :deref
   :eval :eval :uneval :discard})

(def ^:private literal-kinds #{:string :number :char :regex})

(declare node)

(defn- items [children] (into [] (keep node) children))

(defn- ref-node
  "A reference: to a var by id, or by qualified name (`:ref-name`) for one
  the graph lacks; to a namespace by id, or by name (`:ns-name`)."
  [{:keys [target-var targets target-ns ref-name ns-name spelling]}]
  (cond-> (cond target-var {:node/kind :ref :ref/var target-var}
                ref-name {:node/kind :ref :ref/name ref-name}
                ns-name {:node/kind :ns-ref :ref/ns-name ns-name}
                :else {:node/kind :ns-ref :ref/ns target-ns})
    (seq targets) (assoc :ref/targets targets)
    spelling (assoc :ref/spelling spelling)))

(defn- segments
  "Text with links, the children of a docstring or a comment."
  [children]
  (vec (for [c children]
         (if (= :text (:tag c))
           {:doc/text (:value c)}
           {:doc/link (ref-node c)}))))

(defn- keyword-node [{:keys [ns name auto-resolved? role target-ns]}]
  (cond-> {:node/kind :keyword :keyword/name name}
    (and ns (not= :reference role)) (assoc :keyword/ns ns)
    (= :reference role) (assoc :keyword/ns-ref target-ns)
    (and auto-resolved? (not= :reference role)) (assoc :keyword/auto? true)))

(defn- qualifier [{:keys [ns auto-resolved? role target-ns spelling]}]
  (cond
    (= :reference role) (cond-> {:map/ns-ref target-ns} spelling (assoc :ref/spelling spelling))
    auto-resolved? (cond-> {:map/auto? true} ns (assoc :map/ns ns))
    :else {:map/ns ns}))

(defn node
  "The API shape of internal syntax node `n`; nil for what the schema has no
  place for (the placeholder of an `ns` form's requires)."
  [{:keys [tag children role value] :as n}]
  (cond
    (= :requires tag) nil
    (= :doc tag) {:node/kind :doc :doc/segments (segments children)}
    (= :definition role) (cond (:target-var n) {:node/kind :name :name/var (:target-var n)}
                               (:new n) {:node/kind :name :name/new (:new n)}
                               :else {:node/kind :name :name/ns (:target-ns n)})
    (and (= :reference role) (not= :keyword tag) (not= :map-qualifier tag)) (ref-node n)
    (items-kinds tag) {:node/kind tag :node/items (items children)}
    (form-kinds tag) {:node/kind (form-kinds tag) :node/form (node (first children))}
    (#{:meta :meta*} tag) (cond-> {:node/kind :meta
                                   :meta/value (node (first children))
                                   :node/form (node (second children))}
                            (= :meta* tag) (assoc :meta/old-style? true))
    (= :namespaced-map tag) (let [[q m] children]
                              {:node/kind :namespaced-map
                               :map/qualifier (qualifier q)
                               :node/items (items (:children m))})
    (= :reader-macro tag) (let [[t & more] children
                                tname (:value t)]
                            (if (#{"?" "?@"} tname)
                              (cond-> {:node/kind :reader-conditional
                                       :node/items (items (:children (first more)))}
                                (= "?@" tname) (assoc :conditional/splicing? true))
                              {:node/kind :tagged :tagged/tag tname :node/form (node (first more))}))
    (= :symbol tag) (cond-> {:node/kind :symbol :symbol/name (:name n)}
                      (:ns n) (assoc :symbol/ns (:ns n)))
    (= :keyword tag) (keyword-node n)
    (literal-kinds tag) {:node/kind tag :literal/text value}
    (= :boolean tag) {:node/kind :boolean :boolean/value (= "true" value)}
    (= :nil tag) {:node/kind :nil}
    (= :comment tag) (cond-> (if children
                               {:node/kind :comment :comment/segments (segments children)}
                               {:node/kind :comment :comment/text value})
                       (:trailing? n) (assoc :comment/trailing? true))
    :else (throw (ex-info "No API shape for this syntax node" {:node n}))))

;; ---------------------------------------------------------------------------
;; Nodes, back

(defn- refuse [msg] (throw (ex-info msg {:type :invalid-mutation})))

(def ^:private tags "The tag of each kind of node that holds one form." (into {} (map (juxt val key)) form-kinds))

(defn- leaf [ns nm] (cond-> {:tag :symbol :value (if ns (str ns "/" nm) nm) :name nm} ns (assoc :ns ns)))

(declare open-node)

(defn open-nodes [ns] (mapv open-node ns))

(defn- open-segments [segs]
  (vec (for [seg segs]
         (if (contains? seg :doc/text)
           {:tag :text :value (:doc/text seg)}
           (assoc (open-node (:doc/link seg)) :tag :link)))))

(defn open-node
  "The graph node that API node `n` says, open: what it names is as it says it,
  a var by `:target-var` or `:ref-name`, a namespace by `:target-ns` or `:ns-name`, a name
  that is new by `:new`, and `:spelling` is asked for. A refusal of what is no node."
  [{:node/keys [kind items form] :as n}]
  (case kind
    (:list :vector :set :map :fn) {:tag kind :children (open-nodes items)}
    (:quote :syntax-quote :unquote :unquote-splicing :var :deref :eval :discard) {:tag (tags kind) :children [(open-node form)]}
    :meta {:tag (if (:meta/old-style? n) :meta* :meta) :children [(open-node (:meta/value n)) (open-node form)]}
    :namespaced-map (let [{:map/keys [ns ns-ref auto?] :as q} (:map/qualifier n)]
                      {:tag :namespaced-map
                       :children [(if ns-ref
                                    {:tag :map-qualifier :role :reference :target-ns ns-ref :spelling (or (:ref/spelling q) :alias)}
                                    (cond-> {:tag :map-qualifier :value (str ":" (when auto? ":") ns)}
                                      ns (assoc :ns ns)
                                      auto? (assoc :auto-resolved? true)))
                                  {:tag :map :children (open-nodes items)}]})
    :reader-conditional {:tag :reader-macro :children [(leaf nil (if (:conditional/splicing? n) "?@" "?")) {:tag :list :children (open-nodes items)}]}
    :tagged {:tag :reader-macro :children [(leaf nil (:tagged/tag n)) (open-node form)]}
    :symbol (leaf (:symbol/ns n) (:symbol/name n))
    :keyword (let [{:keyword/keys [ns name auto? ns-ref]} n]
               (if ns-ref
                 {:tag :keyword :role :reference :target-ns ns-ref :name name :spelling :alias}
                 (cond-> {:tag :keyword :value (str ":" (when auto? ":") (when ns (str ns "/")) name) :name name}
                   ns (assoc :ns ns)
                   auto? (assoc :auto-resolved? true))))
    (:string :number :char :regex) {:tag kind :value (:literal/text n)}
    :boolean {:tag :boolean :value (str (boolean (:boolean/value n)))}
    :nil {:tag :nil :value "nil"}
    :ref (let [{:ref/keys [var name targets spelling]} n]
           (when-not (or var name) (refuse "A :ref names its var: :ref/var or :ref/name"))
           (cond-> {:tag :symbol :role :reference :spelling spelling}
             var (assoc :target-var var)
             (not var) (assoc :ref-name name)
             (seq targets) (assoc :targets targets)))
    :ns-ref (let [{:ref/keys [ns ns-name spelling]} n]
              (when-not (or ns ns-name) (refuse "An :ns-ref names its namespace: :ref/ns or :ref/ns-name"))
              (cond-> {:tag :symbol :role :reference :spelling spelling}
                ns (assoc :target-ns ns)
                (not ns) (assoc :ns-name ns-name)))
    :name (let [{:name/keys [var new]} n]
            (when-not (or var new) (refuse "A :name names its var: :name/var or :name/new"))
            (cond-> {:tag :symbol :role :definition} var (assoc :target-var var) (not var) (assoc :new new)))
    :doc {:tag :doc :children (open-segments (:doc/segments n))}
    :comment (cond-> (cond (:comment/segments n) {:tag :comment :children (open-segments (:comment/segments n))}
                           (:comment/text n) {:tag :comment :value (:comment/text n)}
                           :else (refuse "A comment has its :comment/text, or its :comment/segments"))
               (:comment/trailing? n) (assoc :trailing? true))
    (refuse (str "Unknown node kind " kind))))

(defn open-require
  "What is required by entry `r` of a namespace's :ns/requires, open: {:literal
  node}, or {:edge edge} whose `:target`, when it is not known by id, is
  `:target-name`."
  [{:require/keys [form ns name as as-alias refer refer-names refer-all? macros? on unless options]}]
  (if form
    {:literal (open-node form)}
    (do
      (when-not (or ns name) (refuse "A require names its namespace: :require/ns or :require/name"))
      (when (or (and unless (not on)) (some #{on} unless)) (refuse ":require/unless names the branches before the one of :require/on"))
      (when (odd? (count options)) (refuse ":require/options has a value for each option"))
      {:edge (cond-> {:origin :explicit}
               ns (assoc :target ns)
               (not ns) (assoc :target-name name)
               as (assoc :alias as :alias-kind :as)
               as-alias (assoc :alias as-alias :alias-kind :as-alias)
               (seq refer) (assoc :refers (vec refer))
               (seq refer-names) (update :refers (fnil into []) refer-names)
               refer-all? (assoc :refer-all? true)
               macros? (assoc :macros? true)
               on (assoc :on on)
               (seq unless) (assoc :unless (vec unless))
               (seq options) (assoc :extra (open-nodes options)))})))

;; ---------------------------------------------------------------------------
;; Units

(defn- split-items
  "A unit's items around its anchor: [before anchor after]."
  [{:keys [items anchor]}]
  (if anchor
    [(subvec (vec items) 0 anchor) (nth items anchor) (subvec (vec items) (inc anchor))]
    [[] nil (vec items)]))

(defn defined-vars
  "The vars unit `u` defines, its primary var first. That of a method or an
  extension is what it is of, which another defines."
  [u]
  (let [own (when (= :def (:kind u)) (:var u))
        ns (mapcat #(tree-seq :children :children %) (:items u))
        defined (distinct (concat (keep #(when (= :definition (:role %)) (:target-var %)) ns)
                                  (mapcat :derived ns)))]
    (vec (distinct (cons own (remove #{own} defined))))))

(defn- attached
  "A unit's items around its form, and the macros it was expanded through."
  [prefix u]
  (let [[before _ after] (split-items u)]
    (cond-> {(keyword prefix "before") (items before)
             (keyword prefix "after") (items after)}
      (and (not= "ns" prefix) (seq (:macros u))) (assoc (keyword prefix "macros") (vec (sort-by str (:macros u)))))))

(defn- file-path [g u] (get-in g [:files (:file u) :path]))

(defn definition [change g u]
  (let [[_ anchor] (split-items u)]
    (merge {:change/id change
            :definition/id (:id u)
            :definition/file (file-path g u)
            :definition/form (some-> anchor node)
            :definition/vars (vec (remove nil? (defined-vars u)))}
           (attached "definition" u))))

(defn method [change g u]
  (let [[_ anchor] (split-items u)]
    (merge (cond-> {:change/id change
                    :method/id (:id u)
                    :method/file (file-path g u)
                    :method/form (some-> anchor node)}
             (:var u) (assoc :method/multi (:var u)))
           (attached "method" u))))

(defn extension [change g u]
  (let [[_ anchor] (split-items u)]
    (merge (cond-> {:change/id change
                    :extension/id (:id u)
                    :extension/file (file-path g u)
                    :extension/form (some-> anchor node)}
             (:var u) (assoc :extension/protocol (:var u)))
           (attached "extension" u))))

;; ---------------------------------------------------------------------------
;; Namespaces and vars

(defn- require-entry [{:keys [edge literal]}]
  (if edge
    (let [{:keys [target alias alias-kind refers refer-all? extra origin on unless macros?]} edge
          ids (filterv uuid? refers)
          names (filterv string? refers)]
      (cond-> {:require/ns target :require/origin origin}
        (and alias (not= :as-alias alias-kind)) (assoc :require/as alias)
        (= :as-alias alias-kind) (assoc :require/as-alias alias)
        (seq ids) (assoc :require/refer ids)
        (seq names) (assoc :require/refer-names names)
        refer-all? (assoc :require/refer-all? true)
        macros? (assoc :require/macros? true)
        on (assoc :require/on on)
        (seq unless) (assoc :require/unless unless)
        (seq extra) (assoc :require/options (items extra))))
    {:require/form (node literal)}))

(defn ns-unit [g ns-id]
  (some #(when (and (= :ns (:kind %)) (= ns-id (:ns %))) %) (vals (:units g))))

(defn ns-form-parts
  "An ns form's parts after its head: the metadata on its name, its doc, and
  the clauses that follow, the requires (printed from require edges) aside."
  [form]
  (let [children (vec (:children form))
        named? (fn [c] (some #(= :definition (:role %)) (tree-seq :children :children c)))
        i (first (keep-indexed #(when (named? %2) %1) children))
        metas (map (comp first :children) (take-while (comp #{:meta :meta*} :tag) (iterate (comp last :children) (get children i))))
        more (subvec children (inc i))
        [doc clauses] (if (= :doc (:tag (first more))) [(first more) (rest more)] [nil more])]
    {:meta (first metas)
     :more-meta (rest metas)
     :doc doc
     :clauses (remove #(= :requires (:tag %)) clauses)
     :requires-at (or (first (keep-indexed #(when (= :requires (:tag %2)) %1) clauses)) 0)}))

(defn namespace-entity [change g {:keys [id name external?]}]
  (let [u (ns-unit g id)
        [_ anchor] (when u (split-items u))
        {:keys [meta more-meta doc clauses requires-at]} (when anchor (ns-form-parts anchor))
        file (some #(when (= id (:ns %)) (:path %)) (vals (:files g)))]
    (merge (cond-> {:change/id change :ns/id id :ns/name name :ns/external? (boolean external?)}
             file (assoc :ns/file file)
             doc (assoc :ns/doc (node doc))
             meta (assoc :ns/meta (node meta))
             (seq more-meta) (assoc :ns/more-meta (mapv node more-meta))
             (not external?) (assoc :ns/requires (mapv require-entry (get-in g [:requires id]))
                                    :ns/clauses (items clauses))
             (and requires-at (pos? requires-at)) (assoc :ns/requires-at requires-at))
           (when u (attached "ns" u)))))

(defn definitions-by-var
  "Which definition defines each project var of `g`: {var-id unit-id}."
  [g]
  (into {} (for [u (vals (:units g)) :when (= :def (:kind u)), v (defined-vars u) :when v] [v (:id u)])))

(defn var-entity
  ([change g v] (var-entity change g v (definitions-by-var g)))
  ([change _g {:keys [id ns name macro? external?]} by-var]
   (let [definition (when-not external? (by-var id))]
     (cond-> {:change/id change :var/id id :var/ns ns :var/name name
              :var/macro? (boolean macro?) :var/external? (boolean external?)}
       definition (assoc :var/definition definition)))))

;; ---------------------------------------------------------------------------
;; Files, assets, conflicts

(defn file-entity [change g {:keys [path dialect ns units]}]
  (let [us (map #(get-in g [:units %]) units)
        head (some #(when (= :head (:kind %)) %) us)]
    (cond-> {:change/id change
             :file/path path
             :file/dialect dialect
             :file/head (if head (items (:items head)) [])
             :file/order (vec (for [u us :when (not= :head (:kind u))]
                                (if (= :ns (:kind u)) (:ns u) (:id u))))}
      ns (assoc :file/ns ns))))

(defn asset-entity [change {:keys [path content executable?]}]
  {:change/id change :asset/path path :asset/content content :asset/executable? (boolean executable?)})

(defn decision-entity [change {:keys [id name why about where enforced? reports passes]}]
  (cond-> {:change/id change
           :decision/id id
           :decision/name name
           :decision/why why
           :decision/about (vec (for [[kind id] (sort-by str about)] {(case kind :var :var/id :ns :ns/id) id}))}
    where (assoc :decision/where (decisions/rule-text where))
    enforced? (assoc :decision/enforced? true)
    reports (assoc :decision/reports (decisions/examples-text reports 0))
    passes (assoc :decision/passes (decisions/examples-text passes 0))))

(defn platform-entity [change {:keys [name in]}]
  (cond-> {:change/id change :platform/name name}
    in (assoc :platform/in (vec (sort in)))))

(defn kind-entity [change {:keys [name attributes merge format part-of]}]
  (cond-> {:change/id change :kind/name name :kind/attributes attributes}
    merge (assoc :kind/merge merge)
    format (assoc :kind/format format)
    part-of (assoc :kind/part-of part-of)))

(defn own-entity
  "Entity `e` of `kind`, which the project declares, as `tell` (`kinds/teller`) has it."
  [change tell kind e]
  (assoc (tell kind e) :change/id change))

(defn- unit-entity [change g u]
  (case (:kind u)
    :method (method change g u)
    :extend (extension change g u)
    (definition change g u)))

(defn conflict-entity [change g {:keys [id kind unit units var path decision of entity attributes error labels detail sides] :as c}]
  (cond-> {:change/id change
           :conflict/id id
           :conflict/kind kind
           :conflict/subject (case kind
                               :unit {:definition/id unit}
                               (:rename :name-clash) {:var/id var}
                               :order {:definition/id (first units)}
                               :decision {:decision/id decision}
                               :asset {:asset/path path}
                               :kind {:kind/name of :entity/attributes attributes}
                               :entity {:kind/name of :entity/id entity :entity/attributes attributes})
           :conflict/labels labels}
    (= :unit kind) (assoc :conflict/sides (into {} (for [[side uid] sides
                                                         :let [u (get-in g [:units uid])]]
                                                     [side (when u (unit-entity change g u))])))
    (= :decision kind) (assoc :conflict/sides (update-vals detail #(some->> % (decision-entity change))))
    (= :kind kind) (assoc :conflict/sides (update-vals detail #(some->> % (kind-entity change))))
    error (assoc :conflict/error error)
    (= :entity kind) (into (when-let [paths (seq (kinds/clashing-paths g c))] {:conflict/paths (vec paths)}))
    (= :entity kind) (assoc :conflict/sides (update-vals detail #(some->> % (own-entity change (kinds/teller g) of))))
    (= :order kind) (assoc :conflict/definitions (mapv #(hash-map :definition/id %) units)
                           :conflict/sides (update-vals detail #(some->> % (hash-map :definition/id))))
    (= :rename kind) (assoc :conflict/sides (select-keys detail [:base :ours :theirs]))
    (= :name-clash kind) (assoc :conflict/sides {:name (:name detail)})))

;; ---------------------------------------------------------------------------
;; Entities of a graph, by collection

(defn collection
  "The entities of collection `k` of graph `g`, the content of `change`: lazy."
  [k change g]
  (let [placed (set (mapcat :units (vals (:files g))))
        of (fn [kind] (filter #(and (placed (:id %)) (= kind (:kind %))) (vals (:units g))))]
    (case k
      :namespaces (map #(namespace-entity change g %) (vals (:namespaces g)))
      :vars (let [by-var (definitions-by-var g)] (map #(var-entity change g % by-var) (vals (:vars g))))
      :definitions (map #(definition change g %) (of :def))
      :methods (map #(method change g %) (of :method))
      :extensions (map #(extension change g %) (of :extend))
      :files (map #(file-entity change g %) (vals (:files g)))
      :assets (map #(asset-entity change %) (vals (:assets g)))
      :decisions (map #(decision-entity change %) (vals (:decisions g)))
      :platforms (map #(platform-entity change %) (runs/listed g))
      :kinds (map #(kind-entity change (get-in g [:kinds %])) (kinds/names g))
      :entities (mapcat #(collection % change g) (kinds/names g))
      :conflicts (map #(conflict-entity change g %) (vals (:conflicts g)))
      (let [tell (kinds/teller g)] (map #(own-entity change tell k (val %)) (sort-by key (get-in g [:entities k])))))))

(defn entities
  "Every entity of graph `g`, the content of `change`, by collection, those of the kinds
  the project declares together, under :entities."
  [change g]
  (into {} (for [k [:namespaces :vars :definitions :methods :extensions :files :assets :decisions :platforms :kinds :entities :conflicts]]
             [k (collection k change g)])))
