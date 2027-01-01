(ns robertluo.clodolt.clojure.assemble
  "A whole graph from open nodes: what was told of one, with every spelling, back."
  (:require [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.clojure.idle :as idle]))

(defn- nodes [items] (mapcat #(tree-seq :children :children %) items))

(defn- env [g* ns] {:g g* :ns ns :defined (volatile! {}) :as-is? true})

(defn- with-derived
  "Items whose definitions carry those of `derived`, vars that no form names,
  that are theirs: a record its constructors, by `name-of` a var; the first
  the others."
  [items derived name-of]
  (if (empty? derived)
    items
    (let [defines (filter #(and (= :definition (:role %)) (:target-var %)) (nodes items))
          by-name (into {} (map (juxt (comp name-of :target-var) :target-var)) (reverse defines))
          owned (group-by #(get by-name (some-> (name-of %) idle/record-of) (:target-var (first defines))) derived)
          walk (fn walk [n]
                 (let [own (when (= :definition (:role n)) (owned (:target-var n)))]
                   (cond-> n own (assoc :derived (vec own)) (:children n) (update :children #(mapv walk %)))))]
      (mapv walk items))))

(defn- named-vars [items] (set (keep #(when (= :definition (:role %)) (:target-var %)) (nodes items))))

(defn- unit
  "Open unit `u`, of the file of id `fid` and namespace `ns`."
  [g* fid ns {:keys [id kind before form after macros vars var]}]
  (let [e (env g* ns)
        its (into [] (mapcat #(edit/settle-all e %)) [before (when form [form]) after])
        its (if (= :def kind) (with-derived its (remove (named-vars its) (rest vars)) #(get-in @g* [:vars % :name])) its)
        var (if (= :def kind) (first vars) var)]
    (cond-> {:id id :file fid :kind kind :anchor (when form (count before)) :items its}
      (seq macros) (assoc :macros (set macros))
      (or var (= :def kind)) (assoc :var var))))

(defn- ns-unit [g* fid ns {:keys [before after] :as parts}]
  (let [e (env g* ns)
        form (edit/ns-form g* ns parts)
        before (edit/settle-all e before)]
    (edit/requires-placeholder {:id (random-uuid) :file fid :kind :ns :ns ns :anchor (count before)
                                :items (vec (concat before [form] (edit/settle-all e after)))}
                               (seq (get-in @g* [:requires ns])))))

(defn assemble
  "The graph of what is told open, each reference with the spelling it has:

    :namespaces {id {:id :name :external?}}
    :vars       {id {:id :ns :name :macro? :external? :unit}}
    :requires   {ns-id [{:literal node} or {:edge edge}]}
    :files      [{:path :dialect :ns :head [node] :order [unit-id or ns-id]}]
    :forms      {ns-id {:before :meta :more-meta :doc :clauses :requires-at :after}}
    :units      [{:id :kind :file path :before :form :after :macros
                  :vars [id] :var id}],
                `:vars` what a :def defines, `:var` what others are of

  A file's ns form is where `:order` has its namespace. Units in no order,
  sides of a conflict, are there as well. What is not told is made up: ids of
  nodes, of files, of heads and ns forms."
  [{:keys [namespaces vars requires files forms units]}]
  (let [g* (volatile! {:namespaces namespaces :vars vars :requires {} :files {} :units {}})]
    (doseq [[ns rs] requires]
      (vswap! g* assoc-in [:requires ns] (mapv #(edit/settle-require g* ns %) rs)))
    ;; these are all: none is added for a reference's spelling
    (let [requires (:requires @g*)
          id-of (into {} (for [f files] [(:path f) (random-uuid)]))
          ns-of (into {} (map (juxt :path :ns)) files)
          made (mapv #(unit g* (id-of (:file %)) (ns-of (:file %)) %) units)
          ns-units (into {} (for [{:keys [path ns]} files :when ns] [ns (ns-unit g* (id-of path) ns (forms ns))]))
          heads (into {} (for [{:keys [path ns head]} files :when (seq head)]
                           [path (unit g* (id-of path) ns {:id (random-uuid) :kind :head :before head})]))]
      (assoc @g*
             :requires requires
             :units (into {} (map (juxt :id identity)) (concat made (vals ns-units) (vals heads)))
             :files (into {} (for [{:keys [path dialect ns order]} files, :let [id (id-of path)]]
                               [id (cond-> {:id id :path path :dialect dialect
                                            :units (into (if-let [h (heads path)] [(:id h)] []) (map #(or (:id (ns-units %)) %)) order)}
                                     ns (assoc :ns ns))]))))))
