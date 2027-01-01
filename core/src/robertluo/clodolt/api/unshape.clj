(ns robertluo.clodolt.api.unshape
  "The graph of a change from its entities in the API's shapes: the inverse
  of `api.shape`, for a client that holds a change's entities (a live
  replica) and needs its files: `view/render` prints the graph this builds.

  What the API leaves out is made up: node ids, file and unit ids that
  are not entity ids (a file, its head, a namespace's form), and how macros
  were expanded. Printing does not need them."
  (:require [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.clojure.idle :as idle]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.prose :as prose]))

(defn- by [k es] (into {} (map (juxt k identity)) es))

(defn- env [g* ns] {:g g* :ns ns :defined (volatile! {}) :as-is? true})

(defn- settled [e nodes] (edit/settle-all e (shape/open-nodes nodes)))

(defn- items
  "Before, form and after as internal items, and the form's index."
  [g* ns before form after]
  (let [e (env g* ns)]
    [(vec (concat (settled e before) (when form (settled e [form])) (settled e after)))
     (when form (count before))]))

(defn- with-derived
  "Items whose definitions carry those of `derived`, vars that no form names, that
  are theirs: a record its constructors, by `name-of` a var; the first the others."
  [items derived name-of]
  (if (empty? derived)
    items
    (let [defines (filter #(and (= :definition (:role %)) (:target-var %)) (mapcat #(tree-seq :children :children %) items))
          by-name (into {} (map (juxt (comp name-of :target-var) :target-var)) (reverse defines))
          owned (group-by #(get by-name (some-> (name-of %) idle/record-of) (:target-var (first defines))) derived)
          walk (fn walk [n]
                 (let [own (when (= :definition (:role n)) (owned (:target-var n)))]
                   (cond-> n own (assoc :derived (vec own)) (:children n) (update :children #(mapv walk %)))))]
      (mapv walk items))))

(defn- named-vars [items]
  (set (keep #(when (= :definition (:role %)) (:target-var %)) (mapcat #(tree-seq :children :children %) items))))

(def ^:private unit-kinds
  {:definitions [:def "definition"] :methods [:method "method"] :extensions [:extend "extension"]})

(defn- unit
  "The unit of entity `e` of collection `k`, in the file of id `fid` and
  namespace `ns`."
  [g* k fid ns e]
  (let [[kind prefix] (unit-kinds k)
        a #(get e (keyword prefix %))
        [its anchor] (items g* ns (a "before") (a "form") (a "after"))
        its (if (= :def kind) (with-derived its (remove (named-vars its) (rest (a "vars"))) #(get-in @g* [:vars % :name])) its)]
    (cond-> {:id (a "id") :file fid :kind kind :anchor anchor :items its}
      (seq (a "macros")) (assoc :macros (set (a "macros")))
      (= :def kind) (assoc :var (first (a "vars")))
      (and (= :method kind) (a "multi")) (assoc :var (a "multi"))
      (and (= :extend kind) (a "protocol")) (assoc :var (a "protocol")))))

(defn- ns-unit [g* requires fid {:ns/keys [id meta more-meta doc clauses requires-at before after]}]
  (let [e (env g* id)
        form (edit/ns-form g* id {:meta (some-> meta shape/open-node) :more-meta (shape/open-nodes more-meta) :doc (some-> doc shape/open-node)
                                :clauses (shape/open-nodes clauses) :requires-at requires-at})
        before (settled e before)
        u {:id (random-uuid) :file fid :kind :ns :ns id :anchor (count before)
           :items (vec (concat before [form] (settled e after)))}]
    (edit/requires-placeholder u (seq (get requires id)))))

(defn- require-of [g* ns r]
  (cond-> (edit/settle-require g* ns (shape/open-require r))
    (and (:require/origin r) (not (:require/form r))) (assoc-in [:edge :origin] (:require/origin r))))

(defn- decision [{:decision/keys [id name why about where enforced? reports passes]}]
  (cond-> {:id id :name name :why why :about (set (map decisions/link about))}
    where (assoc :where (decisions/rule-of where))
    enforced? (assoc :enforced? true)
    reports (assoc :reports (decisions/examples-of reports))
    passes (assoc :passes (decisions/examples-of passes))))

(defn- conflict [side-unit spec-of {:conflict/keys [id kind subject labels sides error definitions]}]
  (cond-> {:id id :kind kind :labels labels}
    (= :unit kind) (assoc :unit (:definition/id subject)
                          :sides (into {} (for [[s e] sides] [s (when e (side-unit e))])))
    (#{:rename :name-clash} kind) (assoc :var (:var/id subject))
    (= :order kind) (assoc :units (mapv :definition/id definitions) :detail (update-vals sides :definition/id))
    (= :rename kind) (assoc :detail (select-keys sides [:base :ours :theirs]))
    (= :name-clash kind) (assoc :detail {:name (:name sides)})
    (= :decision kind) (assoc :decision (:decision/id subject)
                              :detail (update-vals sides #(some-> % decision decisions/as-side)))
    (kinds/conflict? {:kind kind}) (assoc :of (:kind/name subject) :attributes (:entity/attributes subject))
    (= :kind kind) (assoc :detail (update-vals sides #(some-> % kinds/of-api)))
    error (assoc :error error)
    (= :entity kind) (assoc :entity (:entity/id subject)
                            :detail (update-vals sides #(some-> % (dissoc :change/id) (->> (into {} (map (fn [[a v]] [a (cond (= :text (:type (spec-of a))) (cond-> v (prose/text? v) prose/made) (or (:ordered? (spec-of a)) (= :data (:type (spec-of a)))) v (vector? v) (set v) :else v)])))))))
    (= :asset kind) (assoc :path (:asset/path subject))))

(defn graph
  "The graph of a change whose entities are `es`, by collection, as
  `api.shape/entities` gives them (with or without :change/id)."
  [{:keys [namespaces vars definitions methods extensions files assets decisions platforms kinds entities conflicts]}]
  (let [g* (volatile! {:namespaces (into {} (for [{:ns/keys [id name external?]} namespaces]
                                              [id {:id id :name name :external? (boolean external?)}]))
                       :vars (into {} (for [{:var/keys [id ns name macro? external? definition]} vars]
                                        [id (cond-> {:id id :ns ns :name name :macro? (boolean macro?)
                                                     :external? (boolean external?)}
                                              definition (assoc :unit definition))]))
                       :requires {} :files {} :units {}
                       :assets (into {} (for [{:asset/keys [path content executable?]} assets]
                                          [path {:path path :content content :executable? (boolean executable?)}]))})
        nss (by :ns/id namespaces)]
    (doseq [{:ns/keys [id requires]} namespaces :when (seq requires)]
      (vswap! g* assoc-in [:requires id] (mapv #(require-of g* id %) requires)))
    ;; the requires are the entities': none is added for a reference's spelling
    (let [requires (:requires @g*)
          file-ids (into {} (for [f files] [(:file/path f) (random-uuid)]))
          ns-of (into {} (for [f files] [(:file/path f) (:file/ns f)]))
          units (vec (for [[k es] {:definitions definitions :methods methods :extensions extensions}, e es]
                          (let [path (get e (keyword (second (unit-kinds k)) "file"))]
                            (unit g* k (file-ids path) (ns-of path) e))))
          ns-units (into {} (for [f files :when (:file/ns f)]
                              [(:file/ns f) (ns-unit g* requires (file-ids (:file/path f)) (nss (:file/ns f)))]))
          heads (into {} (for [f files :when (seq (:file/head f))]
                           (let [[its] (items g* (:file/ns f) (:file/head f) nil [])]
                             [(:file/path f) {:id (random-uuid) :file (file-ids (:file/path f)) :kind :head :anchor nil :items its}])))
          by-id (into {} (map (juxt :id identity)) (concat units (vals ns-units) (vals heads)))
          side-unit (fn [e] (let [k (some #(when (contains? e (keyword (second (unit-kinds %)) "id")) %) (keys unit-kinds))
                                  path (get e (keyword (second (unit-kinds k)) "file"))]
                              (unit g* k (file-ids path) (ns-of path) e)))
          spec-of (into {} (map :kind/attributes) kinds)
          cs (mapv #(conflict side-unit spec-of %) conflicts)
          sides (for [c cs, [_ u] (:sides c) :when u] u)]
      (-> @g*
          (assoc :units (merge by-id (into {} (map (juxt :id identity)) sides)))
          (assoc :files (into {} (for [{:file/keys [path dialect ns order]} files
                                       :let [fid (file-ids path)]]
                                   [fid (cond-> {:id fid :path path :dialect dialect
                                                 :units (vec (concat (some-> (heads path) :id vector)
                                                                     (for [x order] (or (:id (ns-units x)) x))))}
                                          ns (assoc :ns ns))])))
          (assoc :requires requires)
          (decisions/with-decisions
           (into {} (map (juxt :decision/id decision)) decisions))
          (platforms/with-platforms
           (into {} (for [{:platform/keys [name in]} platforms] [name (platforms/made name in)])))
          (kinds/with-kinds
           (into {} (map (juxt :kind/name kinds/of-api)) kinds)
           (let [of (into {} (comp (map kinds/of-api) (map (juxt kinds/id-key identity))) kinds)]
             (reduce (fn [m e]
                       (let [a (kinds/id-in e)
                             k (or (of a) (throw (ex-info (str "Of a kind that is not declared: " (pr-str (kinds/entity-link e))) {:type :invalid-mutation})))]
                         (assoc-in m [(:name k) (get e a)] (kinds/fitting k (dissoc e :change/id)))))
                     {} entities)))
          (cond-> (seq cs) (assoc :conflicts (into {} (for [c cs] [(:id c) (update c :sides #(some-> % (update-vals :id)))]))))))))
