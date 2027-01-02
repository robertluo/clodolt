(ns robertluo.clodolt.api.unshape
  "The graph of a change from its entities in the API's shapes: the inverse
  of `api.shape`, for a client that holds a change's entities (a live
  replica) and needs its files: `view/render` prints the graph this builds.

  What the API leaves out is made up: node ids, file and unit ids that
  are not entity ids (a file, its head, a namespace's form), and how macros
  were expanded. Printing does not need them."
  (:require [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.prose :as prose]))

(def ^:private unit-kinds
  {:definitions [:def "definition"] :methods [:method "method"] :extensions [:extend "extension"]})

(defn- kind-in "Which of `unit-kinds` the entity `e` of a unit is of." [e]
  (some (fn [[_ [_ prefix :as k]]] (when (contains? e (keyword prefix "id")) k)) unit-kinds))

(defn- unit-id [e] (get e (keyword (second (kind-in e)) "id")))

(defn- unit
  "Entity `e` of a definition, method or extension, open."
  [e]
  (let [[kind prefix] (kind-in e), a #(get e (keyword prefix %))]
    {:id (a "id") :kind kind :file (a "file") :macros (a "macros")
     :before (shape/open-nodes (a "before")) :form (some-> (a "form") shape/open-node) :after (shape/open-nodes (a "after"))
     :vars (a "vars") :var (or (a "multi") (a "protocol"))}))

(defn- ns-parts [{:ns/keys [meta more-meta doc clauses requires-at before after]}]
  {:before (shape/open-nodes before) :after (shape/open-nodes after)
   :meta (some-> meta shape/open-node) :more-meta (shape/open-nodes more-meta) :doc (some-> doc shape/open-node)
   :clauses (shape/open-nodes clauses) :requires-at requires-at})

(defn- require-of [r]
  (cond-> (shape/open-require r)
    (and (:require/origin r) (not (:require/form r))) (assoc-in [:edge :origin] (:require/origin r))))

(defn- decision [{:decision/keys [id name why about where check enforced? reports passes]}]
  (cond-> {:id id :name name :why why :about (set (map decisions/link about))}
    where (assoc :where (decisions/rule-of where))
    check (assoc :check check)
    enforced? (assoc :enforced? true)
    reports (assoc :reports (decisions/examples-of reports))
    passes (assoc :passes (decisions/examples-of passes))))

(defn- conflict [spec-of {:conflict/keys [id kind subject labels sides error definitions]}]
  (cond-> {:id id :kind kind :labels labels}
    (= :unit kind) (assoc :unit (:definition/id subject)
                          :sides (update-vals sides #(some-> % unit-id)))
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
  (let [spec-of (into {} (map :kind/attributes) kinds)]
    (-> (clj/assemble
         {:namespaces (into {} (for [{:ns/keys [id name external?]} namespaces]
                                 [id {:id id :name name :external? (boolean external?)}]))
          :vars (into {} (for [{:var/keys [id ns name macro? external? definition]} vars]
                           [id (cond-> {:id id :ns ns :name name :macro? (boolean macro?) :external? (boolean external?)}
                                 definition (assoc :unit definition))]))
          :requires (into {} (for [{:ns/keys [id requires]} namespaces :when (seq requires)] [id (map require-of requires)]))
          :forms (into {} (map (juxt :ns/id ns-parts)) namespaces)
          :files (for [{:file/keys [path dialect ns head order]} files]
                   {:path path :dialect dialect :ns ns :head (shape/open-nodes head) :order order})
          :units (map unit (concat definitions methods extensions
                                   (for [c conflicts :when (= :unit (:conflict/kind c)), e (vals (:conflict/sides c)) :when e] e)))})
        (assoc :assets (into {} (for [{:asset/keys [path content executable?]} assets]
                                  [path {:path path :content content :executable? (boolean executable?)}])))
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
        (cond-> (seq conflicts) (assoc :conflicts (into {} (map (comp (juxt :id identity) #(conflict spec-of %))) conflicts))))))
