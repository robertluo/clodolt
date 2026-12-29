(ns robertluo.clodolt.web.own
  "Things of the kinds a project declares, tickets say (docs/data-model.md, Kinds), as
  any of them can be shown: nothing here knows of one kind. Pure.")

(defn id-attribute
  "The attribute that entity `e` is known by: `:ticket/id`."
  [e]
  (first (filter #(and (= "id" (name %)) (not= :change/id %)) (keys e))))

(defn link "What entity `e` is known by, as a reference to it says it." [e] (select-keys e [(id-attribute e)]))

(defn id [e] (get e (id-attribute e)))

(defn index
  "What the pages look up of kinds `kinds` and their entities `entities`, nil while these
  are not here: {:kinds {name kind} :of {link entity} :by-kind {name [entity]}
  :kind-of {id-attribute name}}."
  [kinds entities]
  (let [kind-of (into {} (for [{:kind/keys [name attributes]} kinds] [(keyword (namespace (key (first attributes))) "id") name]))]
    {:kinds (into (sorted-map) (map (juxt :kind/name identity)) kinds)
     :kind-of kind-of
     :of (into {} (map (juxt link identity)) entities)
     :by-kind (group-by (comp kind-of id-attribute) entities)}))

(defn naming
  "The attribute of `kind` that says what one of it is called: :title or :name, if it has
  one."
  [{:kind/keys [attributes]}]
  (some (fn [n] (first (for [[a {:keys [type many?]}] attributes :when (and (= n (name a)) (= :string type) (not many?))] a))) ["title" "name"]))

(defn title
  "What to call entity `e` of `kind`: its :title or :name, else the first text it has,
  else the start of its id."
  [kind e]
  (let [texts (for [[a {:keys [type many?]}] (sort-by (comp str key) (:kind/attributes kind))
                    :when (and (= :string type) (not many?) (seq (get e a)))]
                a)]
    (if-let [a (or (some #{(naming kind)} texts) (first texts))] (get e a) (subs (str (id e)) 0 8))))

(defn said
  "What entity `e` says, its id aside: [[attribute value]], in order."
  [e]
  (sort-by (comp str key) (dissoc e :change/id (id-attribute e))))

(defn changed
  "What of an entity or a kind differs between `old` and `new`: [[attribute old new]]."
  [old new]
  (for [a (sort-by str (distinct (mapcat keys [old new]))) :when (and (not= :change/id a) (not= (get old a) (get new a)))]
    [a (get old a) (get new a)]))
