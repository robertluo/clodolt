(ns robertluo.clodolt.web.own
  "Things of the kinds a project declares, tickets say (docs/data-model.md, Kinds), as
  any of them can be shown: nothing here knows of one kind. Pure."
  (:require [clojure.string :as str]))

(defn id-attribute
  "The attribute that entity `e` is known by: `:ticket/id`."
  [e]
  (first (filter #(and (= "id" (name %)) (not= :change/id %)) (keys e))))

(defn link "What entity `e` is known by, as a reference to it says it." [e] (select-keys e [(id-attribute e)]))

(defn id [e] (get e (id-attribute e)))

(defn index
  "What the pages look up of kinds `kinds` and their entities `entities`, nil
  while these are not here: {:kinds {name kind} :of {link entity} :by-kind {name
  [entity]} :kind-of {id-attribute name}}."
  [kinds entities]
  (let [kind-of (into {} (for [{:kind/keys [name attributes]} kinds] [(keyword (namespace (key (first attributes))) "id") name]))]
    {:kinds (into (sorted-map) (map (juxt :kind/name identity)) kinds)
     :kind-of kind-of
     :of (into {} (map (juxt link identity)) entities)
     :by-kind (group-by (comp kind-of id-attribute) entities)}))

(defn but-data
  "Per kind of `kinds`, by name, the attributes that hold no data; nil when none
  of them has any that does."
  {:examples {[[{:kind/name :t :kind/attributes {:t/b {:type :int} :t/a {:type :data}}} {:kind/name :u :kind/attributes {:u/a {:type :int}}}]] {:t [:t/b] :u [:u/a]}
              [[{:kind/name :u :kind/attributes {:u/a {:type :int}}}]] nil, [nil] nil}}
  [kinds]
  (let [holds? (fn [[_ {:keys [type]}]] (= :data type))]
    (when (some (comp (partial some holds?) :kind/attributes) kinds)
      (into {} (for [{:kind/keys [name attributes]} kinds] [name (vec (sort (map key (remove holds? attributes))))])))))

(defn data?
  "Whether attribute `a` of `index`'s kinds has data, a value of any shape."
  {:examples {[{:kinds {:t {:kind/attributes {:t/a {:type :data} :t/b {:type :int}}}}} :t/a] true
              [{:kinds {:t {:kind/attributes {:t/a {:type :data} :t/b {:type :int}}}}} :t/b] false, [nil :t/a] false}}
  [index a]
  (boolean (some #(= :data (get-in % [:kind/attributes a :type])) (vals (:kinds index)))))

(defn text?
  "Whether value `v` is a text that links to code: strings and links, which have
  a :name."
  [v]
  (boolean (and (sequential? v) (some :name v))))

(defn first-line
  "The first line of text `v` that says something."
  [v]
  (let [s (if (text? v) (apply str (map #(or (:name %) %) v)) v)]
    (or (first (remove str/blank? (str/split-lines s))) "")))

(defn naming
  "The attribute of `kind` that says what one of it is called: :title or :name,
  or its :path, if it has one."
  [{:kind/keys [attributes]}]
  (some (fn [n] (first (for [[a {:keys [type many?]}] attributes :when (and (= n (name a)) (#{:string :text} type) (not many?))] a))) ["title" "name" "path"]))

(defn title
  "What to call entity `e` of `kind`: its :title or :name, else the first text
  it has, else the start of its id."
  [kind e]
  (let [texts (for [[a {:keys [type many?]}] (sort-by (comp str key) (:kind/attributes kind))
                    :when (and (#{:string :text} type) (not many?) (seq (get e a)))]
                a)]
    (if-let [a (or (some #{(naming kind)} texts) (first texts))] (first-line (get e a)) (subs (str (id e)) 0 8))))

(defn parts
  "The attribute by which entities of `kind`, which are files, have their parts
  in order, nil for a kind that is none."
  {:examples {[{:kind/format {:markdown ["*"]} :kind/attributes {:page/path {:type :string} :page/sections {:type [:ref :section/id] :many? true :ordered? true}}}] :page/sections
              [{:kind/attributes {:a/b {:type [:ref :c/id] :many? true :ordered? true}}}] nil}}
  [{:kind/keys [format attributes]}]
  (when format (first (sort (for [[a {:keys [type ordered?]}] attributes :when (and ordered? (vector? type))] a)))))

(defn said
  "What entity `e` says, its id aside: [[attribute value]], in order."
  [e]
  (sort-by (comp str key) (dissoc e :change/id (id-attribute e))))

(defn changed
  "What of an entity or a kind differs between `old` and `new`: [[attribute old
  new]]."
  [old new]
  (for [a (sort-by str (distinct (mapcat keys [old new]))) :when (and (not= :change/id a) (not= (get old a) (get new a)))]
    [a (get old a) (get new a)]))
