(ns robertluo.clodolt.kinds
  "Kinds of things a project declares for itself, tickets say, and those things,
  its entities, kept with its code (docs/data-model.md, Kinds). In a graph, no key
  when there are none:

    :kinds    {:tickets {:name :tickets
                         :attributes {:ticket/title {:type :string :required? true}
                                      :ticket/state {:type [:enum :open :closed]}
                                      :ticket/labels {:type :string :many? true}}}}
    :entities {:tickets {id {:ticket/id id :ticket/title \"…\" :ticket/labels #{\"ui\"}}}}

  The attributes of a kind share a namespace, no other kind's; `id` in it is what an
  entity is known by, a UUID made for it. Every entity fits its kind, in every graph."
  (:require [clojure.set :as set]
            [clojure.string :as str]))

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

(def reserved
  "What the API calls its own: no kind has such a name."
  #{:project :registry :grants :changes :branches :commits :operations :kinds :entities
    :namespaces :vars :definitions :methods :extensions :files :assets :decisions :platforms :conflicts
    :references :diffs :affected :stale-uses :untested :violations :history})

(def reserved-namespaces
  "Those of CloDolt's own attributes: no kind has its attributes in one."
  #{"affected" "asset" "author" "boolean" "branch" "change" "code" "comment" "commit" "conditional" "conflict" "db"
    "decision" "definition" "diff" "doc" "entity" "eval" "extension" "file" "grant" "history" "keyword" "kind" "literal"
    "map" "meta" "method" "move" "name" "node" "ns" "op" "platform" "project" "ref" "reference" "require" "result"
    "setting" "stale" "symbol" "tagged" "text" "unit" "untested" "user" "var" "violation"})

(defn own?
  "Whether a kind may be called `k`."
  {:examples {[:tickets] true, [:vars] false, [:a/b] false, ["tickets"] false, [:files/text] false, [:Tickets] false}}
  [k]
  (boolean (and (simple-keyword? k) (re-matches #"[a-z][a-z0-9-]*" (name k)) (not (reserved k)))))

(defn own-id?
  "Whether attribute `a` is what entities of some kind are known by."
  {:examples {[:ticket/id] true, [:ticket/title] false, [:change/id] false, [:id] false, ["ticket/id"] false}}
  [a]
  (and (qualified-keyword? a) (= "id" (name a)) (not (reserved-namespaces (namespace a)))))

(defn id-in
  "The attribute by which map `m` says which entity it is, nil when it does not."
  {:examples {[{:change/id "k" :ticket/id 1}] :ticket/id, [{:change/id "k"}] nil, [nil] nil}}
  [m]
  (first (filter own-id? (keys m))))

(defn id-key
  "What the entities of kind `k` are known by."
  {:examples '{[{:name :tickets :attributes {:ticket/title {:type :string}}}] :ticket/id}}
  [{:keys [attributes]}]
  (keyword (namespace (key (first attributes))) "id"))

;; ---------------------------------------------------------------------------
;; Values

(def ^:private types
  "Per type of an attribute: what stores it, whether a value is of it, and that
  value as it is kept."
  {:string {:stored :string :is? string?}
   :int {:stored :long :is? int? :as long}
   :double {:stored :double :is? #(and (number? %) (Double/isFinite (double %))) :as double}
   :boolean {:stored :boolean :is? boolean?}
   :keyword {:stored :keyword :is? keyword?}
   :inst {:stored :instant :is? inst? :as #(java.util.Date/from (java.time.Instant/ofEpochMilli (inst-ms %)))}
   :uuid {:stored :uuid :is? uuid?}})

(defn- type-of
  "What is known of type `t`, nil when it is none."
  [t]
  (if (and (vector? t) (= :enum (first t)))
    (when (and (next t) (every? keyword? t) (apply distinct? (rest t))) {:stored :keyword :is? (set (rest t))})
    (types t)))

(defn- kept
  "Value `v` as an entity keeps it in attribute `a`, which is as `spec` says; nil
  for none."
  {:examples {[:t/x {:type :int} 3] 3
              [:t/x {:type :double} 3] 3.0
              [:t/x {:type :string :many? true} ["b" "a" "b"]] #{"a" "b"}
              [:t/x {:type :string :many? true} []] nil
              [:t/x {:type :string} nil] nil}}
  [a {:keys [type many?]} v]
  (let [{:keys [is? as] :or {as identity}} (type-of type)
        one (fn [x] (if (is? x) (as x) (refuse :invalid-mutation "Not a value of " a ", " (pr-str type) ": " (pr-str x))))]
    (cond (nil? v) nil
          (not many?) (one v)
          (or (set? v) (sequential? v)) (not-empty (into #{} (map one) v))
          :else (refuse :invalid-mutation a " takes several values, a vector of them: " (pr-str v)))))

;; ---------------------------------------------------------------------------
;; Kinds

(defn- made-attribute [a spec]
  (when-not (and (qualified-keyword? a) (not= "id" (name a)))
    (refuse :invalid-mutation "Not an attribute of a kind: " (pr-str a) "; it is one like :ticket/title"))
  (when (reserved-namespaces (namespace a)) (refuse :invalid-mutation "Attributes in " (namespace a) " are CloDolt's own: " a))
  (when-not (map? spec) (refuse :invalid-mutation a " is described by a map, {:type :string}"))
  (when-let [k (first (remove #{:type :required? :many?} (keys spec)))]
    (refuse :invalid-mutation "Nothing known as " (pr-str k) " of attribute " a ": there are :type, :required? and :many?"))
  (when-not (type-of (:type spec))
    (refuse :invalid-mutation "No type " (pr-str (:type spec)) " for " a ": there are " (str/join ", " (sort (keys types))) " and [:enum keyword …]"))
  (doseq [k [:required? :many?]]
    (when-not (contains? #{nil true false} (k spec)) (refuse :invalid-mutation k " of " a " is true or false")))
  (into {:type (:type spec)} (filter val) (select-keys spec [:required? :many?])))

(defn made
  "Kind `name` whose entities have `attributes`, checked."
  {:examples '{[:tickets {:ticket/title {:type :string :required? true :many? false}}]
               {:name :tickets :attributes {:ticket/title {:type :string :required? true}}}}}
  [name attributes]
  (when-not (own? name)
    (refuse :invalid-mutation "No name of a kind: " (pr-str name)
            (if (reserved name) ", which is CloDolt's own" "; it is one like :tickets")))
  (when-not (and (map? attributes) (seq attributes)) (refuse :invalid-mutation "Kind " name " has attributes: {:ticket/title {:type :string}}"))
  (let [made (into {} (for [[a spec] attributes] [a (made-attribute a spec)]))]
    (when (next (distinct (map namespace (keys made)))) (refuse :invalid-mutation "The attributes of kind " name " share one namespace"))
    {:name name :attributes made}))

(defn stored
  "The attributes a database keeps the entities of `kinds`, by name, in: {attribute
  {:type :many? :id?}}."
  {:examples '{[{:tickets {:name :tickets :attributes {:ticket/n {:type :int} :ticket/state {:type [:enum :open] :many? true}}}}]
               {:ticket/id {:type :uuid :id? true} :ticket/n {:type :long :many? false} :ticket/state {:type :keyword :many? true}}}}
  [kinds]
  (into {} (mapcat (fn [k]
                     (cons [(id-key k) {:type :uuid :id? true}]
                           (for [[a {:keys [type many?]}] (:attributes k)] [a {:type (:stored (type-of type)) :many? (boolean many?)}]))))
        (vals kinds)))

(defn with-kinds
  "Graph `g` with `kinds`, by name, and `entities`, by kind and id; no key for none."
  [g kinds entities]
  (let [entities (into {} (filter (comp seq val)) entities)]
    (cond-> (dissoc g :kinds :entities)
      (seq kinds) (assoc :kinds kinds)
      (seq entities) (assoc :entities entities))))

(defn carried
  "Graph `g`, made of the files of a view of graph `old`, with what they do not say."
  [g old]
  (with-kinds g (:kinds old) (:entities old)))

(defn names "The kinds of graphs `gs`, in order." [& gs] (sort (distinct (mapcat (comp keys :kinds) gs))))

;; ---------------------------------------------------------------------------
;; Entities that fit

(defn fitting
  "Entity `e` as kind `k` keeps it; a refusal when it does not fit."
  [{:keys [name attributes] :as k} e]
  (let [id (id-key k)
        said (dissoc e id)
        known (into {} (for [[a v] said
                             :let [spec (or (attributes a) (refuse :invalid-mutation "Kind " name " has no attribute " a))
                                   v (kept a spec v)]
                             :when (some? v)]
                         [a v]))]
    (when-not (uuid? (get e id)) (refuse :invalid-mutation "Not an id of " name ": " (pr-str (get e id))))
    (when-let [a (first (sort (for [[a {:keys [required?]}] attributes :when (and required? (not (contains? known a)))] a)))]
      (refuse :invalid-mutation "One of " name " has no " a ", which is required: " (get e id)))
    (assoc known id (get e id))))

(defn check
  "Throws unless the kinds of graph `g` are kinds, and its entities are kept as
  theirs keeps them. Those graph `base`, known to be right, has too are not read."
  [{:keys [kinds entities]} base]
  (when-not (and (identical? kinds (:kinds base)) (identical? entities (:entities base)))
    (doseq [[n k] kinds]
      (when-not (= k (made n (:attributes k))) (refuse :invalid-mutation "Kind " n " is not as kinds are kept")))
    (when-let [[ns] (first (filter #(< 1 (val %)) (frequencies (map (comp namespace id-key) (vals kinds)))))]
      (refuse :invalid-mutation "Two kinds have their attributes in " ns))
    (doseq [[n es] entities
            :let [k (or (get kinds n) (refuse :invalid-mutation "Entities of a kind that is not declared: " (or n (keys (first (vals es))))))
                  same-kind? (= k (get-in base [:kinds n]))]
            [id e] es
            :when (not (and same-kind? (identical? e (get-in base [:entities n id]))))]
      (when-not (and (= id (get e (id-key k))) (= e (fitting k e)))
        (refuse :invalid-mutation "One of " n " is not as its kind keeps it: " id)))))

;; ---------------------------------------------------------------------------
;; Writing

(defn- the-kind [g n] (or (get-in g [:kinds n]) (refuse :not-found "No kind " n " is declared in this change")))

(defn- put-kind [g n attributes]
  (let [k (made n attributes)]
    (when-let [other (first (for [[m o] (:kinds g) :when (and (not= m n) (= (id-key o) (id-key k)))] m))]
      (refuse :invalid-mutation "Kind " other " has its attributes in " (namespace (id-key k)) " already"))
    (when-let [es (seq (get-in g [:entities n]))]
      (when (not= (id-key k) (id-key (the-kind g n))) (refuse :invalid-mutation "Kind " n " has entities: its attributes stay in their namespace"))
      (doseq [[id e] es]
        (when (not= e (fitting k e)) (refuse :invalid-mutation "One of " n " would not be as it is: " id))))
    (assoc-in g [:kinds n] k)))

(defn declared
  "Graph `g` with kind `n` declared, `create?`, or given the attributes `v` says, which
  are all it has then; nil `v` takes it out. Refused when an entity would not fit."
  [g create? n v]
  (when (and create? (get-in g [:kinds n])) (refuse :invalid-mutation "Kind " n " is declared"))
  (when-not create? (the-kind g n))
  (cond (some? v) (put-kind g n (:kind/attributes v))
        (seq (get-in g [:entities n])) (refuse :invalid-mutation "Kind " n " has entities: delete them first")
        :else (with-kinds g (dissoc (:kinds g) n) (:entities g))))

(defn edited
  "Graph `g` with write `[q v]` on the entities of kind `n` done, `id` being which it
  is about: attributes `v` says are as it says, nil taking one out."
  [g n q v id]
  (let [k (the-kind g n)
        there (get-in g [:entities n id])
        stated (dissoc v :change/id)]
    (when-let [a (id-in (or q v))]
      (when (not= a (id-key k)) (refuse :invalid-mutation "One of " n " is known by " (id-key k) ", not " a)))
    (when (and q (not there)) (refuse :not-found "None of " n " is " id))
    (when (and (nil? q) there) (refuse :invalid-mutation "One of " n " is " id " already"))
    (when (and q (contains? stated (id-key k))) (refuse :invalid-mutation "The id of an entity stays"))
    (if (nil? v)
      (with-kinds g (:kinds g) (update (:entities g) n dissoc id))
      (assoc-in g [:entities n id] (fitting k (assoc (merge there stated) (id-key k) id))))))

;; ---------------------------------------------------------------------------
;; Merging

(defn- merged-map
  "Maps `ours` and `theirs`, both from `base`, as one, key by key; nil for none, where
  one side took it out and the other left it. `clash` answers for a key both sides
  wrote, of its three values."
  {:examples {[nil nil {:a 1} {:b 2}] {:a 1 :b 2}
              [nil {:a 1} {:a 1 :b 2} {:a 3}] {:a 3 :b 2}
              [nil {:a 1} nil {:a 1}] nil
              [nil nil {:a 1} nil] {:a 1}}}
  [clash base ours theirs]
  (cond
    (= ours theirs) ours
    (= ours base) theirs
    (= theirs base) ours
    ;; taken out here, changed there: it stays
    (nil? ours) theirs
    (nil? theirs) ours
    :else (into {} (for [k (distinct (mapcat keys [ours theirs]))
                         :let [[b o t] (map #(get % k) [base ours theirs])
                               v (cond (= o t) o, (= o b) t, (= t b) o, :else (clash k b o t))]
                         :when (some? v)]
                     [k v]))))

(defn merged
  "What a merge of graphs has of kinds and their entities: {:kinds :entities}. What
  both sides wrote is theirs both, attribute by attribute; several values are those
  either side added, less those either took out. One attribute both sides wrote
  differently is refused: no such conflict can be kept yet."
  [base ours theirs]
  (let [gs [base ours theirs]
        clash (fn [what] (fn [a & _] (refuse :conflict "Both sides wrote " a " of " what " differently, which cannot be merged yet")))
        kinds (into {} (for [n (apply names gs)
                             :let [of #(get-in % [:kinds n :attributes])
                                   attributes (apply merged-map (clash (str "kind " n)) (map of gs))]
                             :when attributes]
                         [n {:name n :attributes attributes}]))
        one (fn [n id]
              (apply merged-map
                     (fn [a b o t]
                       (if (every? #(or (nil? %) (set? %)) [b o t])
                         (let [[b o t] (map set [b o t])]
                           (not-empty (set/union (set/intersection o t) (set/difference o b) (set/difference t b))))
                         ((clash (str "one of " n ", " id)) a)))
                     (map #(get-in % [:entities n id]) gs)))
        entities (into {} (for [n (distinct (mapcat (comp keys :entities) gs))]
                            [n (into {} (for [id (distinct (mapcat #(keys (get-in % [:entities n])) gs))
                                              :let [e (one n id)] :when e]
                                          [id e]))]))
        ;; a kind taken out on one side is there while something is of it
        kinds (into kinds (for [[n es] entities :when (and (seq es) (not (kinds n)))]
                            [n (some #(get-in % [:kinds n]) [ours theirs])]))]
    {:kinds kinds :entities entities}))
