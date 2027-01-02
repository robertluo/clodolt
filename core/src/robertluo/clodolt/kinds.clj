(ns robertluo.clodolt.kinds
  "Kinds of things a project declares for itself, tickets say, and those things,
  its entities, kept with its code (docs/data-model.md, Kinds). In a graph, no key
  when there are none:

    :kinds    {:tickets {:name :tickets
                         :attributes {:ticket/title {:type :string :required? true}
                                      :ticket/state {:type [:enum :open :closed]}
                                      :ticket/labels {:type :string :many? true}}}}
    ;; and, where it has one, how two sides of an entity are merged, as text:
    ;; {… :merge \"(fn [base ours theirs] {:ticket/votes …})\"}
    :entities {:tickets {id {:ticket/id id :ticket/title \"…\" :ticket/labels #{\"ui\"}}}}

  The attributes of a kind share a namespace, no other kind's; `id` in it is what an
  entity is known by, a UUID made for it. Every entity fits its kind, in every graph.
  In a directory each kind is a file, with all there is of it (`path`).

  A kind whose entities are files themselves has `:format {:markdown [\"docs/*.md\"]}`, and
  one of what those are made of `:part-of :pages` (`robertluo.clodolt.formats`)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [robertluo.clodolt.data :as data]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.functions :as functions]
            [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.parts :as parts]
            [robertluo.clodolt.prose :as prose]))

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

(def reserved
  "What the API calls its own: no kind has such a name."
  #{:project :registry :grants :changes :branches :remotes :commits :operations :kinds :entities
    :namespaces :vars :definitions :methods :extensions :files :assets :decisions :platforms :conflicts
    :references :mentions :diffs :affected :dead-names :stale-uses :untested :unused :violations :history :totals})

(def reserved-namespaces
  "Those of CloDolt's own attributes: no kind has its attributes in one."
  #{"affected" "asset" "author" "boolean" "branch" "change" "code" "comment" "commit" "conditional" "conflict" "db" "dead"
    "decision" "definition" "diff" "doc" "entity" "eval" "extension" "file" "grant" "history" "keyword" "kind" "literal"
    "map" "mention" "meta" "method" "move" "name" "node" "ns" "op" "platform" "project" "ref" "reference" "remote" "require" "result"
    "setting" "stale" "symbol" "tagged" "text" "total" "unit" "untested" "unused" "user" "var" "violation"})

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

(defn- link?
  "Whether `v` says what is referred to as the API does, by its id, known by one of the
  attributes `ks`."
  {:examples {[#{:ticket/id} {:ticket/id #uuid "0000000a-0000-0000-0000-000000000000"}] true, [#{:ticket/id} {:var/id #uuid "0000000a-0000-0000-0000-000000000000"}] false
              [#{:ticket/id} {:ticket/id "a"}] false, [#{:ticket/id} {}] false, [#{:ticket/id} nil] false}}
  [ks v]
  (boolean (and (map? v) (= 1 (count v)) (ks (key (first v))) (uuid? (val (first v))))))

(def ^:private types
  "Per type of an attribute: what stores it, whether a value is of it, and that
  value as it is kept."
  {:string {:stored :string :is? string?}
   :text {:stored :string :is? prose/text? :as prose/made}
   :int {:stored :long :is? int? :as long}
   :double {:stored :double :is? #(and (number? %) (Double/isFinite (double %))) :as double}
   :data {:stored :string :is? (complement data/stranger) :as data/made}
   :boolean {:stored :boolean :is? boolean?}
   :keyword {:stored :keyword :is? keyword?}
   :inst {:stored :instant :is? inst? :as #(java.util.Date/from (java.time.Instant/ofEpochMilli (inst-ms %)))}
   :uuid {:stored :uuid :is? uuid?}})

(defn- type-of
  "What is known of type `t`, nil when it is none."
  [t]
  (if (vector? t)
    (let [[what & of] t]
      (when (and of (apply distinct? of))
        (case what
          :enum (when (every? keyword? of) {:stored :keyword :is? (set of)})
          :ref (when (every? #(or (#{:var/id :ns/id} %) (own-id? %)) of) {:stored :ref :is? (partial link? (set of))})
          nil)))
    (types t)))

(defn- ref? [{:keys [type]}] (and (vector? type) (= :ref (first type))))
(defn- text? [{:keys [type]}] (= :text type))
(defn- data? [{:keys [type]}] (= :data type))

(defn data-in
  "The attributes of kind `k` whose values are data."
  {:examples {[{:attributes {:t/a {:type :data} :t/b {:type :int}}}] [:t/a]}}
  [k]
  (for [[a spec] (:attributes k) :when (data? spec)] a))

(defn- kept
  "Value `v` as an entity keeps it in attribute `a`, which is as `spec` says; nil
  for none. Several values are a set, or a vector where their order counts."
  {:examples {[:t/x {:type :int} 3] 3
              [:t/x {:type :string :many? true :ordered? true} ["b" "a" "b"]] ["b" "a"]
              [:t/x {:type :string :many? true :ordered? true} #{"b" "a"}] ["a" "b"]
              [:t/x {:type :double} 3] 3.0
              [:t/x {:type :string :many? true} ["b" "a" "b"]] #{"a" "b"}
              [:t/x {:type :string :many? true} []] nil
              [:t/x {:type :string} nil] nil}}
  [a {:keys [type many? ordered?]} v]
  (let [{:keys [is? as] :or {as identity}} (type-of type)
        whole (fn [x] (if-let [{:keys [at value]} (data/stranger x)]
                        (refuse :invalid-mutation "Not data in " a ", at " (pr-str at) ": " (some-> value class .getName) ", " (let [s (pr-str value)] (subs s 0 (min 80 (count s)))))
                        (data/made x)))
        one (fn [x] (if (is? x) (as x) (refuse :invalid-mutation "Not a value of " a ", " (pr-str type) ": " (pr-str x))))]
    (cond (nil? v) nil
          (= :data type) (whole v)
          (not many?) (one v)
          (or (set? v) (sequential? v)) (not-empty (if ordered? (into [] (comp (map one) (distinct)) (cond->> v (set? v) (sort-by pr-str))) (into #{} (map one) v)))
          :else (refuse :invalid-mutation a " takes several values, a vector of them: " (pr-str v)))))

;; ---------------------------------------------------------------------------
;; Kinds

(defn- rule?
  "Whether an attribute may have the way to merge it that it says, if it does."
  {:examples {[{:type :string}] true
              [{:type :string :many? true :merge :union}] true, [{:type :string :merge :union}] false
              [{:type :int :merge :max}] true, [{:type :string :merge :max}] false, [{:type :int :many? true :merge :max}] false
              [{:type [:enum :a :b] :merge [:furthest :a :b]}] true, [{:type [:enum :a :b] :merge [:furthest :a :c]}] false
              [{:type :keyword :merge [:furthest :a :c]}] true, [{:type :keyword :merge [:furthest]}] false}}
  [{:keys [type many? merge]}]
  (boolean
   (cond (nil? merge) true
         (= :union merge) many?
         many? false
         (#{:max :min} merge) (#{:int :double :inst} type)
         (and (vector? merge) (= :furthest (first merge)) (next merge) (apply distinct? (rest merge)))
         (every? (cond (= :keyword type) keyword? (and (vector? type) (= :enum (first type))) (set (rest type)) :else (constantly false)) (rest merge)))))

(defn- made-attribute [a spec]
  (when-not (and (qualified-keyword? a) (not= "id" (name a)))
    (refuse :invalid-mutation "Not an attribute of a kind: " (pr-str a) "; it is one like :ticket/title"))
  (when (reserved-namespaces (namespace a)) (refuse :invalid-mutation "Attributes in " (namespace a) " are CloDolt's own: " a))
  (when-not (map? spec) (refuse :invalid-mutation a " is described by a map, {:type :string}"))
  (when-let [k (first (remove #{:type :required? :many? :ordered? :merge} (keys spec)))]
    (refuse :invalid-mutation "Nothing known as " (pr-str k) " of attribute " a ": there are :type, :required?, :many?, :ordered? and :merge"))
  (when-not (type-of (:type spec))
    (refuse :invalid-mutation "No type " (pr-str (:type spec)) " for " a ": there are " (str/join ", " (sort (keys types))) ", [:enum keyword …] and [:ref :var/id :ns/id :ticket/id …]"))
  (when (and (ref? spec) (:required? spec))
    (refuse :invalid-mutation a " cannot be required: what it refers to may be deleted"))
  (when (and (text? spec) (:many? spec)) (refuse :invalid-mutation a " is one text: :many? is of other types"))
  (when (and (data? spec) (or (:many? spec) (:ordered? spec))) (refuse :invalid-mutation a " is one value, which may be a vector or a set: :many? is of other types"))
  (when (and (:ordered? spec) (not (:many? spec))) (refuse :invalid-mutation a " is one value: :ordered? is of :many?"))
  (doseq [k [:required? :many? :ordered?]]
    (when-not (contains? #{nil true false} (k spec)) (refuse :invalid-mutation k " of " a " is true or false")))
  (when-not (rule? spec)
    (refuse :invalid-mutation "Not a way to merge " a ", " (pr-str (dissoc spec :merge)) ": " (pr-str (:merge spec))
            "; there are :union, of :many? values, :max and :min, of an :int, :double or :inst, and [:furthest keyword …], of keywords or an :enum's"))
  (into {:type (:type spec)} (filter val) (select-keys spec [:required? :many? :ordered? :merge])))

(defn made
  "Kind `name` whose entities have `attributes`, and are merged by `merge`, text or a
  form, nil for none; checked."
  {:examples '{[:tickets {:ticket/title {:type :string :required? true :many? false}} nil]
               {:name :tickets :attributes {:ticket/title {:type :string :required? true}}}}}
  [name attributes merge]
  (when-not (own? name)
    (refuse :invalid-mutation "No name of a kind: " (pr-str name)
            (if (reserved name) ", which is CloDolt's own" "; it is one like :tickets")))
  (when-not (and (map? attributes) (seq attributes)) (refuse :invalid-mutation "Kind " name " has attributes: {:ticket/title {:type :string}}"))
  (let [made (into {} (for [[a spec] attributes] [a (made-attribute a spec)]))]
    (when (next (distinct (map namespace (keys made)))) (refuse :invalid-mutation "The attributes of kind " name " share one namespace"))
    (let [text (if (or (nil? merge) (string? merge)) merge (functions/text merge))]
      (some-> text (functions/made 3))
      (cond-> {:name name :attributes made} text (assoc :merge text)))))

(defn format?
  "Whether `x` says of which format files are, and where: globs."
  {:examples {[{:markdown ["docs/*.md"]}] true, [{:markdown []}] false, [{:markdown "a"}] false, [{}] false, [nil] false, [{:a ["b"] :c ["d"]}] false}}
  [x]
  (boolean (and (map? x) (= 1 (count x)) (let [[f globs] (first x)] (and (simple-keyword? f) (vector? globs) (seq globs) (every? #(and (string? %) (seq %)) globs))))))

(defn of-api
  "The kind that entity `e` of the API is."
  [{:kind/keys [name attributes merge format part-of]}]
  (cond-> (made name attributes merge) format (assoc :format format) part-of (assoc :part-of part-of)))

(defn stored
  "The attributes a database keeps the entities of `kinds`, by name, in: {attribute
  {:type :many? :id? :edn?}}, `:edn?` where that is text to be read."
  {:examples '{[{:tickets {:name :tickets :attributes {:ticket/n {:type :int} :ticket/state {:type [:enum :open] :many? true}}}}]
               {:ticket/id {:type :uuid :id? true} :ticket/n {:type :long :many? false} :ticket/state {:type :keyword :many? true}}}}
  [kinds]
  (into {} (mapcat (fn [k]
                     (cons [(id-key k) {:type :uuid :id? true}]
                           (for [[a {:keys [type many? ordered?]}] (:attributes k)]
                             [a (if (or ordered? (#{:text :data} type)) {:type :string :many? false :edn? true} {:type (:stored (type-of type)) :many? (boolean many?)})]))))
        (vals kinds)))

(defn with-kinds
  "Graph `g` with `kinds`, by name, and `entities`, by kind and id; no key for none."
  [g kinds entities]
  (let [entities (into {} (filter (comp seq val)) entities)]
    (cond-> (dissoc g :kinds :entities)
      (seq kinds) (assoc :kinds kinds)
      (seq entities) (assoc :entities entities))))

;; ---------------------------------------------------------------------------
;; References

(defn links
  "What value `v` of an attribute refers to; a text is a vector, and so are values in order."
  {:examples '{[#{{:var/id 1}}] #{{:var/id 1}}, [{:var/id 1}] [{:var/id 1}], [nil] nil, [[:a {:b/id 1}]] [{:b/id 1}], [["`" {:var/id 1 :short 1} "`"]] [{:var/id 1}]}}
  [v]
  (cond (set? v) v (vector? v) (prose/links v) v [v]))

(defn there?
  "`(fn [link])`: whether graph `g` has what `link` refers to. What is a library's is
  not the project's to refer to: it is there only while code uses it."
  [{:keys [vars namespaces kinds entities]}]
  (let [kind-of (into {} (for [[n k] kinds :when (:attributes k)] [(id-key k) n]))]
    (fn [link]
      (let [[a id] (first link)]
        (case a
          :var/id (boolean (some-> (get vars id) :external? not))
          :ns/id (boolean (some-> (get namespaces id) :external? not))
          (contains? (get entities (kind-of a)) id))))))

(defn- referring
  "The kinds of graph `g` that have references, or text, which may: {name [attribute]}."
  [g]
  (into {} (for [[n {:keys [attributes]}] (:kinds g), :let [as (sort (for [[a spec] attributes :when (or (ref? spec) (text? spec))] a))] :when (seq as)] [n as])))

(defn refers?
  "Whether attribute `a` of the entities of kind `n` in graph `g` is a reference, or a text."
  [g n a]
  (let [spec (get-in g [:kinds n :attributes a])] (or (ref? spec) (text? spec))))

(defn pruned
  "Graph `g` with no entity referring to what is not in it any more. In a text its name
  stays: the one it had in the first of graphs `befores` that has it."
  [g & befores]
  (let [there? (there? g)
        name-of (apply prose/namer g befores)
        spec-of (fn [n a] (get-in g [:kinds n :attributes a]))
        kept (fn [n e a]
               (let [v (get e a)]
                 (cond (every? there? (links v)) e
                       (text? (spec-of n a)) (assoc e a (prose/pruned there? name-of v))
                       (or (set? v) (vector? v)) (if-let [left (not-empty (into (empty v) (filter there?) v))] (assoc e a left) (dissoc e a))
                       :else (dissoc e a))))
        ;; a side of a conflict may be taken when no graph there is has the name
        told (fn [n e] (reduce (fn [e [a v]] (cond->> e (and (vector? v) (text? (spec-of n a))) (#(kept n % a)))) e e))]
    (cond-> (reduce (fn [g [n as]]
                      (cond-> g (get-in g [:entities n]) (update-in [:entities n] update-vals #(reduce (partial kept n) % as))))
                    g (referring g))
      (:conflicts g) (update :conflicts update-vals (fn [c] (cond-> c (= :entity (:kind c)) (update :detail update-vals #(some->> % (told (:of c))))))))))

(defn teller
  "`(fn [kind entity])`: an entity of graph `g` as the API tells it, several values being a
  vector, and a text's links having their names."
  [g]
  (let [name-of (prose/namer g)]
    (fn [n e]
      (into {} (for [[a v] e]
                 [a (cond (data? (get-in g [:kinds n :attributes a])) v
                          (set? v) (vec (if (map? (first v)) (sort-by (comp str first) v) (sort v)))
                          (and (vector? v) (text? (get-in g [:kinds n :attributes a]))) (prose/told name-of v)
                          :else v)])))))

(defn relinked
  "Graph `g` with the names in its texts looked up again."
  [g]
  (let [find (prose/finder g)]
    (reduce (fn [g [n k]]
              (let [as (for [[a spec] (:attributes k) :when (text? spec)] a)]
                (cond-> g
                  (and (seq as) (get-in g [:entities n]))
                  (update-in [:entities n] update-vals (fn [e] (reduce (fn [e a] (cond-> e (contains? e a) (update a #(prose/linked find %)))) e as))))))
            g (:kinds g))))

(defn mentions
  "The entities of graph `g` that refer to what `link` says, {:var/id id} say, kind by
  kind: [[kind attributes entity]]; nil when that is not there."
  [g link]
  (when ((there? g) link)
    (for [[n as] (sort-by key (referring g))
          [_ e] (sort-by key (get-in g [:entities n]))
          :let [by (filterv #(some #{link} (links (get e %))) as)]
          :when (seq by)]
      [n by e])))

(defn carried
  "Graph `g`, made of the files of a view of graph `old`, with what they do not say."
  [g old]
  (pruned (with-kinds g (:kinds old) (:entities old)) old))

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

(defn path "Where kind `n` is in a directory." [n] (str "clodolt/" (name n) ".edn"))

(defn path-key
  "The attribute that says where one of kind `k`, which is files, is." [k] (keyword (namespace (id-key k)) "path"))

(defn file-paths "Where the entities of graph `g` that are files are." [g]
  (for [[n k] (:kinds g) :when (and (:format k) (:attributes k)), e (vals (get-in g [:entities n]))] (get e (path-key k))))

(defn paths-told
  "`file-paths` of a graph told as entities of the API."
  {:examples '{[{:kinds [{:kind/name :pages :kind/attributes {:page/path {}} :kind/format {:a ["*"]}} {:kind/name :b :kind/attributes {:b/path {}}}]
                 :entities [{:page/id 1 :page/path "a"} {:b/id 2 :b/path "b"}]}] ["a"]}}
  [{:keys [kinds entities]}]
  (let [at (for [{:kind/keys [attributes format]} kinds :when format] (path-key {:attributes attributes}))]
    (vec (for [e entities, a at :when (contains? e a)] (get e a)))))

(defn in-files
  "The kinds of graph `g` that a directory has a file of, in order." [g] (remove #(get-in g [:kinds % :part-of]) (names g)))

(defn check
  "Throws unless the kinds of graph `g` are kinds, and its entities are kept as
  theirs keeps them. Those graph `base`, known to be right, has too are not read, but
  for what they refer to."
  [{:keys [kinds entities] :as g} base]
  (when-not (and (identical? kinds (:kinds base)) (identical? entities (:entities base)))
    (doseq [[n k] kinds]
      (when-not (and (= (dissoc k :format :part-of) (made n (:attributes k) (:merge k)))
                     (or (nil? (:format k)) (format? (:format k)))
                     (or (nil? (:part-of k)) (get-in kinds [(:part-of k) :format]))) (refuse :invalid-mutation "Kind " n " is not as kinds are kept")))
    (when-let [[ns] (first (filter #(< 1 (val %)) (frequencies (map (comp namespace id-key) (vals kinds)))))]
      (refuse :invalid-mutation "Two kinds have their attributes in " ns))
    (doseq [[n es] entities
            :let [k (or (get kinds n) (refuse :invalid-mutation "Entities of a kind that is not declared: " (or n (keys (first (vals es))))))
                  same-kind? (= k (get-in base [:kinds n]))]
            [id e] es
            :when (not (and same-kind? (identical? e (get-in base [:entities n id]))))]
      (when-not (and (= id (get e (id-key k))) (= e (fitting k e)))
        (refuse :invalid-mutation "One of " n " is not as its kind keeps it: " id))))
  (when-let [clash (when (seq kinds) (some (into #{} (map path) (in-files g)) (map :path (vals (:files g)))))]
    (refuse :invalid-mutation "A file is at " clash ", which is where a directory has the kind of that name"))
  (let [there? (there? g)]
    (doseq [[n as] (referring g), [id e] (get entities n), a as, link (links (get e a))]
      (when-not (there? link) (refuse :invalid-mutation "Dangling reference: " a " of " id " refers to " (pr-str link) ", which is not in the graph")))))

;; ---------------------------------------------------------------------------
;; Writing

(defn conflict?
  "Whether conflict `c` is about a kind, or an entity of one."
  [c]
  (contains? #{:kind :entity} (:kind c)))

(defn- the-kind [g n] (or (get-in g [:kinds n]) (refuse :not-found "No kind " n " is declared in this change")))

(defn settled
  "Graph `g` without those conflicts of kinds that `about?` answers for: what they are
  about is deleted."
  [g about?]
  (let [left (into {} (remove (fn [[_ c]] (and (conflict? c) (about? c)))) (:conflicts g))]
    (if (seq left) (assoc g :conflicts left) (dissoc g :conflicts))))

(defn- put-kind [g n {:keys [attributes merge] :as kind}]
  (let [k (into (made n attributes merge) (select-keys kind [:format :part-of]))]
    (when-let [other (first (for [[m o] (:kinds g) :when (and (not= m n) (= (id-key o) (id-key k)))] m))]
      (refuse :invalid-mutation "Kind " other " has its attributes in " (namespace (id-key k)) " already"))
    (when-let [es (seq (get-in g [:entities n]))]
      (when (not= (id-key k) (id-key (the-kind g n))) (refuse :invalid-mutation "Kind " n " has entities: its attributes stay in their namespace"))
      (doseq [[id e] es]
        (when (not= e (fitting k e)) (refuse :invalid-mutation "One of " n " would not be as it is: " id))))
    (assoc-in g [:kinds n] k)))

(defn declared
  "Graph `g` with kind `n` declared, `create?`, or changed, as `v` says: `:kind/attributes`
  are all it has then; nil `v` takes it out. Refused when an entity would not fit."
  [g create? n v]
  (when (and create? (get-in g [:kinds n])) (refuse :invalid-mutation "Kind " n " is declared"))
  (when-not create? (the-kind g n))
  (cond (some? v) (put-kind g n (cond-> (get-in g [:kinds n])
                                       (contains? v :kind/attributes) (assoc :attributes (:kind/attributes v))
                                       (contains? v :kind/merge) (assoc :merge (:kind/merge v))))
        (seq (get-in g [:entities n])) (refuse :invalid-mutation "Kind " n " has entities: delete them first")
        :else (with-kinds (settled g #(= n (:of %))) (dissoc (:kinds g) n) (:entities g))))

(defn- unchanged
  "Throws unless entity `e` of kind `k` has what `was` says a write read of it, by
  attribute or path into one; `as-kept` is how `e` keeps what is said of an attribute."
  [k e was as-kept]
  (when-not (and (map? was) (every? #(or (keyword? %) (and (vector? %) (seq %))) (keys was)))
    (refuse :invalid-mutation ":entity/was says what was read, by attribute or by path: {[:ticket/learnt :checks] […]}"))
  (doseq [[p v] was, :let [[a & path] (if (vector? p) p [p])
                           spec (or (get-in k [:attributes a]) (refuse :invalid-mutation "Kind " (:name k) " has no attribute " a))]]
    (when (and path (not (data? spec))) (refuse :invalid-mutation "No parts are in " a ", which is no :data"))
    (when-not (if path (= (data/at (get e a) path) (data/made v)) (= (get e a) (kept a spec (as-kept a v))))
      (refuse :conflict "One of " (:name k) " has something else at " (pr-str p) " by now: " (get e (id-key k))))))

(defn only
  "`(fn [e])`: of entity `e` of kind `k`, as `teller` tells it, what `wanted` says, its
  id aside: attributes, and paths into those that are data, each found again by
  the same path. What `e` has not is absent. Throws when `k` can have no such."
  [k wanted]
  (when-not (and (sequential? wanted) (every? #(or (keyword? %) (and (vector? %) (seq %))) wanted))
    (refuse :invalid-mutation ":entity/only says what is wanted, attributes or paths: [:ticket/title [:ticket/learnt :checks]]"))
  (let [paths (map #(if (vector? %) % [%]) wanted)
        ;; what is within another that is wanted comes with it
        paths (remove (fn [p] (some #(and (not= p %) (= % (take (count %) p))) paths)) paths)]
    (doseq [[a & path] paths :when (not= a (id-key k)), :let [spec (get-in k [:attributes a])]]
      (when-not spec (refuse :invalid-mutation "Kind " (:name k) " has no attribute " (pr-str a)))
      (when (and path (not (data? spec))) (refuse :invalid-mutation "No parts are in " a ", which is no :data")))
    (fn [e] (reduce (fn [out p] (cond-> out (data/there? e p) (assoc-in p (data/at e p)))) (select-keys e [(id-key k)]) paths))))

(defn- by-attribute
  "What write `v` says of entity `e` of kind `k`, each attribute whole: a path
  into one, `[:ticket/learnt :checks]`, writes that part of what `e` has there."
  [k e v]
  (let [paths (group-by (comp first key) (filter (comp vector? key) v))]
    (reduce (fn [v [a parts]]
              (when-not (data? (get-in k [:attributes a])) (refuse :invalid-mutation "No parts are in " (pr-str a) ", which is no :data of " (:name k)))
              (when (contains? v a) (refuse :invalid-mutation a " is written whole, and a part of it"))
              (assoc v a (data/with-parts (get e a) (map (fn [[p x]] [(subvec p 1) x]) parts))))
            (into {} (remove (comp vector? key)) v) paths)))

(defn edited
  "Graph `g` with write `[q v]` on the entities of kind `n` done, `id` being which it
  is about: attributes `v` says are as it says, nil taking one out, and so are parts
  of one that is data, by their paths. It is refused when what `:entity/was` in
  `q` says is not so."
  [g n q v id]
  (let [k (the-kind g n)
        there (get-in g [:entities n id])
        find (prose/finder g)
        as-kept (fn [a v] (if (and (text? (get-in k [:attributes a])) (prose/text? v)) (prose/linked find v) v))
        stated (into {} (for [[a v] (by-attribute k there (dissoc v :change/id))] [a (as-kept a v)]))]
    (when-let [a (id-in (or q v))]
      (when (not= a (id-key k)) (refuse :invalid-mutation "One of " n " is known by " (id-key k) ", not " a)))
    (when (and q (not there)) (refuse :not-found "None of " n " is " id))
    (when (and (nil? q) there) (refuse :invalid-mutation "One of " n " is " id " already"))
    (when (contains? q :entity/was) (unchanged k there (:entity/was q) as-kept))
    (when (and q (contains? stated (id-key k))) (refuse :invalid-mutation "The id of an entity stays"))
    (if (nil? v)
      (pruned (with-kinds (settled g #(= id (:entity %))) (:kinds g) (update (:entities g) n dissoc id)) g)
      (let [e (fitting k (assoc (merge there stated) (id-key k) id))
            g (assoc-in g [:entities n id] e)]
        (when-let [link (first (remove (there? g) (for [[a spec] (:attributes k) :when (and (or (ref? spec) (text? spec)) (contains? stated a)), link (links (get e a))] link)))]
          (refuse :not-found "Nothing of the project is " (pr-str link) ", to refer to"))
        g))))

;; ---------------------------------------------------------------------------
;; Merging

(defn- of-both
  "What two sides made of the several values `b`: those either added, less those either
  took out, `o`'s first."
  {:examples {[[1 2] [1 3] [1 2 4]] [1 3 4], [nil [1] [2]] [1 2], [[1] [] []] []}}
  [b o t]
  (let [[b? o? t?] (map set [b o t])]
    (vec (concat (remove #(and (b? %) (not (t? %))) o) (remove #(or (b? %) (o? %)) t)))))

(defn- by-rule
  "What attribute `a`, which both sides wrote differently, is by the rule of its `spec`:
  [value], or nil where none tells."
  {:examples {[{:type :int :merge :max} 1 2 3] [3]
              [{:type :int :merge :min} 9 2 3] [2]
              [{:type :int :merge :max} 1 nil 3] nil
              [{:type [:enum :open :fixed :closed] :merge [:furthest :open :fixed :closed]} :open :closed :fixed] [:closed]
              [{:type [:enum :open :fixed :closed] :merge [:furthest :open :fixed]} :open :closed :fixed] nil
              [{:type :string :many? true} #{"a" "b"} #{"a" "c"} #{"b"}] [#{"c"}]
              [{:type :string :many? true} #{"a"} nil #{"a" "b"}] [#{"b"}]
              [{:type :string} "a" "b" "c"] nil}}
  [{:keys [merge]} b o t]
  (let [ordered? (some #(every? % [o t]) [number? inst?])
        far (when (vector? merge) (zipmap (rest merge) (range)))]
    (cond
      (every? #(or (nil? %) (set? %)) [b o t]) [(not-empty (set (of-both b o t)))]
      (and (= :max merge) ordered?) [(if (neg? (compare o t)) t o)]
      (and (= :min merge) ordered?) [(if (pos? (compare o t)) t o)]
      (and far (far o) (far t)) [(if (< (far o) (far t)) t o)])))

(defn- attempt [f] (try [(f)] (catch clojure.lang.ExceptionInfo _ nil)))

(defn- merged-spec
  "What two sides made of what attribute `a` is: [spec clash?], ours standing where both
  wrote one thing of it differently."
  [a b o t]
  (cond
    (or (= o t) (= t b)) [o false]
    (= o b) [t false]
    ;; taken out here, changed there: it stays
    (not (and o t)) [(or o t) false]
    :else
    (let [listing? (fn [k tag] (every? #(and (vector? %) (= tag (first %))) (map k [o t])))
          one (fn [k]
                (let [[x y z] (map k [b o t])]
                  (cond (or (= y z) (= z x)) [y]
                        (= y x) [z]
                        (or (listing? k :enum) (listing? k :ref) (listing? k :furthest)) [(into [(first y)] (of-both (when (vector? x) (rest x)) (rest y) (rest z)))])))
          fields (into {} (map (juxt identity one)) [:type :required? :many? :ordered? :merge])
          spec (when (every? some? (vals fields)) (attempt #(made-attribute a (into {} (filter (comp some? val)) (update-vals fields first)))))]
      ;; each side's may be right, and the two together nothing
      (if spec [(first spec) false] [o true]))))

(defn- merged-map
  "Maps `b`, `o` and `t` as one, key by key, `(one k b o t)` answering [value clash?]:
  [map clashing-keys]. Nil where one side took it out and the other left it; where that
  changed it, it stays."
  [one b o t]
  (cond
    (or (= o t) (= t b)) [o []]
    (= o b) [t []]
    (not (and o t)) [(or o t) []]
    :else (let [all (for [k (sort (distinct (mapcat keys [o t])))] [k (one k (get b k) (get o k) (get t k))])]
            [(into {} (for [[k [v]] all :when (some? v)] [k v]))
             (vec (for [[k [_ clash?]] all :when clash?] k))])))

(defn- merged-data
  "`parts/merged` of data that both sides wrote; where one took all of it out, that
  is what they do not agree on."
  [b o t side]
  (if (and (some? o) (some? t)) (parts/merged b o t side) {:value (case side :ours o :theirs t :base b) :paths [[]]}))

(defn- merged-value [attributes]
  (fn [a b o t]
    (cond (or (= o t) (= t b)) [o false]
          (= o b) [t false]
          (data? (attributes a)) (let [{:keys [value paths]} (merged-data b o t :ours)] [value (boolean (seq paths))])
          (:ordered? (attributes a)) (let [[v clash?] (clj/merged-list b o t)] [(not-empty v) clash?])
          (and (text? (attributes a)) (every? vector? [b o t])) (if-let [v (prose/merged b o t)] [v false] [o true])
          :else (if-let [[v] (by-rule (attributes a) b o t)] [v false] [o true]))))

(defn- as-kind-keeps
  "Value `v` of attribute `a` as `spec` keeps it, one value for several or several for
  one where that says the same: [value], nil when it does not fit."
  [a {:keys [many?] :as spec} v]
  (let [several? (or (set? v) (and (vector? v) (not (text? spec))))
        v (cond (data? spec) v
                (and many? (not several?)) #{v}
                (and (not many?) several? (= 1 (count v))) (first v)
                :else v)]
    (attempt #(kept a spec v))))

(defn- widened
  "`attributes` with what entities `es` have that one side took out while the other
  used it: an attribute, as `was` has it, a value of an `:enum`, what a `:ref` may be to."
  [attributes was es]
  (reduce (fn [attributes [a v]]
            (let [{:keys [type] :as spec} (or (attributes a) (was a))
                  vs (cond (set? v) v (vector? v) (set v) :else #{v})
                  used (cond (not (vector? type)) nil
                             (and (= :enum (first type)) (every? keyword? vs)) vs
                             (and (ref? spec) (every? map? vs)) (distinct (mapcat keys vs)))]
              (assoc attributes a (cond-> spec used (assoc :type (into type (sort (remove (set (rest type)) used))))))))
          attributes (for [e es, [a v] e :when (not (own-id? a))] [a v])))

(defn- made-to-fit
  "A merge's kind and entities {id [entity clashing error]} so that each fits: a value of
  another type than the merged kind says is out of its entity, clashing, and what
  some entity has not is not required any more: {:attributes :clash :entities}."
  [attributes was entities]
  (let [attributes (widened attributes was (map first (vals entities)))
        entities (update-vals entities
                              (fn [[e clash error]]
                                (reduce-kv (fn [[e clash error] a v]
                                             (if (own-id? a)
                                               [e clash error]
                                               (if-let [[v] (as-kind-keeps a (attributes a) v)] [(assoc e a v) clash error] [(dissoc e a) (conj clash a) error])))
                                           [e clash error] e)))
        lacking (sort (for [[a {:keys [required?]}] attributes
                            :when (and required? (some (fn [[e]] (not (contains? e a))) (vals entities)))]
                        a))]
    {:attributes (reduce #(update %1 %2 dissoc :required?) attributes lacking) :clash lacking :entities entities}))

(defn- decided
  "What `f`, a kind's merge function, says of an entity whose sides are `b`, `o` and `t`:
  {:value {attribute value}}, nil for one there is none of, or {:error}, where it fails
  or what it says is nothing the kind, of `attributes`, may have."
  [f attributes sides]
  (let [{:keys [value error]} (apply functions/answer f sides)
        id (id-in (second sides))
        fitted (fn []
                 (when-not (or (nil? value) (map? value)) (refuse :invalid-mutation "It answers no map of attributes: " (pr-str value)))
                 (when-not (= (get value id (get (second sides) id)) (get (second sides) id)) (refuse :invalid-mutation "It changes the id"))
                 (into {} (for [[a v] (dissoc value id)
                                :let [{:keys [required?] :as spec} (or (attributes a) (refuse :invalid-mutation "It answers " (pr-str a) ", which is no attribute of the kind"))
                                      v (kept a spec v)]]
                            (if (and required? (nil? v)) (refuse :invalid-mutation "It leaves no " a ", which is required") [a v]))))]
    (if error {:error error} (try {:value (fitted)} (catch clojure.lang.ExceptionInfo e {:error (ex-message e)})))))

(defn- merged-entity
  "[entity clashing error] of the sides `b`, `o` and `t` of an entity, nil where there is
  none, by the kind's `f`, if it has one, and its `attributes`. What `f` says nothing of
  is merged as without it; all is where it fails, what both sides wrote differently
  being in conflict then."
  [f attributes [b o t :as sides]]
  (let [[e clash] (merged-map (merged-value attributes) b o t)]
    (if-not (and f o t (not= o t) (not= o b) (not= t b))
      [e clash]
      (let [{:keys [value error]} (decided f attributes sides)]
        (if error
          [e (vec (sort (for [a (distinct (mapcat keys [o t])) :let [[x y z] (map #(get % a) sides)] :when (and (not= y z) (not= x y) (not= x z))] a))) error]
          [(reduce-kv (fn [e a v] (if (nil? v) (dissoc e a) (assoc e a v))) e value) (vec (remove #(contains? value %) clash))])))))

(defn merged-format
  "Where the files of a kind are that `b`, `o` and `t` have as its format: what
  either side added is there, what either took out is not."
  {:examples {[{:a ["x" "y"]} {:a ["x" "y" "z"]} {:a ["y"]}] {:a ["y" "z"]}
              [nil {:a ["x"]} {:a ["y"]}] {:a ["x" "y"]}
              [nil {:a ["x"]} nil] {:a ["x"]}
              [{:a ["x"]} {:a ["y"]} {:b ["x"]}] {:a ["y"]}}}
  [b o t]
  (if (and o t (= (keys o) (keys t)))
    (let [[f] (keys o), globs (map #(get % f) [b o t])]
      {f (vec (or (not-empty (apply of-both globs)) (get o f)))})
    (or o t)))

(defn- merged-kind
  "Kind `n` and its entities in a merge of graphs `gs`: {:attributes :merge :clash
  :entities}, entities {id [entity clashing error]}; no `:attributes` when it is gone."
  [gs n]
  (let [of #(get-in % [:kinds n :attributes])
        [attributes clash] (apply merged-map merged-spec (map of gs))
        was (let [[b o t] (map of gs)] (merge b t o))
        [how how-clash?] (let [[b o t] (map #(get-in % [:kinds n :merge]) gs)
                               [_ o? t?] (map #(contains? (:kinds %) n) gs)]
                           (cond (not o?) [t] (not t?) [o] (or (= o t) (= t b)) [o] (= o b) [t] :else [o true]))
        clash (cond-> (vec clash) how-clash? (conj :kind/merge))
        ;; where its files are: what either side added, less what either took out
        format (apply merged-format (map #(get-in % [:kinds n :format]) gs))
        part-of (some #(get-in % [:kinds n :part-of]) (rest gs))
        ;; one of a kind both sides lost is of no kind
        f (some-> how (functions/made 3))
        entities (into {} (for [id (sort (distinct (mapcat #(keys (get-in % [:entities n])) gs)))
                                :let [[e :as m] (merged-entity f (or attributes was) (map #(get-in % [:entities n id]) gs))]
                                :when e]
                            [id m]))
        ;; one taken out on one side is there while something is of it
        attributes (or attributes (when (seq entities) (some of (rest gs))))
        spaces (distinct (map namespace (concat (keys attributes) (mapcat (comp keys first) (vals entities)))))]
    (when (next spaces)
      (refuse :conflict "Kind " n " has its attributes in " (str/join " on one side, in " spaces) " on the other: that cannot be merged"))
    (assoc (if (every? #(= attributes (of %)) (rest gs))
             {:attributes attributes :clash clash :entities entities}
             (update (made-to-fit attributes was entities) :clash #(vec (sort (distinct (concat clash %))))))
           :merge how :format format :part-of part-of)))

(defn merged
  "What a merge of graphs has of kinds and their entities: {:kinds :entities
  :conflicts}. What both sides wrote is there, attribute by attribute; one both wrote
  differently is as its rule (`:merge`) says, or a conflict, ours standing:

    {:id :kind :entity :of kind :entity id :attributes [a] :labels :detail {:base :ours :theirs}}
    {:id :kind :kind :of kind :attributes [a] :labels :detail {:base :ours :theirs}}

  `:attributes` being those in conflict (of a kind, `:kind/merge` too), `:detail` all of
  the entity or kind as each side has it, and `:error` why the kind's merge function
  told nothing."
  [base ours theirs labels id-fn]
  (let [gs [base ours theirs]
        sides (fn [path] (zipmap [:base :ours :theirs] (map #(get-in % path) gs)))
        all (into {} (for [n (apply names gs), :let [k (merged-kind gs n)] :when (:attributes k)] [n k]))
        conflict (fn [n attributes path more]
                   (merge {:id (id-fn) :of n :attributes attributes :labels labels :detail (sides path)} more))]
    {:kinds (into {} (for [[n {:keys [attributes merge format part-of]}] all]
                         [n (cond-> {:name n :attributes attributes} merge (assoc :merge merge) format (assoc :format format) part-of (assoc :part-of part-of))]))
     :entities (into {} (for [[n {:keys [entities]}] all] [n (update-vals entities first)]))
     :conflicts (vec (for [n (sort (keys all))
                           :let [{:keys [clash entities]} (all n)]
                           c (concat (when (seq clash) [(conflict n clash [:kinds n] {:kind :kind})])
                                     (for [[id [_ clash error]] (sort-by key entities) :when (or (seq clash) error)]
                                       (conflict n (vec (sort (distinct clash))) [:entities n id]
                                                 (cond-> {:kind :entity :entity id} error (assoc :error error)))))]
                       c))}))

(defn subject
  "What conflict `c` is about, in words."
  {:examples '{[{:kind :kind :of :tickets :attributes [:ticket/a :ticket/b]}] "tickets, :ticket/a :ticket/b"
               [{:kind :entity :of :tickets :entity #uuid "0000000a-0000-0000-0000-000000000000" :attributes [:ticket/a]}] "tickets 0000000a, :ticket/a"
               [{:kind :kind :of :tickets :attributes []  :error "Why"}] "tickets (Why)"}}
  [{:keys [of entity attributes error]}]
  (str (name of) (when entity (str " " (subs (str entity) 0 8)))
       (when (seq attributes) (str ", " (str/join " " attributes)))
       (when error (str " (" error ")"))))

(defn clashing-paths
  "Where in the data of the entity that conflict `c` of graph `g` is about both sides
  wrote something differently: [[attribute & path]], as it is with ours standing."
  [g {:keys [of attributes detail]}]
  (let [in-data (set (data-in (get-in g [:kinds of])))]
    (vec (for [a attributes :when (in-data a)
               p (:paths (apply merged-data (conj (mapv #(get (detail %) a) [:base :ours :theirs]) :ours)))]
           (into [a] p)))))

(defn take-side
  "Graph `g` with what conflict `c` is about as `side` has it: the attributes in
  conflict, the others staying, and of data the parts in conflict. An entity deleted since is there again. Refused when
  something would not fit."
  [g {:keys [kind of entity attributes detail]} side]
  (let [in-data (when (= :entity kind) (filter (set (data-in (the-kind g of))) attributes))
        there (reduce (fn [e a] (assoc e a (:value (apply merged-data (conj (mapv #(get (detail %) a) [:base :ours :theirs]) side)))))
                      (get detail side) in-data)
        with (fn [m said] (reduce (fn [m a] (if-some [v (get said a)] (assoc m a v) (dissoc m a))) m attributes))]
    (if (= :kind kind)
      (let [k (update (the-kind g of) :attributes with (:attributes there))]
        (put-kind g of (cond-> (update k :attributes dissoc :kind/merge) (some #{:kind/merge} attributes) (assoc :merge (:merge there)))))
      (let [k (the-kind g of)
            now (or (get-in g [:entities of entity]) (:ours detail) (:theirs detail))]
        ;; what a side refers to may be gone since
        (pruned (assoc-in g [:entities of entity] (fitting k (with now there))) g)))))

;; ---------------------------------------------------------------------------
;; In a file

(defn entity-link "What entity `e` is known by, as what refers to it says it." [e] (select-keys e [(id-in e)]))

(defn- written
  "Value `v` of an attribute as a file has it: several in a vector, what is code by its
  name, which another project has too, `name-of` writing it in a text, which `spec` may
  say it is; data is laid out from column `at` on."
  [g name-of spec at v]
  (cond (data? spec) (data/laid v at)
        (set? v) (str "[" (str/join " " (sort (map (partial written g name-of nil at) v))) "]")
        (string? v) (decisions/quoted v)
        (text? spec) (decisions/quoted (prose/spelled name-of v))
        (vector? v) (str "[" (str/join " " (map (partial written g name-of nil at) v)) "]")
        (and (map? v) (:var/id v)) (pr-str (decisions/name-of g [:var (:var/id v)]))
        (and (map? v) (:ns/id v)) (pr-str (decisions/name-of g [:ns (:ns/id v)]))
        :else (pr-str v)))

(defn- in-lines
  "Entity `m` of a kind of `attributes`, its key `k` first, a line each, `indent` in."
  [g name-of attributes indent k m]
  (str "{" (str/join (str "\n" (apply str (repeat (inc indent) " ")))
                     (for [[a v] (sort-by (fn [[a]] [(if (= a k) 0 1) (str a)]) m)] (str a " " (written g name-of (attributes a) (+ indent 2 (count (str a))) v))))
       "}"))

(defn- text
  "The file of kind `n` of graph `g`. `tag-of` names a conflict in it, by its id."
  [g tag-of n]
  (let [{:keys [attributes merge format] :as k} (get-in g [:kinds n])
        conflicts (group-by :entity (filter #(and (conflict? %) (= n (:of %))) (vals (:conflicts g))))
        name-of (prose/namer g)
        one-line (fn [x] (pr-str (if (map? x) (into {} (for [[a v] x] [a (cond (data? (attributes a)) (data/ordered v) (set? v) (vec (sort-by str v)) (and (vector? v) (text? (attributes a))) (prose/spelled name-of v) :else v)])) x)))
        marks (fn [entity indent]
                (str/join (for [{:keys [id labels detail attributes error]} (sort-by (comp str :id) (conflicts entity))
                                :let [there (:theirs detail)]]
                            (str ";; " (tag-of id) ": " (if (seq attributes) (str (str/join " " attributes) " written on both sides") "written on both sides")
                                 (when error (str " (" (str/replace error #"\s+" " ") ")")) ", this is as on " (:ours labels) "; on " (:theirs labels) ": "
                                 (one-line (if entity (select-keys there attributes) there)) "; delete this line once resolved\n" indent))))]
    (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false, *print-meta* false]
      (str ";; The " (name n) " of this project, and what they are: kept by CloDolt with its code\n"
           ";; (docs/data-model.md, Kinds).\n"
           (marks nil "")
           "{:kind/name " n
           (if format
             (str "\n :kind/format " (pr-str format) "}\n")
             (str
           "\n :kind/attributes\n {" (str/join "\n  " (for [[a spec] (sort-by (comp str key) attributes)]
                                                     (str a " {" (str/join " " (for [f [:type :required? :many? :ordered? :merge] :when (f spec)] (str f " " (pr-str (f spec))))) "}")))
           "}"
           (when merge (str "\n :kind/merge\n " (decisions/quoted merge)))
           "\n :entities\n ["
           (str/join "\n\n  " (for [[id e] (sort-by (comp str key) (get-in g [:entities n]))] (let [m (marks id "  ")] (str (when (seq m) "\n  ") m (in-lines g name-of attributes 2 (id-key k) e)))))
           "]}\n"))))))

(defn texts
  "The files of the kinds of graph `g`: {path text}."
  [g tag-of]
  (into {} (for [n (in-files g)] [(path n) (text g tag-of n)])))

(defn- read-edn [text] (try (edn/read-string text) (catch Exception _ nil)))

(defn file-of
  "The kind that the file at `path`, holding `text`, of a view of graph `old` is of: one
  `old` has, or one the file says it is. Nil for none: it is data of the project's."
  {:examples '{[{} "clodolt/tickets.edn" "{:kind/name :tickets}"] :tickets, [{:kinds {:tickets {}}} "clodolt/tickets.edn" "{"] :tickets
               [{} "clodolt/tickets.edn" "{:a 1}"] nil, [{} "clodolt/tickets.edn" "{"] nil, [{} "tickets.edn" "{:kind/name :tickets}"] nil
               [{} "clodolt/decisions.edn" "{:kind/name :decisions}"] nil}}
  [old path text]
  (let [n (some-> (re-matches #"clodolt/([^/]+)\.edn" path) second keyword), said (delay (read-edn text))]
    (when (and n (own? n) (not (get-in old [:kinds n :part-of])) (or (get-in old [:kinds n]) (and (map? @said) (contains? @said :kind/name)))) n)))

(defn- parsed
  "What file `text` of kind `n` says: {:kind :entities}, entities as the file has them. One
  that is files has no attributes yet: they are its format's."
  [n text]
  (let [bad (fn [& s] (apply refuse :invalid-mutation (path n) ": " s))
        {:kind/keys [attributes merge format] :keys [entities] :as m} (try (edn/read-string text) (catch Exception e (bad "does not read: " (ex-message e))))]
    (when-not (and (map? m) (= n (:kind/name m))) (bad "is a map with :kind/name " n))
    (when-let [k (first (remove (if format #{:kind/name :kind/format} #{:kind/name :kind/attributes :kind/merge :entities}) (keys m)))] (bad "no " (pr-str k) " in a kind"))
    (when-not (and (or (nil? entities) (vector? entities)) (every? map? entities)) (bad ":entities is a vector of maps"))
    (when-not (or (nil? merge) (string? merge)) (bad ":kind/merge is a string"))
    (when-not (or (nil? format) (format? format)) (bad ":kind/format is one format and where its files are, {:markdown [\"docs/*.md\"]}"))
    {:kind (if format {:name n :format format} (try (made n attributes merge) (catch clojure.lang.ExceptionInfo e (bad (ex-message e))))) :entities entities}))

(defn same-text?
  "Whether files holding `a` and `b` say the same, layout aside."
  [a b]
  (let [comments (fn [s] (filter #(str/starts-with? % ";") (map str/trim (str/split-lines s))))]
    (and (= (read-edn a) (read-edn b)) (= (comments a) (comments b)))))

(defn text-reader
  "`(fn [before text])`: what string `text` is in graph `g`, made of the files
  of a view of graph `old`, where `before` is the text it was there, nil for
  none: that, when it was not edited; a name is what it was, or what is
  called so now."
  [old g]
  (let [here? (comp (there? g) #(dissoc % :short)), wrote (prose/namer old)
        [found finds] (map prose/finder [old g])]
    (fn [before s]
      (if (= s (some->> before (prose/spelled wrote)))
        before
        (let [linked (into {} (for [l (remove string? before)] [(wrote l) l]))
              still (fn [l] (when (and l (here? l)) l))]
          (prose/linked #(or (still (linked %)) (finds %) (still (found %))) s))))))

(defn read-back
  "Graph `g`, made of the files of a view of graph `old`, with the kinds that
  `files`, {kind text}, are, and no other. What is code is known by its
  name, or by the name it had: a reference goes along when that was renamed,
  and is out when it is gone. A text that was not edited is what it was; in
  another a name that is nothing's is text. An entity without an id is a new
  one. Those that are files are as in `old`."
  [g old files]
  (let [all (into {} (for [[n text] files] [n (parsed n text)]))
        read (into {} (remove (comp :format :kind val)) all)
        filed (into {} (for [[n {k :kind}] all :when (:format k)] [n (merge (when (get-in old [:kinds n :format]) (get-in old [:kinds n])) k)]))
        filed (into filed (filter (fn [[_ k]] (filed (:part-of k)))) (:kinds old))
        g (with-kinds g (update-vals read :kind) nil)
        [was now] (map #(delay (decisions/by-name %)) [old g])
        code? (there? g)
        link (fn [[what id]] {(case what :var :var/id :ns :ns/id) id})
        named (fn [n before s]
                (let [[then here] (map #(some-> (get @% s) link) [was now])]
                  (cond (and then (contains? before then)) then
                        (and here (code? here)) here
                        (and then (code? then)) then
                        :else (refuse :invalid-mutation (path n) ": one of " n " refers to " s ", which is nothing of the project's"))))
        text (text-reader old g)
        entity (fn [{:keys [name attributes] :as k} ids e]
                 (let [a (id-key k)
                       there (get-in old [:entities name])
                       before (into #{} (mapcat links) (for [[r spec] attributes :when (ref? spec)] (get-in there [(get e a) r])))
                       value (fn [v] (cond (symbol? v) (named name before v) (vector? v) (mapv #(if (symbol? %) (named name before %) %) v) :else v))
                       e (into {} (for [[r v] e]
                                    [r (if (and (string? v) (prose/text? v) (text? (attributes r))) (text (get-in there [(get e a) r]) v) (cond-> v (not (data? (attributes r))) value))]))
                       fit (try (fitting k (update e a #(or % (random-uuid))))
                                (catch clojure.lang.ExceptionInfo x (refuse :invalid-mutation (path name) ": " (ex-message x))))
                       ;; written by hand, and not laid out anew since
                       same (when-not (get e a) (some (fn [[id o]] (when (and (not (ids id)) (= (dissoc o a) (dissoc fit a))) o)) there))]
                   (or same fit)))
        entities (into {} (for [[n {:keys [kind entities]}] read
                                :let [a (id-key kind), ids (set (keep a entities)), es (mapv (partial entity kind ids) entities)]]
                            (do (when-let [[id] (first (filter #(< 1 (val %)) (frequencies (map a es))))]
                                  (refuse :invalid-mutation (path n) ": two of " n " are " id))
                                [n (into {} (map (juxt a identity)) es)])))
        g (with-kinds g (into (or (:kinds g) {}) filed) (into entities (select-keys (:entities old) (keys filed))))
        [here? was?] (map there? [g old])]
    (doseq [[n as] (referring g), e (vals (get entities n)), a as, l (links (get e a))]
      (when-not (or (here? l) (was? l)) (refuse :invalid-mutation (path n) ": one of " n " refers to " (pr-str l) ", which is not there")))
    (pruned g old)))
