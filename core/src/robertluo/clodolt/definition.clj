(ns robertluo.clodolt.definition
  "What a unit that defines something says of it: the form it is about, and the
  metadata CloDolt goes by, `:impure` and `:examples` (docs/data-model.md, Tests)."
  (:require [robertluo.clodolt.syntax :as syntax]))

(defn name-of-head
  "The bare name of what `form`, a unit's anchor, is a call to."
  [g form]
  (when (= :list (:tag form))
    (let [head (first (syntax/code-children form))]
      (or (get-in g [:vars (:target-var head) :name]) (:value head)))))

(defn anchor "The form `unit` is about." [{:keys [items] at :anchor}] (when at (nth items at nil)))

(defn defined-with? "Whether `unit` is a call to one of `heads`, bare names." [g unit heads] (contains? heads (name-of-head g (anchor unit))))

;; ---------------------------------------------------------------------------
;; Metadata: on the name, ^{…} or ^:key, and the attributes of a function

(def ^:private with-attributes #{"defn" "defn-" "defmacro" "defmulti"})

(defn- meta-node? [node] (contains? #{:meta :meta*} (:tag node)))

(defn- attribute-map
  "The map of attributes among `more`, what follows the name in a call to `head`."
  [head more]
  (when (with-attributes head)
    (let [node (first (remove (comp #{:string :doc} :tag) more))]
      (when (= :map (:tag node)) node))))

(defn- entries "The entries of map or keyword `node`, [key-text value-node]; a keyword's value is nil." [node]
  (case (:tag node)
    :keyword [[(:value node) nil]]
    :map (for [[k v] (partition 2 (syntax/code-children node))] [(:value k) v])
    nil))

(defn- metadata
  "What is said of what `unit` defines, [key-text value-node], what counts first."
  [g {:keys [kind] :as unit}]
  (when (= :def kind)
    (let [form (anchor unit)
          [_ named & more] (syntax/code-children form)
          metas (->> (iterate (comp last syntax/code-children) named) (take-while meta-node?) (map (comp first syntax/code-children)))]
      (mapcat entries (cond->> metas (attribute-map (name-of-head g form) more) (cons (attribute-map (name-of-head g form) more)))))))

(defn impure
  "What `unit` is marked: true, false for one whose doing does not count, or nil."
  [g unit]
  (when-let [[_ v] (first (filter #(= ":impure" (first %)) (metadata g unit)))]
    (not (contains? #{"false" "nil"} (:value v)))))

(defn examples
  "The node of the examples `unit` gives of what it defines, {[argument] what is
  returned}; nil when it gives none."
  [g unit]
  (some (fn [[k v]] (when (= ":examples" k) v)) (metadata g unit)))

(defn- without-key
  "Map `node` without its entry `k`; nil when nothing is left."
  [k node]
  (let [kept (remove #(= k (:value (first %))) (partition-all 2 (syntax/code-children node)))]
    (when (seq kept) (assoc node :children (vec (apply concat kept))))))

(defn- unmarked
  "Name `node` without `k` in its metadata."
  [k node]
  (if-not (meta-node? node)
    node
    (let [[m] (syntax/code-children node)
          inner (unmarked k (last (syntax/code-children node)))
          m (if (= :map (:tag m)) (without-key k m) m)]
      (if m (assoc node :children [m inner]) inner))))

(defn itself
  "`unit` without its examples: what it defines, which they only tell of."
  [g unit]
  (if-not (examples g unit)
    unit
    (let [form (anchor unit)
          [head named & more] (syntax/code-children form)
          attributes (attribute-map (name-of-head g form) more)]
      (assoc-in unit [:items (:anchor unit)]
                (assoc form :children (into [head (unmarked ":examples" named)]
                                            (keep #(if (identical? attributes %) (without-key ":examples" %) %))
                                            more))))))
