(ns robertluo.clodolt.clojure.definition
  "What a unit that defines something says of it: the form it is about, and the
  metadata CloDolt goes by, `:impure` and `:examples` (docs/data-model.md, Tests)."
  (:require [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.syntax :as syntax]))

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

(defn exported? "Whether `unit` is marked `^:export`: called by name from outside." [g unit]
  (boolean (some (fn [[k v]] (and (= ":export" k) (not (contains? #{"false" "nil"} (:value v))))) (metadata g unit))))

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

;; ---------------------------------------------------------------------------
;; Definitions in conditionals at the top of a file: one is a unit, about the first
;; of what its branches define; one with a `do` goes with the unit above it

(defn- defined "The id of the var that `form` defines, when that is all it is for." [form]
  (when (= :list (:tag form))
    (let [[_ named] (syntax/code-children form), named (some-> named syntax/strip-meta)]
      (when (= :definition (:role named)) (:target-var named)))))

(defn- standing-in
  "The definitions in `node`, read on `platforms`: [[form platforms]]."
  [platforms {:keys [tag children] :as node}]
  (let [head (:value (first children))]
    (cond
      (defined node) [[node platforms]]
      (and (= :reader-macro tag) (#{"?" "?@"} head))
      (let [kids (:children (second children))]
        (mapcat (fn [on kid] (mapcat (partial standing-in on) (if (= "?@" head) (:children kid) [kid])))
                (branches/standing platforms kids) kids))
      (and (= :list tag) (= "do" head)) (mapcat (partial standing-in platforms) (rest children)))))

(defn beside
  "What is defined in conditionals of `unit` of `g`, each as a unit of its own
  would be, `:on` the platforms that read it."
  [g {:keys [items file] at :anchor :as unit}]
  (let [platforms (branches/readers (get-in g [:files file :dialect]))]
    (vec (for [[i item] (map-indexed vector items) :when (or (not= i at) (= :reader-macro (:tag item)))
               [form on] (standing-in platforms item)]
           (assoc (select-keys unit [:id :file]) :kind :def :anchor 0 :items [form] :var (defined form) :on on)))))

(defn without
  "`unit` with none of `others`, what is defined beside it, in it."
  [unit others]
  (let [forms (mapcat :items others)
        left (fn left [n] (cond (some #(identical? n %) forms) {:tag :comment :value ""}
                                (:children n) (update n :children (partial mapv left))
                                :else n))]
    (cond-> unit (seq forms) (update :items (partial mapv left)))))

(defn test? "Whether what `unit` defines is a test." [g unit] (defined-with? g unit #{"deftest" "defspec"}))

(defn read-on
  "The platforms that read what `unit` defines: `:on`, where it stands in a
  conditional, or those that read its file."
  [g {:keys [on file]}]
  (or on (branches/readers (get-in g [:files file :dialect]))))

(defn- private?
  "[head flagged?] of the form that defines what the unit is about."
  [{:keys [items anchor]}]
  (let [[head nm] (some-> anchor (->> (nth items)) syntax/code-children)
        flagged? (fn flagged? [n]
                   (when (#{:meta :meta*} (:tag n))
                     (let [[m inner] (syntax/code-children n)]
                       (or (= ":private" (:value m))
                           (some (fn [[k v]] (and (= ":private" (:value k)) (= "true" (:value v))))
                                 (partition 2 (syntax/code-children m)))
                           (flagged? inner)))))]
    [head (boolean (some-> nm flagged?))]))

(defn privates
  "The ids of the private vars of graph `g`."
  [g]
  (set (for [[id {:keys [unit]}] (:vars g)
             :when unit
             :let [u (get-in g [:units unit])
                   [head flagged?] (when (= :def (:kind u)) (private? (or (first (filter #(= id (:var %)) (beside g u))) u)))]
             :when (or flagged? (= "defn-" (or (get-in g [:vars (:target-var head) :name]) (:value head))))]
         id)))

(defn defined-vars
  "The vars unit `u` defines, its primary var first. That of a method or an
  extension is what it is of, which another defines."
  [u]
  (let [own (when (= :def (:kind u)) (:var u))
        ns (mapcat #(tree-seq :children :children %) (:items u))
        defined (distinct (concat (keep #(when (= :definition (:role %)) (:target-var %)) ns)
                                  (mapcat :derived ns)))]
    (vec (distinct (cons own (remove #{own} defined))))))

(defn ns-unit "The unit of graph `g` that is the `ns` form of namespace `ns-id`." [g ns-id]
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

(defn ns-form
  "What the `ns` form of namespace `ns-id` of graph `g` says, and has around
  it: {:before :after}, and where it is a form `ns-form-parts`. Nil for one
  with none."
  [g ns-id]
  (when-let [{:keys [items] at :anchor} (ns-unit g ns-id)]
    (let [items (vec items)]
      (if at
        (assoc (ns-form-parts (items at)) :before (subvec items 0 at) :after (subvec items (inc at)))
        {:before [] :after items}))))

(defn definitions-by-var
  "Which definition defines each project var of `g`: {var-id unit-id}."
  [g]
  (into {} (for [u (vals (:units g)) :when (= :def (:kind u)), v (defined-vars u) :when v] [v (:id u)])))
