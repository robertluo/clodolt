(ns robertluo.clodolt.clojure.excerpt
  "What some definitions take to run, out of all there is: they, what they reach,
  and no more, as one platform reads it. For whoever runs code of a project
  somewhere that has none of it, a page in a browser say (docs/views.md). Pure."
  (:require [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.reach :as reach]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.uses :as uses]
            [robertluo.clodolt.clojure.view :as view]))

(defn- space [g id] (get-in g [:namespaces id :name]))
(defn- full-name [g id] (let [{:keys [ns name]} (get-in g [:vars id])] (str (space g ns) "/" name)))
(defn- nodes [u] (mapcat #(tree-seq :children :children %) (:items u)))

(defn- bare
  "Node `n` as `platform` reads it, nodes: none for a comment, nor for
  metadata of one."
  [platform n]
  (letfn [(kept [{:keys [tag children targets] :as n}]
            (let [n (cond-> n
                      targets (-> (assoc :target-var (graph/named-on n platform)) (dissoc :targets))
                      children (assoc :children (into [] (mapcat kept) children)))]
              (when-not (or (#{:comment :uneval} tag) (and (#{:meta :meta*} tag) (= 1 (count (:children n)))))
                [n])))]
    (mapcat kept (branches/read-by platform n))))

(defn- as-run
  "Unit `u` as `platform` runs it: without comments, code that never runs,
  and the examples it gives, which name what it does not need."
  [g platform u]
  (-> (uses/running g (definition/itself g u))
      (update :items #(into [] (mapcat (partial bare platform)) %))
      (dissoc :anchor)))

(defn- declare? [g form] (contains? #{"clojure.core/declare" "cljs.core/declare"} (some->> (uses/called form) :target-var (full-name g))))

(defn- declaring
  "Unit `u`, as it goes with what is taken: of its forms that declare those
  with some of `vars`, and the others when it is `taken?`. A declare stands
  with whatever is above it. Nil when nothing is left."
  [g vars taken? u]
  (let [kept (filterv #(if (declare? g %) (some vars (mapcat graph/named (tree-seq :children :children %))) taken?) (:items u))]
    (when (seq kept) (assoc u :items kept))))

(defn- loading
  "{ns units}: those that do something by being loaded, methods and extensions of
  what is a library's, and forms beside a definition or the ns form."
  [g files unit]
  (let [external? #(get-in g [:vars % :external?])]
    (reduce (fn [m [ns id]] (update m ns (fnil conj #{}) id))
            {}
            (for [f files, id (:units f) :let [{:keys [kind var]} (get-in g [:units id])]
                  :when (or (case kind :method (external? var) :extend (some external? (uses/referred (unit id))) false)
                            (next (remove (partial declare? g) (:items (unit id)))))]
              [(:ns f) id]))))

(defn- needed
  "Require `item`, only what is named there of it, nil for nothing. The code
  uses `:vars`, and is of or uses `:spaces`; it has keywords of the
  namespaces `:keywords`. Its symbols that are resolved to nothing are
  `:texts`, `:qualifiers` what is before their slash: in a library's macro
  one may be a use. `(left-out? target)`: whether that is a namespace of the
  project's nothing is taken of."
  [g {:keys [vars spaces keywords texts qualifiers]} left-out? {:keys [edge] :as item}]
  (let [{:keys [target alias refers]} edge, nm (space g target)
        text? #(if (uuid? %) (texts (get-in g [:vars % :name])) (texts %))]
    (cond (nil? edge) item
          (and (not (left-out? target)) (or (spaces nm) (qualifiers alias) (some text? refers)))
          (let [refers (filterv #(or (vars %) (text? %)) refers)]
            {:edge (cond-> (dissoc edge :on :unless :refers) (seq refers) (assoc :refers refers))})
          (and alias (keywords nm)) {:edge {:target target :alias alias :alias-kind :as-alias}})))

(defn- without-requires "Unit `u` with no place for requires in it." [u]
  (letfn [(kept [n] (cond-> n (:children n) (update :children #(into [] (comp (remove (comp #{:requires} :tag)) (map kept)) %))))]
    (update u :items (partial mapv kept))))

(defn- requires-of
  "The requires that `units`, what is taken of namespace `ns`, need on
  `platform`."
  [g platform ns uses left-out? units]
  (let [vars (into #{} (mapcat uses) (map :id units))
        all (mapcat nodes units)
        open (filter #(and (= :symbol (:tag %)) (not (:role %))) all)
        items (get-in g [:requires ns])]
    (into [] (keep (partial needed g
                            {:vars vars
                             :spaces (into #{} (map #(space g (get-in g [:vars % :ns]))) vars)
                             :keywords (into #{} (keep #(some->> (:target-ns %) (space g))) all)
                             :texts (into #{} (keep :value) open)
                             :qualifiers (into #{} (keep :ns) open)}
                            left-out?))
          (concat (remove :edge items) (requires/on items platform)))))

(defn excerpt
  "What `vars` of graph `g` take to run on `platform`: {:namespaces [{:ns
  :path :units [{:id :name :text}]}] :outside [{:name :by [name]}]}. Of each
  namespace its ns form, with the requires still needed, and the definitions
  reached, in the order of its file; their text says what they do and not how
  it is laid out. `:outside` is what they use of libraries and of the
  language, and which of them do. Refused, when one of them is in conflict."
  [g platform vars]
  (let [files (sort-by :path (filter :ns (vals (:files g))))
        space-of (into {} (for [f files, id (:units f)] [id (:ns f)]))
        unit (memoize (fn [id] (some->> (get-in g [:units id]) (as-run g platform))))
        naming (uses/naming g), saying (reach/saying g)
        uses (memoize (fn [id] (uses/uses g naming (space-of id) (unit id))))
        ids (reach/closure {:units (fn [id] (when (space-of id) {:ns (space-of id) :uses (uses id)}))
                            :of saying
                            :loading (loading g files unit)}
                           (constantly false)
                           (into #{} (mapcat saying) vars))
        reached (into #{} (keep (fn [[id v]] (when (ids (:unit v)) id))) (:vars g))
        taken (for [f files
                    :when (some ids (:units f))]
                (assoc f :taken (for [id (:units f), :let [{:keys [kind] :as u} (unit id)] :when u
                                      :let [u (declaring g reached (or (= :ns kind) (ids id)) u)] :when u]
                                  u)))
        left-out? (into #{} (comp (map :ns) (remove (into #{} (map :ns) taken))) files)
        g2 (reduce (fn [g2 {:keys [ns taken]}] (assoc-in g2 [:requires ns] (requires-of g platform ns uses left-out? taken))) g taken)
        name-of (fn [{:keys [kind ns var] :as u}] (cond var (full-name g var) (= :ns kind) (space g ns) :else (str (space g (space-of (:id u))) " (top level)")))]
    (when-let [u (some (into #{} (keep :unit) (vals (:conflicts g))) ids)]
      (throw (ex-info (str (name-of (get-in g [:units u])) " is in conflict") {:type :conflict})))
    {:namespaces (vec (for [{:keys [ns path taken]} taken]
                        {:ns (space g ns) :path path
                         :units (mapv (fn [u] {:id (:id u) :name (name-of u) :text (view/unit-text g2 (cond-> u (empty? (get-in g2 [:requires ns])) without-requires))}) taken)}))
     :outside (vec (for [[nm by] (sort-by key (group-by first (for [{:keys [taken]} taken, u taken, v (uses/referred u)
                                                                   :when (get-in g [:vars v :external?])]
                                                               [(full-name g v) (name-of u)])))]
                     {:name nm :by (vec (sort (distinct (map second by))))}))}))
