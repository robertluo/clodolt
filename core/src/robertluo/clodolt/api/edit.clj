(ns robertluo.clodolt.api.edit
  "Writes on code (docs/api.md, Code): pure functions from a graph and a
  write in the API's shapes to the new graph. A write that would leave the
  graph inconsistent throws ex-info with :type :invalid-mutation (or
  :not-found), and :uses where a var still in use would go.

  References are exact (docs/api.md, Nodes): a `:ref` names its var by id, or
  by qualified name for a var the change does not hold yet; a `:symbol` is
  never resolved. Requires follow the references: one a reference needs is
  added, a derived one no reference needs any more is dropped."
  (:require [clojure.string :as str]
            [robertluo.clodolt.api.code :as code]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.clojure.idle :as idle]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.twins :as twins]))

(defn refuse
  ([msg] (refuse msg {}))
  ([msg data] (throw (ex-info msg (merge {:type :invalid-mutation} data)))))

(defn- not-found [msg] (throw (ex-info msg {:type :not-found})))

;; ---------------------------------------------------------------------------
;; Looking things up

(defn- ns-named [g nm] (some #(when (= nm (:name %)) %) (vals (:namespaces g))))

(defn- named-from
  "The namespaces that `nm` may be in the code of namespace `ns-id`, the likeliest first."
  [g ns-id nm]
  (map #(get-in g [:namespaces (:id %)]) (twins/ordered nil (get (twins/homes g) ns-id) (get (twins/by-name g) nm))))

(defn- var-named [g ns-id nm]
  (some #(when (and (= ns-id (:ns %)) (= nm (:name %))) %) (vals (:vars g))))

(defn- project-ns? [g ns-id] (some #(= ns-id (:ns %)) (vals (:files g))))

(defn- file-at [g path] (some #(when (= path (:path %)) %) (vals (:files g))))

(defn the-file [g path]
  (or (file-at g path) (not-found (str "No file " path))))

(defn the-unit [g id kind]
  (let [u (get-in g [:units id])]
    (if (and u (= kind (:kind u))) u (not-found (str "No " (name kind) " " id)))))

(defn- nodes-of [u] (mapcat #(tree-seq :children :children %) (:items u)))

(defn- dialect-of [path]
  (or (some (fn [[ext d]] (when (str/ends-with? path ext) d))
            [[".cljc" :cljc] [".cljs" :cljs] [".edn" :edn] [".clj" :clj]])
      (refuse (str "Not a Clojure file: " path))))

;; ---------------------------------------------------------------------------
;; Nodes, from the API's shapes

(defn- leaf-text [ns nm] (if ns (str ns "/" nm) nm))

(defn- symbol-leaf [ns nm]
  (cond-> {:tag :symbol :value (leaf-text ns nm) :name nm} ns (assoc :ns ns)))

(defn- ensure-external-var
  "The id of var `ns-name`/`nm`, as namespace `from` means it, made as a library var when the change does
  not hold it. A project namespace's var must exist."
  [g* from ns-name nm]
  (let [g @g*
        [n :as spaces] (named-from g from ns-name)]
    (if-let [v (some #(var-named g (:id %) nm) spaces)]
      (:id v)
      (do (when (and n (project-ns? g (:id n)))
            (refuse (str "No var " ns-name "/" nm)))
          (let [ns-id (or (:id n) (random-uuid))
                id (random-uuid)
                macro? (get-in @graph/default-externals [(str ns-name "/" nm) :macro?] false)]
            (vswap! g* (fn [g]
                         (cond-> (assoc-in g [:vars id] {:id id :ns ns-id :name nm :macro? macro? :external? true})
                           (nil? n) (assoc-in [:namespaces ns-id] {:id ns-id :name ns-name :external? true}))))
            id)))))

(defn- ensure-ns [g* from ns-name]
  (or (:id (first (named-from @g* from ns-name)))
      (let [id (random-uuid)]
        (vswap! g* assoc-in [:namespaces id] {:id id :name ns-name :external? true})
        id)))

(defn- requires-of [g ns-id] (get-in g [:requires ns-id] []))

(defn platforms
  "Those the code of namespace `ns-id` is read on, outside a conditional."
  [g ns-id]
  (branches/platforms (some #(when (= ns-id (:ns %)) (:dialect %)) (vals (:files g)))))

(defn- edge-over
  "Where in require `items` the edge to `target` is that holds on all platforms `on`."
  [items target on]
  (requires/index-to (mapv #(when (and (:edge %) (every? (partial branches/holds? (:edge %)) on)) %) items) target))

(defn spell!
  "How a reference from namespace `ns-id` to var `var-id` (or namespace
  `target-ns`) is printed, adding the require it needs: the spelling asked
  for, or the plainest that works. `on`: the platforms that read it there, all of
  the namespace's by default."
  [g* ns-id {:keys [var-id target-ns spelling on]}]
  (let [g @g*
        all (platforms g ns-id)
        on (or (seq on) all)
        target (or target-ns (get-in g [:vars var-id :ns]))
        target-name (get-in g [:namespaces target :name])
        items (requires-of g ns-id)
        ;; code only says its name: another's of that name, once required, will do
        target (or (when-not (or (= target ns-id) (requires/edge-to items target))
                     (some #(when (= target-name (get-in g [:namespaces % :name])) %) (keep (comp :target :edge) items)))
                   target)
        at (edge-over items target on)
        ;; by one edge, or by one for each platform
        there? (every? #(requires/edge-to (requires/on items %) target) on)
        add! (fn [more]
               (vswap! g* update-in [:requires ns-id] (fnil conj [])
                       {:edge (cond-> (merge {:target target :origin :derived} more)
                                ;; what the others may not have
                                (and (= 1 (count on)) (not= on all)) (assoc :on (first on)))}))
        change! (fn [f & args] (vswap! g* update-in [:requires ns-id at :edge] #(apply f % args)))
        ;; by one require, or by one for each platform
        referred? (partial every? (fn [p] (some #{[var-id target]} (requires/referred (requires/on items p)))))
        free? (fn [alias on] (not-any? #(some (fn [[a t]] (and (= a alias) (not= t target))) (requires/aliased (requires/on items %))) on))
        aliased (fn []
                  (let [has (requires/alias-of items target)
                        alias (or has (last (str/split target-name #"\.")))]
                    (cond
                      (and has (every? #(= target (get (requires/aliases-on items %) has)) on)) alias
                      (not (free? alias (if has on all))) (when-not there? (add! nil))
                      (not there?) (do (add! {:alias alias :alias-kind :as}) alias)
                      (and at (not has)) (do (change! assoc :alias alias :alias-kind :as) alias))))
        ;; a namespace never requires itself: its own var, as an alias or a
        ;; refer would have it, is just named
        spelling (if (and var-id (= target ns-id) (#{:alias :refer} spelling)) :same-ns spelling)
        alias-or-name #(if (aliased) :alias :qualified)]
    (case spelling
      :alias (alias-or-name)
      ;; the language's core is there without a require
      :qualified (do (when-not (or there? (= target ns-id) (#{"clojure.core" "cljs.core"} target-name)) (add! nil))
                     :qualified)
      :refer (do (cond
                   (referred? on) nil
                   at (change! update :refers (fnil (comp vec distinct conj) []) var-id)
                   :else (add! {:refers [var-id]}))
                 :refer)
      (:same-ns :core) spelling
      (cond
        (= target ns-id) :same-ns
        (and var-id (= "clojure.core" target-name)) :core
        (and var-id (referred? on)) :refer
        :else (alias-or-name)))))

(defn spell-node!
  "Reference `node` to a var, spelled as `spell!` says, what it is on other platforms
  than `on`, those that read it, left out. One spelling is for all it is."
  [g* ns-id on {:keys [targets] :as node} spelling]
  (let [on (or (seq on) (platforms @g* ns-id))
        by (group-by (partial graph/named-on node) on)
        [v & others] (keys by)
        spell (fn [spelling] (mapv (fn [[v on]] (spell! g* ns-id {:var-id v :spelling spelling :on on})) by))
        spelled (spell spelling)
        node (cond-> (dissoc node :targets)
               targets (assoc :target-var v)
               others (assoc :targets (into {} (for [p on :let [t (graph/named-on node p)] :when (not= v t)] [p t]))))
        bare? #{:refer :same-ns :core}]
    (assoc node :spelling (cond (apply = spelled) (first spelled)
                                (every? bare? spelled) :refer
                                (not-any? bare? spelled) :alias
                                :else (first (spell :qualified))))))

(defn- holding
  "Of platforms `on`, those where namespace `ns-id` requires what `(target-of
  platform)` is, or another of its name."
  [g ns-id target-of on]
  (let [items (requires-of g ns-id), named #(get-in g [:namespaces % :name])
        held? (fn [p] (some (fn [{:keys [edge]}] (and (not (:macros? edge)) (= (named (:target edge)) (named (target-of p)))))
                            (requires/on items p)))]
    (filter held? on)))

(defn held-on
  "Of platforms `on`, those where namespace `ns-id` requires what `(target-of
  platform)` is; all of them where none does. There code that never runs has what
  it names: it asks no other platform for it."
  [g ns-id target-of on]
  (or (seq (holding g ns-id target-of on)) on))

(defn unasked?
  "Whether a name in code that never runs asks for no require: it is written in
  full, and no platform of `on` requires what `(target-of platform)` is."
  [g ns-id target-of on spelling]
  (and (= :qualified spelling) (empty? (holding g ns-id target-of on))))

(defn never-runs?
  "Whether a call of var `v` of graph `g` is one of `comment`, whose code never runs."
  [g v]
  (let [{:keys [ns name]} (get-in g [:vars v])]
    (and (= "comment" name) (contains? #{"clojure.core" "cljs.core"} (get-in g [:namespaces ns :name])))))

(defn link-spelling
  "How a link in a docstring or a comment names var `var` in namespace `ns-id`:
  `spelling` where that names it. It adds no require."
  [g ns-id var spelling]
  (let [target (get-in g [:vars var :ns]), items (requires-of g ns-id)]
    (cond (= target ns-id) :same-ns
          (and (= :core spelling) (#{"clojure.core" "cljs.core"} (get-in g [:namespaces target :name]))) :core
          (and (= :refer spelling) (some #{var} (map first (requires/referred items)))) :refer
          (and (not= :qualified spelling) (requires/alias-of items target)) :alias
          :else :qualified)))

(defn- ref-target
  "The var a :ref names: by id, or by qualified name."
  [g* ns-id {:ref/keys [var name]}]
  (cond
    var (if (get-in @g* [:vars var]) var (refuse (str "No var " var)))
    name (let [[a b] (str/split name #"/" 2)]
           (if b
             (ensure-external-var g* ns-id a b)
             (or (:id (var-named @g* ns-id a)) (refuse (str "No var " name)))))
    :else (refuse "A :ref names its var: :ref/var or :ref/name")))

(defn- ns-target [g* ns-id {:ref/keys [ns ns-name]}]
  (cond
    ns (if (get-in @g* [:namespaces ns]) ns (refuse (str "No namespace " ns)))
    ns-name (ensure-ns g* ns-id ns-name)
    :else (refuse "An :ns-ref names its namespace: :ref/ns or :ref/ns-name")))

(declare internal)

(defn internal-items [env items] (mapv #(internal env %) items))

(def ^:private form-tags
  {:quote :quote :syntax-quote :syntax-quote :unquote :unquote :unquote-splicing :unquote-splicing
   :var :var :deref :deref :eval :eval :discard :uneval})

(defn internal
  "The internal syntax node of API node `n`, written in namespace (:ns env)
  of graph (:g env), a volatile that gains what references need. A :name with
  :name/new defines a var, noted in (:defined env). (:on env): the platforms that
  read it. (:idle? env): it is in code that never runs; (:link? env): it is a link in
  text. With (:as-is? env) each reference has its spelling, and nothing is added."
  [{:keys [g ns defined on as-is? idle? link?] :as env} {:node/keys [kind items form] :as n}]
  (letfn [(spell [what spelling] (if as-is? spelling (spell! g ns (assoc what :spelling spelling :on on))))
          (segments [segs]
            (vec (for [seg segs]
                   (if (contains? seg :doc/text)
                     {:tag :text :value (:doc/text seg)}
                     (assoc (internal (assoc env :link? true) (:doc/link seg)) :tag :link)))))
          (asked [target-of] (cond->> (or (seq on) (platforms @g ns)) idle? (held-on @g ns target-of)))
          (unasked [target-of] (and idle? (unasked? @g ns target-of (or (seq on) (platforms @g ns)) (:ref/spelling n))))
          (comment? [{:node/keys [kind] :ref/keys [var name]}]
            (and (= :ref kind) (or (contains? #{"clojure.core/comment" "cljs.core/comment"} name) (never-runs? @g var))))]
    (case kind
      :list {:tag :list :children (internal-items (cond-> env (comment? (first (remove #(= :comment (:node/kind %)) items))) (assoc :idle? true)) items)}
      (:vector :set :map :fn) {:tag kind :children (internal-items env items)}
      (:quote :syntax-quote :unquote :unquote-splicing :var :deref :eval :discard)
      {:tag (form-tags kind) :children [(internal (cond-> env (= :discard kind) (assoc :idle? true)) form)]}
      :meta {:tag (if (:meta/old-style? n) :meta* :meta)
             :children [(internal env (:meta/value n)) (internal env form)]}
      :namespaced-map (let [{:map/keys [ns ns-ref auto?] :as q} (:map/qualifier n)
                            qualifier (if ns-ref
                                        {:tag :map-qualifier :role :reference :target-ns ns-ref
                                         :spelling (spell {:target-ns ns-ref} (or (:ref/spelling q) :alias))}
                                        (cond-> {:tag :map-qualifier :value (str ":" (when auto? ":") ns)}
                                          ns (assoc :ns ns)
                                          auto? (assoc :auto-resolved? true)))]
                        {:tag :namespaced-map :children [qualifier {:tag :map :children (internal-items env items)}]})
      :reader-conditional (let [t (if (:conditional/splicing? n) "?@" "?")
                                branch (fn [{:node/keys [kind] :keyword/keys [ns name auto?]}]
                                         (cond (#{:comment :discard} kind) :aside
                                               (and (= :keyword kind) (not auto?)) (keyword ns name)))
                                standing (branches/standing (or (:on env) (platforms @g ns)) items branch)]
                            {:tag :reader-macro :children [(symbol-leaf nil t) {:tag :list :children (mapv #(internal (assoc env :on %1) %2) standing items)}]})
      :tagged {:tag :reader-macro :children [(symbol-leaf nil (:tagged/tag n)) (internal env form)]}
      :symbol (symbol-leaf (:symbol/ns n) (:symbol/name n))
      :keyword (if-let [target (:keyword/ns-ref n)]
                 {:tag :keyword :role :reference :target-ns target :name (:keyword/name n)
                  :spelling (spell {:target-ns target} :alias)}
                 (let [{:keyword/keys [ns name auto?]} n]
                   (cond-> {:tag :keyword :value (str ":" (when auto? ":") (leaf-text ns name)) :name name}
                     ns (assoc :ns ns)
                     auto? (assoc :auto-resolved? true))))
      (:string :number :char :regex) {:tag kind :value (:literal/text n)}
      :boolean {:tag :boolean :value (str (boolean (:boolean/value n)))}
      :nil {:tag :nil :value "nil"}
      :ref (let [v (ref-target g ns n)
                 targets (update-vals (:ref/targets n) #(ref-target g ns (if (uuid? %) {:ref/var %} {:ref/name %})))
                 node (cond-> {:tag :symbol :role :reference :target-var v} (seq targets) (assoc :targets targets))
                 target-of #(get-in @g [:vars (graph/named-on node %) :ns])]
             (cond (or as-is? (unasked target-of)) (assoc node :spelling (:ref/spelling n))
                   link? (assoc node :spelling (link-spelling @g ns v (:ref/spelling n)))
                   :else (spell-node! g ns (asked target-of) node (:ref/spelling n))))
      :ns-ref (let [t (ns-target g ns n)]
                {:tag :symbol :role :reference :target-ns t
                 :spelling (cond (or as-is? (unasked (constantly t))) (:ref/spelling n)
                                 link? :qualified
                                 :else (spell! g ns {:target-ns t :spelling (:ref/spelling n) :on (asked (constantly t))}))})
      :name (cond
              (:name/var n) (if (get-in @g [:vars (:name/var n)])
                              {:tag :symbol :role :definition :target-var (:name/var n)}
                              (refuse (str "No var " (:name/var n))))
              ;; code that never runs makes no name
              (and idle? (:name/new n)) (if-let [v (var-named @g ns (:name/new n))]
                                          {:tag :symbol :role :reference :target-var (:id v) :spelling :same-ns}
                                          (symbol-leaf nil (:name/new n)))
              (:name/new n) (let [nm (:name/new n)]
                              (when (or (var-named @g ns nm) (some #(= nm (:name %)) (vals @defined)))
                                (refuse (str "A var named " nm " exists")))
                              (let [id (random-uuid)]
                                (vswap! defined assoc id {:id id :ns ns :name nm})
                                {:tag :symbol :role :definition :target-var id}))
              :else (refuse "A :name names its var: :name/var or :name/new"))
      :doc {:tag :doc :children (segments (:doc/segments n))}
      :comment (cond-> (cond (:comment/segments n) {:tag :comment :children (segments (:comment/segments n))}
                             (:comment/text n) {:tag :comment :value (:comment/text n)}
                             :else (refuse "A comment has its :comment/text, or its :comment/segments"))
                 (:comment/trailing? n) (assoc :trailing? true))
    (refuse (str "Unknown node kind " kind)))))

;; ---------------------------------------------------------------------------
;; Keeping the graph consistent

(defn- uses
  "References to vars `ids` outside units `except`: [{:path :var}]."
  [g ids except]
  (let [ids (set ids)]
    (vec (distinct (for [u (vals (:units g))
                         :when (not (except (:id u)))
                         n (nodes-of u)
                         :let [v (some ids (graph/named n))]
                         :when (and v (= :reference (:role n)))]
                     {:path (get-in g [:files (:file u) :path])
                      :var (str (get-in g [:namespaces (get-in g [:vars v :ns]) :name]) "/" (get-in g [:vars v :name]))})))))

(defn- remove-vars
  "Graph `g` without vars `ids` of `before`, refused while units other than `except`
  use them; the uses of one that only a comment defined become text."
  [g before ids except]
  (let [idle (idle/names before ids)
        g (idle/as-text before g idle)
        ids (remove idle ids)
        used (uses g ids except)]
    (when (seq used)
      (refuse (str "Vars still used: " (str/join ", " (distinct (map :var used)))) {:uses used}))
    (-> (apply update g :vars dissoc ids)
        (update :requires update-vals
                (fn [items] (mapv #(cond-> % (get-in % [:edge :refers])
                                     (update-in [:edge :refers] (fn [rs] (vec (remove (set ids) rs)))))
                                  items))))))

(defn requires-placeholder
  "Unit `u`'s ns form with the placeholder its requires print at when it has
  requires (after its name and doc), and without when it has none."
  [u has-requires?]
  (let [anchor (:anchor u)
        form (nth (:items u) anchor)
        children (vec (:children form))
        present? (some #(= :requires (:tag %)) children)]
    (cond
      (and has-requires? (not present?))
      (let [named (first (keep-indexed (fn [i c] (when (some #(= :definition (:role %)) (tree-seq :children :children c)) i))
                                       children))
            at (cond-> (inc named) (= :doc (:tag (get children (inc named)))) inc)]
        (assoc-in u [:items anchor :children] (vec (concat (subvec children 0 at) [{:tag :requires}] (subvec children at)))))

      (and present? (not has-requires?))
      (assoc-in u [:items anchor :children] (vec (remove #(= :requires (:tag %)) children)))

      :else u)))

(defn finish
  "`after` made consistent with `before`: require origins worked out again,
  derived requires no reference needs dropped, except those `kept` asks for
  ({ns-id #{target}}), and every ns form printing its requires."
  ([before after] (finish before after {}))
  ([before after kept]
   (let [derived (set (for [[ns items] (:requires before), {:keys [edge]} items
                            :when (= :derived (:origin edge))]
                        [ns (requires/edge-key edge)]))
         g (update (graph/with-origins (kinds/pruned (graph/orders-pruned (decisions/pruned after)) before)) :requires
                   (fn [requires]
                     (into {} (for [[ns items] requires
                                    :let [items (filterv (fn [{:keys [edge]}]
                                                           (not (and edge (= :explicit (:origin edge))
                                                                     (derived [ns (requires/edge-key edge)])
                                                                     (not (contains? (get kept ns) (:target edge))))))
                                                         items)]
                                    :when (seq items)]
                                [ns items]))))]
     (update g :units update-vals
             (fn [u] (if (and (= :ns (:kind u)) (:anchor u))
                       (requires-placeholder u (seq (get-in g [:requires (:ns u)])))
                       u))))))

;; ---------------------------------------------------------------------------
;; Vars

(defn- meets
  "The namespace where var `id`, were it named `nm`, would meet another of that
  name: its own or one that refers it, where that has or refers the other, on
  one platform. Nil when it meets none."
  [g id nm]
  (let [other? (fn [x] (if (string? x) (= nm x) (and (not= id x) (= nm (get-in g [:vars x :name])))))
        all-of (fn [ns-id] (for [v (vals (:vars g)) :when (= ns-id (:ns v))] (:id v)))
        referred (fn [{:keys [refers refer-all? target]}] (concat refers (when refer-all? (all-of target))))]
    (first (for [[ns-id items] (:requires g)
                 :let [edges (keep :edge items)
                       ;; its own has it on all of them
                       mine (cond-> (filter #(some #{id} (referred %)) edges)
                              (= ns-id (get-in g [:vars id :ns])) (conj {}))]
                 :when (seq mine)
                 :when (or (some other? (all-of ns-id))
                           (some (fn [e] (and (some other? (referred e)) (some (partial branches/meet? e) mine))) edges))]
             ns-id))))

(defn- rename-one [g id nm]
  (let [v (or (get-in g [:vars id]) (not-found (str "No var " id)))]
    (when (:external? v) (refuse "A library's var cannot be renamed here"))
    (when (and (not= nm (:name v)) (var-named g (:ns v) nm))
      (refuse (str "A var named " nm " exists")))
    (when-let [n (when (not= nm (:name v)) (meets g id nm))]
      (refuse (str (get-in g [:namespaces n :name]) " would have two named " nm ": " (:name v) " and one that is there")))
    (assoc-in g [:vars id :name] nm)))

(defn rename-var
  "Var `id` named `nm`, with what it is on another platform (`twins/paired`)."
  [g id nm]
  (let [{:keys [ns name]} (get-in g [:vars id])
        others (when (and ns (not= nm name)) (keep #(:id (var-named g % name)) (twins/paired g ns)))]
    (reduce #(rename-one %1 %2 nm) (rename-one g id nm) others)))

;; ---------------------------------------------------------------------------
;; Units: definitions, methods, extensions

(def ^:private unit-kinds {"definition" :def "method" :method "extension" :extend})
(def ^:private kind-prefix {:def "definition" :method "method" :extend "extension"})

(defn- api-parts
  "Unit `u`'s items in the API's shapes, around its anchor."
  [{:keys [items anchor]}]
  (let [items (vec items)]
    {:before (vec (keep shape/node (subvec items 0 anchor)))
     :form (shape/node (nth items anchor))
     :after (vec (keep shape/node (subvec items (inc anchor))))}))

(defn- keep-derived
  "Items with the vars that definitions derive (a defrecord's constructors),
  which the API does not show, carried over from `old` items."
  [items old]
  (let [derived (into {} (for [n (mapcat #(tree-seq :children :children %) old)
                               :when (and (= :definition (:role n)) (:derived n))]
                           [(:target-var n) (:derived n)]))
        walk (fn walk [n]
               (cond-> n
                 (and (= :definition (:role n)) (derived (:target-var n))) (assoc :derived (derived (:target-var n)))
                 (:children n) (update :children #(mapv walk %))))]
    (mapv walk items)))

(defn- convert-unit
  "Unit `id` of `kind` in file `file`, from the API's before, form and after:
  [graph unit new-vars]."
  [g kind id file old {:keys [before form after]}]
  (when-not (and (:ns file) form) (refuse "Code goes in a file with a namespace, as a form"))
  (let [ns (:ns file)
        g* (volatile! g)
        defined (volatile! {})
        env {:g g* :ns ns :defined defined}
        items (cond-> (vec (concat (internal-items env before) [(internal env form)] (internal-items env after)))
                old (keep-derived (:items old)))
        anchor (count before)
        anchor-node (nth items anchor)
        refs (filter #(= :reference (:role %)) (:children anchor-node))
        first-name (some #(when (= :definition (:role %)) (:target-var %)) (tree-seq :children :children anchor-node))
        u {:id id :file (:id file) :kind kind :anchor anchor :items items}
        u (case kind
            :def (if first-name
                   (assoc u :var first-name)
                   (refuse "A definition names what it defines: a :name node"))
            :method (cond-> u (:target-var (second refs)) (assoc :var (:target-var (second refs))))
            :extend (let [[_ p] (remove #(= :comment (:tag %)) (:children anchor-node))]
                      (cond-> u (:target-var p) (assoc :var (:target-var p)))))
        macro? (= "defmacro" (get-in @g* [:vars (:target-var (first refs)) :name]))]
    [@g* u (for [v (vals @defined)] (assoc v :unit id :macro? (and macro? (= first-name (:id v)))))]))

(defn place
  "Unit `uid` placed in file `file-id` after `follows` (a unit id, or a
  namespace id for its ns form), or last."
  [g file-id uid follows]
  (update-in g [:files file-id :units]
             (fn [order]
               (let [order (vec (remove #{uid} order))
                     after (when follows
                             (or (some #(when (or (= follows %) (= follows (get-in g [:units % :ns]))) %) order)
                                 (not-found (str "No " follows " in the file"))))
                     i (if after (inc (.indexOf ^java.util.List order after)) (count order))]
                 (vec (concat (subvec order 0 i) [uid] (subvec order i)))))))

(defn- named-as-before
  "Parts read from code, refused when they no longer name the var definition
  `old` defines: a var is renamed by a :vars write, which every use follows."
  [g old prefix parts]
  (let [v (when (and old (= :def (:kind old))) (:var old))
        named (set (keep #(when (= :name (:node/kind %)) (:name/var %))
                         (tree-seq #(or (map? %) (sequential? %)) #(if (map? %) (vals %) %) (:form parts))))]
    (when (and v (not (named v)))
      (refuse (str "The " prefix " of " (get-in g [:vars v :name]) " no longer names it: rename a var with "
                   "{:vars {[{:change/id c :var/id id} {:var/name new-name}] ?v}}, which every use follows")))
    parts))

(defn put-unit
  "Creates (id nil) or updates unit `id` of the collection named `prefix`
  (\"definition\", \"method\", \"extension\") from the API's value `v`:
  its form, before and after as nodes, or all three as Clojure source
  (`api.code`)."
  [g prefix id v]
  (let [kind (unit-kinds prefix)
        k #(keyword prefix %)
        old (when id (the-unit g id kind))
        id (or id (::id v) (random-uuid))
        file (if old
               (get-in g [:files (:file old)])
               (the-file g (or (get v (k "file")) (refuse (str (k "file") " is needed")))))
        text (get v (k "code"))
        _ (when (and text (some #(contains? v (k %)) ["form" "before" "after"]))
            (refuse (str (k "code") " is the whole " prefix ": write it, or its form, before and after")))
        _ (when (and text (nil? (:ns file))) (refuse "Code goes in a file with a namespace, as a form"))
        parts (merge (when (:anchor old) (api-parts old))
                     (if text
                       (named-as-before g old prefix (code/read-unit g (:ns file) text))
                       (into {} (for [p [:before :form :after] :when (contains? v (k (name p)))]
                                  [p (get v (k (name p)))]))))
        [g2 u new-vars] (convert-unit g kind id file old (merge {:before [] :after []} parts))
        new-ids (set (map :id new-vars))
        was (set (when old (shape/defined-vars old)))
        now (set (remove nil? (shape/defined-vars u)))
        by-var (shape/definitions-by-var g)
        claimed (for [x now :when (and (not (was x)) (not (new-ids x)) (by-var x) (not= id (by-var x)))] x)
        claimed (remove (idle/names g claimed) claimed)]
    (when (seq claimed) (refuse "A var is defined once: it is defined elsewhere" {:vars (vec claimed)}))
    (-> g2
        (assoc-in [:units id] u)
        (as-> g (reduce #(assoc-in %1 [:vars (:id %2)] %2) g new-vars))
        (as-> g (reduce #(assoc-in %1 [:vars %2 :unit] id) g (remove new-ids now)))
        (remove-vars g (remove now was) #{id})
        (cond-> (or (nil? old) (contains? v (k "follows")))
          (place (:id file) id (get v (k "follows"))))
        (->> (finish g)))))

(defn delete-unit [g prefix id]
  (let [u (the-unit g id (unit-kinds prefix))]
    (-> g
        (remove-vars g (shape/defined-vars u) #{id})
        (update :units dissoc id)
        (update-in [:files (:file u) :units] (fn [us] (vec (remove #{id} us))))
        (->> (finish g)))))

;; ---------------------------------------------------------------------------
;; Namespaces

(defn- ns-unit [g ns-id] (some #(when (and (= :ns (:kind %)) (= ns-id (:ns %))) %) (vals (:units g))))

(defn internal-require [g* ns-id r]
  (if-let [form (:require/form r)]
    {:literal (internal {:g g* :ns ns-id :defined (volatile! {})} form)}
    (let [target (cond (:require/ns r) (:require/ns r)
                       (:require/name r) (ensure-ns g* ns-id (:require/name r))
                       :else (refuse "A require names its namespace: :require/ns or :require/name"))
          _ (when (or (and (:require/unless r) (not (:require/on r))) (some #{(:require/on r)} (:require/unless r)))
              (refuse ":require/unless names the branches before the one of :require/on"))
          _ (when (odd? (count (:require/options r)))
              (refuse ":require/options has a value for each option"))
          refers (:require/refer r)]
      {:edge (cond-> {:target target :origin :explicit}
               (:require/as r) (assoc :alias (:require/as r) :alias-kind :as)
               (:require/as-alias r) (assoc :alias (:require/as-alias r) :alias-kind :as-alias)
               (seq refers) (assoc :refers (vec refers))
               (seq (:require/refer-names r)) (update :refers (fnil into []) (:require/refer-names r))
               (:require/refer-all? r) (assoc :refer-all? true)
               (:require/macros? r) (assoc :macros? true)
               (:require/on r) (assoc :on (:require/on r))
               (seq (:require/unless r)) (assoc :unless (vec (:require/unless r)))
               (seq (:require/options r))
               (assoc :extra (vec (internal-items {:g g* :ns ns-id :defined (volatile! {})} (:require/options r)))))})))

(defn ns-form
  "The internal `ns` form of namespace `ns-id`, its requires printing
  before clause `requires-at` (0 by default)."
  [g* ns-id {:keys [meta more-meta doc clauses requires-at]}]
  (let [env {:g g* :ns ns-id :defined (volatile! {})}
        name-node {:tag :symbol :role :definition :target-ns ns-id}
        clauses (internal-items env clauses)
        at (min (or requires-at 0) (count clauses))]
    {:tag :list
     :children (vec (concat [(symbol-leaf nil "ns")
                             (reduce (fn [named m] {:tag :meta :children [(internal env m) named]}) name-node (reverse (cond->> more-meta meta (cons meta))))]
                            (when doc [(internal env doc)])
                            (subvec clauses 0 at)
                            [{:tag :requires}]
                            (subvec clauses at)))}))

(defn- path-for
  "Where the file at `path` of a namespace renamed from `old` to `new` is to be: it
  goes along when it is where `require` looks for it."
  {:examples {["src/a/b_c.cljc" "a.b-c" "x.y-z"] "src/x/y_z.cljc", ["a/b.clj" "a.b" "a.b.c"] "a/b/c.clj", ["src/a/b.clj" "a.b" "a.b"] "src/a/b.clj"
              ["src/xa/b.clj" "a.b" "x"] "src/xa/b.clj", ["scripts/run.clj" "a.b" "x"] "scripts/run.clj", ["src/a/b.clj" "b" "c"] "src/a/c.clj"}}
  [path old new]
  (let [file (fn [nm] (-> nm (str/replace "-" "_") (str/replace "." "/")))
        [_ root ext] (re-matches (re-pattern (str "(|.*/)" (java.util.regex.Pattern/quote (file old)) "(\\.[^./]+)")) path)]
    (if ext (str root (file new) ext) path)))

(defn- put-one
  "Creates (id nil; `v` names its :ns/file) or updates namespace `id`."
  [g id v]
  (let [old (when id (or (get-in g [:namespaces id]) (not-found (str "No namespace " id))))
        _ (when (:external? old) (refuse "A library's namespace cannot be written here"))
        id (or id (::id v) (random-uuid))
        nm (or (:ns/name v) (:name old))
        current (when old (shape/namespace-entity nil g old))
        part #(get v % (get current %))
        u (when old (ns-unit g id))
        path (:ns/file v)
        file (if old
               (let [{at :path :as f} (get-in g [:files (:file u)]), to (path-for at (:name old) nm)]
                 (when (and (not= at to) (or (file-at g to) (get-in g [:assets to])))
                   (refuse (str "File " to " exists, where the file of " (:name old) " would go along")))
                 (assoc f :path to))
               (do (when-not path (refuse ":ns/file is needed"))
                   (when (file-at g path) (refuse (str "File " path " exists")))
                   {:id (random-uuid) :path path :dialect (dialect-of path) :ns id :units []}))
        uid (or (:id u) (random-uuid))
        g* (volatile! (assoc-in g [:namespaces id] {:id id :name nm :external? false}))
        env {:g g* :ns id :defined (volatile! {})}
        form (ns-form g* id {:meta (part :ns/meta) :more-meta (part :ns/more-meta) :doc (part :ns/doc) :clauses (part :ns/clauses)
                             :requires-at (part :ns/requires-at)})
        before (internal-items env (or (part :ns/before) []))
        after (internal-items env (or (part :ns/after) []))
        written (when (contains? v :ns/requires)
                  (mapv #(internal-require g* id %) (:ns/requires v)))]
    (when-let [twice (some (fn [[k n]] (when (< 1 n) k)) (frequencies (map requires/edge-key (keep :edge written))))]
          (refuse (str "Required twice: " (get-in @g* [:namespaces (if (vector? twice) (first twice) twice) :name]))))
    (when written (vswap! g* assoc-in [:requires id] written))
    (finish g
            (-> @g*
                (assoc-in [:units uid] {:id uid :file (:id file) :kind :ns :ns id :anchor (count before)
                                        :items (vec (concat before [form] after))})
                (assoc-in [:files (:id file)] (cond-> file (nil? old) (assoc :units [uid]))))
            (if written {id (set (keep #(get-in % [:edge :target]) written))} {}))))

(defn put-namespace
  "`put-one`; one renamed takes along what it is on another platform."
  [g id v]
  (let [nm (:ns/name v)
        named? (or (nil? id) (and nm (not= nm (get-in g [:namespaces id :name]))))
        others (when (and id named?) (twins/paired g id))]
    (when (and named? (ns-named g nm)) (refuse (str "Namespace " nm " exists")))
    (reduce (fn [g other] (put-one g other {:ns/name nm})) (put-one g id v) others)))

(defn delete-namespace [g id]
  (let [n (or (get-in g [:namespaces id]) (not-found (str "No namespace " id)))
        _ (when (:external? n) (refuse "A library's namespace cannot be deleted here"))
        file (some #(when (= id (:ns %)) %) (vals (:files g)))
        own (set (:units file))
        vars (keep #(when (= id (:ns %)) (:id %)) (vals (:vars g)))
        required-by (for [[from items] (:requires g) :when (not= from id)
                          {:keys [edge]} items :when (= id (:target edge))]
                      (get-in g [:namespaces from :name]))]
    (when (seq required-by)
      (refuse (str "Namespace " (:name n) " is required by " (str/join ", " (sort required-by)))))
    (-> g
        (remove-vars g vars own)
        (update :units #(apply dissoc % own))
        (update :files dissoc (:id file))
        (update :requires dissoc id)
        (update :namespaces dissoc id)
        (->> (finish g)))))

;; ---------------------------------------------------------------------------
;; Files

(defn- not-beside! [path]
  (when-let [k ({decisions/path :decisions platforms/path :platforms} path)]
    (refuse (str path " is where a directory has the " (name k) ": write " k))))

(defn put-file
  "Creates (path nil) a file without a namespace, or updates file `path`:
  its path, its order, its head."
  [g path v]
  (let [g* (volatile! g)
        f (if path
            (the-file g path)
            (let [p (:file/path v)]
              (when (file-at g p) (refuse (str "File " p " exists")))
              (not-beside! p)
              {:id (random-uuid) :path p :dialect (or (:file/dialect v) (dialect-of p)) :units []}))
        head (some #(when (= :head (get-in g [:units % :kind])) %) (:units f))
        hid (or head (random-uuid))
        head-items (when (or (nil? path) (contains? v :file/head))
                     (internal-items {:g g* :ns (:ns f) :defined (volatile! {})} (:file/head v [])))
        moved (when (and path (:file/path v) (not= path (:file/path v)))
                (not-beside! (:file/path v))
                (when (file-at g (:file/path v)) (refuse (str "File " (:file/path v) " exists")))
                (:file/path v))
        order (when-let [ids (:file/order v)]
                (let [by-id (into {} (for [u (:units f) :when (not= u head)
                                           :let [x (get-in g [:units u])]]
                                       [(if (= :ns (:kind x)) (:ns x) u) u]))]
                  (when (not= (set ids) (set (keys by-id)))
                    (refuse "The order names each of the file's units once"))
                  (map by-id ids)))
        f2 (cond-> (assoc f :units (vec (if order (concat (when head [head]) order) (:units f))))
             moved (assoc :path moved :dialect (dialect-of moved)))
        f2 (cond-> f2 (and head-items (not head)) (update :units #(vec (cons hid (remove #{hid} %)))))]
    (finish g
            (cond-> (assoc-in @g* [:files (:id f)] f2)
              head-items (assoc-in [:units hid] {:id hid :file (:id f) :kind :head :anchor nil :items head-items})))))

(defn delete-file [g path]
  (let [f (the-file g path)]
    (if (:ns f)
      (delete-namespace g (:ns f))
      (-> g
          (update :units #(apply dissoc % (:units f)))
          (update :files dissoc (:id f))
          (->> (finish g))))))

;; ---------------------------------------------------------------------------
;; Assets

(declare put-asset)

(defn create-asset [g path v]
  (when (get-in g [:assets path]) (refuse (str "Asset " path " exists")))
  (when (file-at g path) (refuse (str path " is a Clojure file")))
  (not-beside! path)
  (put-asset g path v))

(defn put-asset [g path v]
  (let [old (get-in g [:assets path])]
    (when (and (nil? old) (nil? (:asset/content v))) (refuse ":asset/content is needed"))
    (assoc-in g [:assets path] {:path path
                                :content (or (:asset/content v) (:content old))
                                :executable? (boolean (get v :asset/executable? (:executable? old)))})))

(defn delete-asset [g path]
  (when-not (get-in g [:assets path]) (not-found (str "No asset " path)))
  (update g :assets dissoc path))

;; ---------------------------------------------------------------------------
;; Conflicts

(defn- the-conflict [g id] (or (get-in g [:conflicts id]) (not-found (str "No conflict " id))))

(defn- drop-conflict [g {:keys [id sides]}]
  (-> g
      (update :conflicts dissoc id)
      (update :units #(apply dissoc % (remove nil? (vals sides))))
      (cond-> (empty? (dissoc (:conflicts g) id)) (dissoc :conflicts))))

(defn- put-order
  "Units `run`, of one file, put one after another after unit `after`, or first, which is
  after the file's ns form."
  [g run after]
  (let [file (get-in g [:units (first run) :file])
        order (remove (set run) (get-in g [:files file :units]))
        head (count (take-while #(#{:ns :head} (get-in g [:units % :kind])) order))
        i (cond (nil? after) head
                (some #{after} order) (inc (count (take-while #(not= after %) order)))
                :else (refuse "What it stood after is not in its file any more: place it, and delete the conflict"))
        [before after] (split-at i order)
        run (filter #(= file (get-in g [:units % :file])) run)]
    (assoc-in g [:files file :units] (vec (concat before run after)))))

(defn take-side
  "Resolves conflict `id` with `side` (:base, :ours or :theirs)."
  [g id side]
  (let [{:keys [kind unit var detail sides] :as c} (the-conflict g id)]
    (case kind
      :unit (let [main (get-in g [:units unit])
                  chosen (get-in g [:units (get sides side)])]
              (if chosen
                (-> g
                    (assoc-in [:units unit] (assoc (select-keys chosen [:anchor :items :kind :var :ns :macros])
                                                   :id unit :file (:file main)))
                    (drop-conflict c)
                    (->> (finish g)))
                ;; the side deleted it
                (-> g
                    (drop-conflict c)
                    (as-> g2 (delete-unit g2 (kind-prefix (:kind main)) unit)))))
      :decision (-> g (decisions/take-side c side) (drop-conflict c))
      (:entity :kind) (-> g (kinds/take-side c side) (drop-conflict c))
      :order (-> g (put-order (:units c) (get detail side)) (drop-conflict c))
      :rename (-> g (assoc-in [:vars var :name] (or (get detail side) (refuse (str "No " (name side) " side"))))
                  (drop-conflict c))
      (refuse (str "A " (name kind) " conflict is resolved by deleting it, once its subject is as wanted")))))

(defn resolve-as-is
  "Resolves conflict `id` with its subject as it is now."
  [g id]
  (let [{:keys [kind unit] :as c} (the-conflict g id)]
    (when (and (= :unit kind) (nil? (get-in g [:units unit :anchor])))
      (refuse "Take a side, or write the definition first"))
    (drop-conflict g c)))
