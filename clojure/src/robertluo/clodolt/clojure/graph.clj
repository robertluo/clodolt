(ns robertluo.clodolt.clojure.graph
  "The graph, CloDolt's source of truth: namespaces, vars, requires, files and
  units, where every resolved name is an edge to the entity it names.

  `build` reads source files into a graph. Resolution is conservative (see
  docs/data-model.md, Resolution): a symbol becomes an edge only when the
  analyzer resolves it outside the arguments of an unknown macro (or the
  reader resolves it, in syntax-quote), and its spelling can be printed back
  from the graph. Everything else stays literal.

  A graph:
    {:namespaces {id {:id :name :external?}}
     :vars       {id {:id :ns :name :macro? :external? :unit}}
     :requires   {ns-id [{:edge {:target :alias :alias-kind :refers :refer-all?
                                 :extra :origin}}
                         | {:literal node}]}   only namespaces requiring something
     :files      {id {:id :path :dialect :ns :units [unit-id]}}
     :units      {id {:id :file :kind :var :ns :anchor :items [node]
                      :macros #{var-id}}}      macros it was expanded through
     :assets     {path {:path :content bytes :executable?}}}   the project's
                                                    other files, added by import"
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure.analysis :as analysis]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.twins :as twins]
            [robertluo.clodolt.clojure.unit :as unit]))

;; ---------------------------------------------------------------------------
;; What the resolver knows

(def known-nses
  "Namespaces whose macros the analyzer knows natively; calls into them are
  understood. Any other macro is unknown."
  #{"clojure.core" "clojure.test" "cljs.core" "cljs.test"})

(def ^:private core-nses #{"clojure.core" "cljs.core"})

(def ^:private special-forms
  #{"def" "if" "do" "let*" "letfn*" "loop*" "recur" "fn*" "quote" "var" "throw"
    "try" "catch" "finally" "monitor-enter" "monitor-exit" "new" "set!" "."
    "case*" "import*" "deftype*" "reify*" "&" "js*"})

(defn- in-core [names] (set (for [ns core-nses n names] (str ns "/" n))))

(def ^:private definers
  "Heads of top-level forms that anchor a unit defining a var."
  (into #{"def" "clojure.test/deftest" "cljs.test/deftest"}
        (in-core ["defn" "defn-" "defmacro" "defmulti" "defonce" "defprotocol"
                  "defrecord" "deftype" "definterface" "defstruct" "definline"])))

(def ^:private doc-definers (in-core ["defn" "defn-" "defmacro" "defmulti"]))
(def ^:private declares "What defines a var only until its definition." '#{clojure.core/declare cljs.core/declare})
(def ^:private protocol-definers (in-core ["defprotocol"]))
(def ^:private method-heads (in-core ["defmethod"]))
(def ^:private extend-heads (in-core ["extend-protocol" "extend-type"]))
(def ^:private method-holders
  "Heads of forms whose lists are methods: a name, parameters and code, no call."
  (into extend-heads (in-core ["reify" "deftype" "defrecord" "proxy" "specify" "specify!"])))

(def ^:private idle-heads "Heads of calls whose code never runs." (in-core ["comment"]))

(def default-externals
  "What is known without analyzing any dependency: the vars of clojure.core
  and clojure.test, read from this process."
  (delay (analysis/runtime-vars '[clojure.core clojure.test])))

;; ---------------------------------------------------------------------------
;; Small helpers

(defn- code-indices
  "Indices into `children` of the children that are code."
  [children]
  (vec (keep-indexed (fn [i c] (when (not= :comment (:tag c)) i)) children)))

(defn- split-name
  "\"a.b/c\" -> [\"a.b\" \"c\"]; \"c\" -> [nil \"c\"]; \"/\" -> [nil \"/\"]."
  [s]
  (let [i (str/index-of s "/")]
    (if (and i (pos? i) (< i (dec (count s))))
      [(subs s 0 i) (subs s (inc i))]
      [nil s])))

(defn- edge-node
  "A leaf replaced by an edge, keeping its tag and source position."
  [node m]
  (with-meta (merge {:tag (:tag node)} m) (meta node)))

(defn named
  "The vars that `node` refers to or defines, on any platform; those it derives too."
  [{:keys [target-var targets derived]}]
  (cond->> (concat (vals targets) derived) target-var (cons target-var)))

(defn local? "Whether `node`, of code just read, is a local or a use of one." [node] (boolean (::local? (meta node))))

(defn named-on
  "The var that reference `node` is to on `platform`."
  [{:keys [target-var targets]} platform]
  (get targets platform target-var))

(defn- ns-form? [node]
  (and (= :list (:tag node))
       (let [h (first (syntax/code-children node))]
         (and (= :symbol (:tag h)) (= "ns" (:value h))))))

(defn- file-ns
  "The namespace a file's forms belong to: from its `ns` or `in-ns` form."
  [nodes]
  (some (fn [node]
          (when (= :list (:tag node))
            (let [[h a] (syntax/code-children node)]
              (when (= :symbol (:tag h))
                (case (:value h)
                  "ns" (let [a (some-> a syntax/strip-meta)]
                         (when (= :symbol (:tag a)) (:value a)))
                  "in-ns" (when (= :quote (:tag a))
                            (let [s (first (syntax/code-children a))]
                              (when (= :symbol (:tag s)) (:value s))))
                  nil)))))
        nodes))

(defn source-ns
  "The namespace of a source {:path :text}, or nil when it has none."
  [{:keys [path text]}]
  (when (re-find #"\.(clj|cljc|cljs)$" path)
    (file-ns (syntax/parse text))))

(defn- dialect [path]
  (some (fn [[ext d]] (when (str/ends-with? path ext) d))
        [[".cljc" :cljc] [".cljs" :cljs] [".clj" :clj] [".edn" :edn]]))

;; ---------------------------------------------------------------------------
;; The registry of entities, while building. A namespace is known by its key: its
;; name, and for one whose name another file's has, that and the file (`keyed`).

(defn- keyed
  "`files`, each with the :key of its namespace. Each file with an `ns` form of its own
  is one; one that is only in a namespace, by `in-ns`, is of the nearest of the name."
  [files]
  (let [own? #(and (:ns %) (some ns-form? (:nodes %)))
        spaces (into {} (for [[nm fs] (group-by :ns (filter own? files))]
                          [nm (vec (map-indexed (fn [i path] {:path path :key (if (zero? i) nm (str nm " " (str/replace path "/" "|")))})
                                                (sort (map :path fs))))]))]
    (mapv (fn [{:keys [ns path] :as f}]
            (cond-> f
              ns (assoc :key (or (:key (first (if (own? f)
                                                (filter #(= path (:path %)) (spaces ns))
                                                (twins/ordered nil path (spaces ns)))))
                                 ns))))
          files)))

(defn- twins-in
  "The namespaces of a name that several of `files` have: {name [{:key :path}]}."
  [files]
  (into {} (for [[nm fs] (group-by :ns (filter :ns files))
                 :let [spaces (map first (vals (group-by :key (sort-by :path fs))))]
                 :when (next spaces)]
             [nm (mapv #(select-keys % [:key :path]) spaces)])))

(defn- keys-of
  "The keys of the namespaces that `nm` may be in `file` on `platform`, the likeliest
  first."
  [env file platform nm]
  (if-let [spaces (get (:twins env) nm)]
    (map :key (twins/ordered platform (:path file) spaces))
    [nm]))

(defn- ns-id! [env k]
  (or (get-in @(:namespaces env) [k :id])
      (let [id ((:id-fn env)), nm (get (:key-names env) k k)]
        (swap! (:namespaces env) assoc k
               {:id id :name nm :external? (not (contains? (:project-nses env) k))})
        (swap! (:ns-names env) assoc id nm)
        id)))

(defn- var-entity [env id] (get @(:vars env) (get @(:var-keys env) id)))

(defn- add-var! [env k v]
  (swap! (:vars env) assoc k v)
  (swap! (:var-keys env) assoc (:id v) k)
  (:id v))

(defn- var-id
  "The id of var `nm` in namespace `ns-name`. A project var must have been
  defined; an external one is created on first use."
  [env ns-name nm]
  (let [k (str ns-name "/" nm)]
    (or (get-in @(:vars env) [k :id])
        (when-not (contains? (:project-nses env) ns-name)
          (add-var! env k {:id ((:id-fn env)) :ns (ns-id! env ns-name) :name nm :external? true
                           :macro? (boolean (get-in (:externals env) [k :macro?]))})))))

(defn- known-var-id
  "Like `var-id`, but only for a var known to exist: defined in the project, or
  among the externals. Used where nothing else vouches for the name (links)."
  [env ns-name nm]
  (let [k (str ns-name "/" nm)]
    (or (get-in @(:vars env) [k :id])
        (when (contains? (:externals env) k) (var-id env ns-name nm)))))

(defn- var-in
  "The id that `(find env key nm)`, one of the two above, has for var `nm` of the
  namespace that `ns-name` is in `file` on `platform`."
  [find env file platform ns-name nm]
  (some #(find env % nm) (keys-of env file platform ns-name)))

(defn- qualified-name [env id]
  (let [v (var-entity env id)]
    (str (get @(:ns-names env) (:ns v)) "/" (:name v))))

;; ---------------------------------------------------------------------------
;; Context: which symbols may be resolved

(defn- special-usage?
  "clj-kondo reports a special form (`def`, `if`, ...) as a usage of a var in
  clojure.core; it is not one."
  [u]
  (and (core-nses (str (:to u))) (special-forms (str (:name u)))))

(defn- usages-at
  "What the symbol at position `p` is a usage of: first what it is on the JVM."
  [file p]
  (let [us (get-in file [:index :usages p])] (keep #(get us %) [:clj :cljs])))

(defn- head-target
  "The qualified name a call head resolves to, or its literal text."
  [file head]
  (when (= :symbol (:tag head))
    (let [u (first (usages-at file (syntax/position head)))]
      (if (and u (not (special-usage? u)))
        (str (:to u) "/" (:name u))
        (:value head)))))

(defn- head-status
  ":fine when the arguments of a call with this head are code the analyzer
  understands; :unknown when the head is (or may be) a macro it does not
  know, or is one on another platform. A reader conditional is what its
  branches are."
  [env file head]
  (if (not= :symbol (:tag head))
    (if (some #(and (= :symbol (:tag %)) (= :unknown (head-status env file %)))
              (when head (mapcat #(take 1 (branches/read-by % head)) [:clj :cljs :bb])))
      :unknown
      :fine)
    (let [p (syntax/position head)
          {:keys [locals classes]} (:index file)
          [u & more] (remove special-usage? (usages-at file p))
          ;; false in a namespace whose macros are known, nil when nothing is
          macro? (fn [u]
                   (let [to (str (:to u)), target (str to "/" (:name u))]
                     (cond (or (known-nses to) (contains? analysis/known-macros (symbol target))) false
                           (contains? (:tentative env) target) (get (:tentative env) target)
                           (contains? (:externals env) target) (get-in (:externals env) [target :macro?])
                           (:macro u) true)))
          v (:value head)]
      (cond
        u (if (and (false? (macro? u)) (not-any? macro? more)) :fine :unknown)
        (contains? locals p) :fine
        (special-forms v) :fine
        (contains? classes p) :fine
        (or (str/starts-with? v ".") (str/ends-with? v ".")) :fine
        (re-matches #"%\d*|%&" v) :fine
        :else :unknown))))

(defn- string-at [children code k]
  (when-let [i (get code k)]
    (when (= :string (:tag (nth children i))) i)))

(defn- doc-index
  "Index into `children` of the docstring of a known definition form."
  [file children code]
  (let [t (some->> (first code) (nth children) (head-target file))]
    (cond
      (= "def" t) (when (= 4 (count code)) (string-at children code 2))
      (doc-definers t) (when (>= (count code) 4) (string-at children code 2))
      (protocol-definers t) (string-at children code 2))))

(defn- method?
  "Whether a list of `children`, in a form that holds methods, is one: a name, then
  parameters, or arities each with its own. A type that is computed is a call."
  [children]
  (let [[head params] (remove #(= :uneval (:tag %)) (syntax/code-children {:children children}))
        vector-at? #(= :vector (:tag (syntax/strip-meta %)))]
    (and (= :symbol (:tag (syntax/strip-meta head)))
         (or (vector-at? params)
             (and (= :list (:tag params)) (vector-at? (first (syntax/code-children params))))))))

(defn- call-contexts [env file ctx base children]
  (if (or (:quoted? base) (:literal? base) (:sq? base))
    (repeat base)
    (let [code (code-indices children)
          head-i (first code)
          head (some->> head-i (nth children))
          holds? (contains? method-holders (some->> head (head-target file)))
          unknown? (and head (not (and (:methods? ctx) (method? children))) (= :unknown (head-status env file head)))
          doc-i (if (:proto-sig? ctx)
                  (when (>= (count code) 3) (string-at children code (dec (count code))))
                  (doc-index file children code))
          target (some->> head (head-target file))
          proto? (protocol-definers target)
          tests (syntax/case-tests target (:threaded? ctx) children)]
      (map-indexed (fn [i c]
                     (cond-> base
                       (some #(identical? c %) tests) (assoc :quoted? true)
                       (and (syntax/threaders target) (= :list (:tag c))) (assoc :threaded? true)
                       (= i doc-i) (assoc :doc? true)
                       holds? (assoc :methods? true)
                       ;; a branch of a reader conditional, whose vector may be spliced
                       (and (:methods? ctx) (= :keyword (:tag head))) (assoc :methods? true :spliced? true)
                       (and proto? (= :list (:tag c))) (assoc :proto-sig? true)
                       (and unknown? (not= i head-i)) (assoc :literal? true)
                       (idle-heads target) (assoc :idle? true)))
                   children))))

(defn- child-contexts [env file ctx {:keys [tag children]}]
  (let [base (dissoc ctx :doc? :proto-sig? :methods? :spliced? :threaded?)]
    (case tag
      (:quote :uneval) (repeat (assoc base :quoted? true))
      ;; the reader resolves symbols in syntax-quote whatever macro is around
      :syntax-quote (repeat (assoc base :sq? true :outer-literal? (:literal? base) :literal? false))
      (:unquote :unquote-splicing) (repeat (if (:sq? base)
                                             (-> base (dissoc :sq?) (assoc :literal? (:outer-literal? base)))
                                             base))
      (:list :fn) (call-contexts env file ctx base children)
      ;; a method may be in a reader conditional, or have metadata
      (:reader-macro :meta :meta*) (repeat (cond-> base (:methods? ctx) (assoc :methods? true)))
      :vector (repeat (cond-> base (:spliced? ctx) (assoc :methods? true)))
      (repeat base))))

(defn- visit
  "Rebuilds `node`, replacing each leaf by (leaf-fn leaf ctx)."
  [env file leaf-fn ctx node]
  (if-let [kids (:children node)]
    (with-meta (assoc node :children (mapv #(visit env file leaf-fn %1 %2)
                                           (child-contexts env file ctx node) kids))
      (meta node))
    (leaf-fn node ctx)))

(defn- live? [ctx] (not (or (:quoted? ctx) (:literal? ctx) (:sq? ctx))))

(defn- live-symbols
  "Positions of the symbols of a file in code that runs and the analyzer
  understands, with the symbol at each."
  [env file]
  (let [acc (volatile! (transient {}))]
    (doseq [n (:nodes file)]
      (visit env file (fn [node ctx]
                        (when (and (= :symbol (:tag node)) (live? ctx) (not (:idle? ctx)))
                          (vswap! acc assoc! (syntax/position node) node))
                        node)
             {} n))
    (persistent! @acc)))

;; ---------------------------------------------------------------------------
;; Requires, from the ns form

(defn- option-name [k]
  (when (and (= :keyword (:tag k)) (nil? (:ns k)) (not (:auto-resolved? k))) (:name k)))

(defn- plain-symbol? [n] (and (= :symbol (:tag n)) (nil? (:ns n))))

(defn- vector-libspec [prefix {:keys [children]}]
  (when (and (not-any? #(= :comment (:tag %)) children)
             (plain-symbol? (first children))
             (even? (count (rest children))))
    (reduce (fn [edge [k v]]
              (case (option-name k)
                ("as" "as-alias") (if (and (plain-symbol? v) (not (:alias edge)))
                                    (assoc edge :alias (:value v) :alias-kind (keyword (option-name k)))
                                    (reduced nil))
                "refer" (cond (= "all" (option-name v)) (assoc edge :refer-all? true)
                              (and (#{:vector :list} (:tag v)) (every? plain-symbol? (:children v)))
                              (update edge :refers (fnil into []) (map :value (:children v)))
                              :else (reduced nil))
                (update edge :extra (fnil into []) [k v])))
            {:target (str prefix (:value (first children)))}
            (partition 2 (rest children)))))

(defn- drop-empty-refers
  "`:refer []` refers nothing; the edge is the same without it."
  [item]
  (cond-> item (and (:edge item) (empty? (get-in item [:edge :refers]))) (update :edge dissoc :refers)))

(defn- libspec-items [prefix node]
  (case (:tag node)
    :symbol (if (plain-symbol? node)
              [{:edge {:target (str prefix (:value node))} :node node}]
              [{:literal node}])
    :vector (if-let [e (vector-libspec prefix node)] [{:edge e :node node}] [{:literal node}])
    :list (let [[p & specs :as code] (syntax/code-children node)]
            (if (and (nil? prefix) (plain-symbol? p) (= (count code) (count (:children node)))
                     (every? #(#{:symbol :vector} (:tag %)) specs))
              (mapcat #(libspec-items (str (:value p) ".") %) specs)
              [{:literal node}]))
    [{:literal node}]))

(defn- merge-edges
  "One edge per required namespace and what it holds on: a second libspec for the
  same is merged into the first, or kept literal when they conflict."
  [items]
  (reduce (fn [out {:keys [edge node] :as item}]
            (if-not edge
              (conj out item)
              (if-let [i (first (keep-indexed (fn [i o] (when (some-> (:edge o) requires/edge-key (= (requires/edge-key edge))) i)) out))]
                (let [prev (get-in out [i :edge])]
                  (if (and (:alias prev) (:alias edge))
                    (conj out {:literal node})
                    (update-in out [i :edge]
                               #(cond-> %
                                  (:alias edge) (assoc :alias (:alias edge) :alias-kind (:alias-kind edge))
                                  (:refers edge) (update :refers (fnil into []) (:refers edge))
                                  (:refer-all? edge) (assoc :refer-all? true)
                                  (:extra edge) (update :extra (fnil into []) (:extra edge))))))
                (conj out item))))
          []
          items))

(defn- branch-items
  "The items of `entries`, [[node at]]: what is no edge in a conditional of its own."
  [entries]
  (for [[n {:keys [on] :as at}] entries, item (libspec-items nil n)]
    (cond (:edge item) (-> item (update :edge merge at) (assoc :node (if on (first (branches/together [[n at]])) n)))
          on {:literal (first (branches/together [[(:literal item) at]]))}
          :else item)))

(defn- entry-items
  "The items of entry `n` of a clause, which may be a conditional, or have one in it;
  literal when they are none of them edges."
  [n more]
  (let [inside (seq (for [[x at] (branches/inside n) :when (or (not= :default (:on at)) (some :edge (libspec-items nil x)))] [x at]))
        items (when-let [entries (or (branches/entries n) inside)]
                (branch-items (for [[x at] entries] [x (merge at more)])))]
    (if (and (some :edge items) (or (not inside) (every? :edge items)))
      items
      (branch-items [[n more]]))))

(defn- clause-named
  "Those of `kinds`, {name what-its-entries-are-besides}, that `clause` is."
  [kinds {:keys [tag children]}]
  (when (= :list tag) (kinds (option-name (first children)))))

(defn- clause-items
  "The items of `clause` of an ns form, also of a conditional around such, that is
  of a `kind`; nil when it requires nothing."
  [kind clause]
  (if-let [more (kind clause)]
    (or (seq (mapcat #(entry-items % more) (rest (:children clause)))) [])
    (some-> (branches/split-clause clause kind) :entries branch-items)))

(defn- clause-kind
  "The kinds of clauses (`clause-named`) read in `ns-node`: those for macros only
  when each entry of them is an edge, as what is literal is one of a :require."
  [ns-node]
  (let [macros (partial clause-named {"require-macros" {:macros? true}})]
    (partial clause-named
             (cond-> {"require" {}}
               (every? :edge (merge-edges (mapcat (partial clause-items macros) (:children ns-node))))
               (assoc "require-macros" {:macros? true})))))

(defn- parse-requires [ns-node]
  (->> (:children ns-node)
       (mapcat (partial clause-items (clause-kind ns-node)))
       merge-edges
       (mapv #(drop-empty-refers (dissoc % :node)))
       requires/ordered))

(defn- ns-context
  "Name-level lookups for resolving spellings in a namespace."
  [items]
  {:aliases (requires/aliases items)
   :refers (requires/refers items)
   :refer-all (into #{} (comp (keep :edge) (filter :refer-all?) (remove :on) (map :target)) items)
   ;; what they are on one platform
   :on (into {} (for [p [:clj :cljs] :let [its (requires/on items p)]]
                  [p {:aliases (requires/aliases-on items p)
                      :refers (requires/refers its)
                      :refer-all (into #{} (comp (map :edge) (filter :refer-all?) (map :target)) its)}]))})

;; ---------------------------------------------------------------------------
;; Resolution of leaves

(defn- spelling
  "How `node` spells a reference into `target-ns`, when the graph can print it
  back: through an alias, a refer, the namespace's name, or unqualified. By what
  those are on `platform`, or, without one, on all."
  [env {ns-name :ns k :key} platform node target-ns]
  (let [{:keys [aliases refers refer-all]} (get-in (:ns-ctx env) (cond-> [k] platform (conj :on platform)))
        lex (:ns node)]
    (cond
      lex (cond (= target-ns (get aliases lex)) :alias
                (= target-ns lex) :qualified)
      (= target-ns ns-name) :same-ns
      (= target-ns (get refers (:name node))) :refer
      (contains? refer-all target-ns) :refer
      (core-nses target-ns) :core)))

(defn- def-key
  "The key of the var that `d`, found in `file`, defines."
  [env file d]
  (let [nm (str (:ns d))]
    (str (if (= nm (:ns file)) (:key file) (first (keys-of env file nil nm))) "/" (:name d))))

(defn- definition
  "The definition at `node`: the var whose name it is, plus the vars derived
  from that name (a record's constructors). A declare of a var defined
  elsewhere is a reference to it."
  [env file node defs]
  (when-let [d (and (nil? (:ns node)) (first (filter #(= (:name node) (str (:name %))) defs)))]
    (when-let [v (get @(:vars env) (def-key env file d))]
      (if (and (declares (:defined-by d)) (not (:declare-only? v)))
        (edge-node node {:role :reference :target-var (:id v) :spelling :same-ns})
        (let [derived (keep #(when-not (= d %) (get-in @(:vars env) [(def-key env file %) :id])) defs)]
          (edge-node node (cond-> {:role :definition :target-var (:id v)}
                            (seq derived) (assoc :derived (vec derived)))))))))

(defn- defined-again
  "The edge of a name that code that never runs defines at `node`: to the var of
  that name that is there without it, or nil, as it makes none."
  [env file node defs]
  (when-let [d (and (nil? (:ns node)) (first (filter #(= (:name node) (str (:name %))) defs)))]
    (when-let [v (get @(:vars env) (def-key env file d))]
      (edge-node node {:role :reference :target-var (:id v) :spelling :same-ns}))))

(defn- same-lib?
  "Whether namespaces `a` and `b` are one, or ClojureScript's own for Clojure's:
  clojure.test is cljs.test there."
  [a b]
  (or (= a b) (= (str/replace a #"^clojure\." "cljs.") b)))

(defn- reference
  "The edge that `usages`, {platform usage}, make of `node`: what it is on the first
  of them, and in :targets what else it is on another. Nil when that is not known:
  its text stays, then, whatever is renamed."
  [env file node usages]
  (let [found (for [p [:clj :cljs] :let [u (usages p)] :when u
                    :let [to (str (:to u)), nm (str (:name u)), plain? (and (= nm (:name node)) (not (special-usage? u)))
                          sp (when plain? (spelling env file p node to))]]
                {:platform p :to to :spelling sp :id (when sp (var-in var-id env file p to nm))})
        {:keys [to id] sp :spelling} (first found)
        core? #(= :core (:spelling %))
        others (remove #(or (= id (:id %)) (and (core? (first found)) (core? %)) (and (nil? (:id %)) (same-lib? to (:to %)))) (rest found))]
    (when (and id (or (= :core sp) (every? :id others)))
      (edge-node node (cond-> {:role :reference :target-var id :spelling sp}
                        (some :id others) (assoc :targets (into {} (keep #(when (:id %) [(:platform %) (:id %)])) others)))))))

(defn- decide
  "What macro expansion says a symbol is, from every role it took in the
  expanded code: [:reference k] or [:definition k] when they agree, else nil.
  A local anywhere keeps it literal (locals come later)."
  [roles]
  (let [{defs :definition refs :reference locals :local} (group-by first roles)
        targets (set (map second (concat defs refs)))]
    (when (and (empty? locals) (= 1 (count targets)))
      [(if (seq defs) :definition :reference) (first targets)])))

(defn- expanded
  "The edge macro expansion gives the symbol `node`, or nil."
  [env file node]
  (when-let [[kind k] (decide (get-in file [:expansion :roles (syntax/position node)]))]
    (let [[ns-name nm] (split-name k)]
      (when (= nm (:name node))
        (case kind
          :reference (when-let [sp (spelling env file nil node ns-name)]
                       (when-let [id (var-in var-id env file nil ns-name nm)]
                         (edge-node node {:role :reference :target-var id :spelling sp :resolved-by :expansion})))
          :definition (when (nil? (:ns node))
                        (when-let [id (get-in @(:vars env) [(def-key env file {:ns ns-name :name nm}) :id])]
                          (edge-node node {:role :definition :target-var id :resolved-by :expansion}))))))))

(defn- resolve-symbol
  "Static resolution first; where it finds nothing, macro expansion (outside
  quoted code and syntax-quote, which the reader settles). What stays text says in its
  metadata when it is a local (`local?`): so it is known of code just read, and not stored."
  [env file node ctx]
  (let [p (syntax/position node)]
    (or (when (live? ctx)
          (if (:idle? ctx)
            (some->> (get-in file [:index :defs p]) (defined-again env file node))
            (some->> (get-in file [:live-defs p]) (definition env file node))))
        (when (or (:sq? ctx) (not (or (:quoted? ctx) (:literal? ctx))))
          (when-let [us (get-in file [:index :usages p])] (reference env file node us)))
        (when-not (or (:quoted? ctx) (:sq? ctx))
          (expanded env file node))
        (cond-> node (contains? (get-in file [:index :locals]) p) (vary-meta assoc ::local? true)))))

(defn- alias-ref
  "`::alias/k` and `#::alias{}` are resolved by the reader, through an alias."
  [env file node]
  (if-let [target (and (:auto-resolved? node) (:ns node)
                       (get-in (:ns-ctx env) [(:key file) :aliases (:ns node)]))]
    (edge-node node (cond-> {:role :reference :target-ns (ns-id! env (first (keys-of env file nil target))) :spelling :alias}
                      (= :keyword (:tag node)) (assoc :name (:name node))))
    node))

(def ^:private link-pattern #"\[\[([^\[\]\s]+)\]\]")

(defn- split-links [text]
  (let [m (re-matcher link-pattern text)]
    (loop [start 0 out []]
      (if (.find m)
        (recur (.end m) (cond-> out
                          (< start (.start m)) (conj [:text (subs text start (.start m))])
                          true (conj [:link (.group m 1)])))
        (cond-> out (< start (count text)) (conj [:text (subs text start)]))))))

(defn- resolve-link [env file text]
  (let [[lex nm] (split-name text)
        {:keys [aliases refers]} (get (:ns-ctx env) (:key file))
        known (fn [ns-name] (var-in known-var-id env file nil ns-name nm))
        found (fn [spelling id] (when id {:spelling spelling :target-var id}))]
    (if lex
      (if-let [t (get aliases lex)]
        (found :alias (known t))
        (found :qualified (known lex)))
      (or (found :same-ns (known-var-id env (:key file) nm))
          (when-let [t (get refers nm)] (found :refer (known t)))
          (some #(found :core (known-var-id env % nm)) core-nses)
          (let [k (first (keys-of env file nil nm))]
            (when (contains? @(:namespaces env) k)
              {:spelling :qualified :target-ns (ns-id! env k)}))))))

(defn- segments
  "Text with its [[links]] resolved: text segments and link edges."
  [env file text]
  (reduce (fn [acc [kind s]]
            (if-let [r (and (= :link kind) (resolve-link env file s))]
              (conj acc (merge {:tag :link :role :reference} r))
              (let [t (if (= :link kind) (str "[[" s "]]") s)]
                (if (= :text (:tag (peek acc)))
                  (conj (pop acc) (update (peek acc) :value str t))
                  (conj acc {:tag :text :value t})))))
          []
          (split-links text)))

(defn- doc-node
  "A docstring, its text kept raw until `resolve-texts` resolves its links."
  [node]
  (let [v (:value node)]
    (with-meta {:tag :doc :raw (subs v 1 (dec (count v)))} (meta node))))

(defn- resolve-texts
  "Resolves the [[links]] in the docstrings and comments under `node`. Runs once
  all code is resolved, so that every var a link may name is known."
  [env file node]
  (cond
    (and (= :doc (:tag node)) (:raw node))
    (with-meta {:tag :doc :children (segments env file (:raw node))} (meta node))

    (and (= :comment (:tag node)) (:value node))
    (let [segs (segments env file (:value node))]
      (if (some #(= :link (:tag %)) segs)
        (with-meta (cond-> {:tag :comment :children segs} (:trailing? node) (assoc :trailing? true))
          (meta node))
        node))

    (:children node)
    (with-meta (update node :children #(mapv (partial resolve-texts env file) %)) (meta node))

    :else node))

(defn- resolve-leaf [env file node ctx]
  (case (:tag node)
    :symbol (resolve-symbol env file node ctx)
    (:keyword :map-qualifier) (alias-ref env file node)
    :string (if (:doc? ctx) (doc-node node) node)
    node))

(defn- resolve-ns-name [env file node]
  (if (#{:meta :meta*} (:tag node))
    (update node :children #(conj (pop %) (resolve-ns-name env file (peek %))))
    (edge-node node {:role :definition :target-ns (ns-id! env (:key file))})))

(defn- resolve-ns-form
  "The ns form: its name a definition, its docstring a doc node, and its
  :require clauses one placeholder printed from the require edges."
  [env file node]
  (let [kids (:children node)
        code (code-indices kids)
        name-i (get code 1)
        doc-i (string-at kids code 2)
        kind (clause-kind node)
        requires? (comp some? (partial clause-items kind))
        first-req (first (keep-indexed (fn [i c] (when (requires? c) i)) kids))
        leaf (fn [n ctx] (resolve-leaf env file n ctx))]
    (assoc node :children
           (into [] (comp (map-indexed (fn [i c]
                                         (cond (= i name-i) [(resolve-ns-name env file c)]
                                               (= i doc-i) [(doc-node c)]
                                               (requires? c) [(when (= i first-req) (with-meta {:tag :requires} (meta c)))
                                                              ;; what else a conditional has
                                                              (some->> (:rest (branches/split-clause c kind)) (visit env file leaf {}))]
                                               :else [(visit env file leaf {} c)])))
                          cat (filter some?))
                 kids))))

(defn- resolve-code [env file]
  (if-not (:index file)
    (:nodes file)
    (let [leaf (fn [n ctx] (resolve-leaf env file n ctx))
          ns-i (first (keep-indexed (fn [i n] (when (ns-form? n) i)) (:nodes file)))]
      (vec (map-indexed (fn [i n] (if (= i ns-i) (resolve-ns-form env file n) (visit env file leaf {} n)))
                        (:nodes file))))))

;; ---------------------------------------------------------------------------
;; Units

(defn- resolved-name [env node]
  (if (and (= :reference (:role node)) (:target-var node))
    (qualified-name env (:target-var node))
    (when (= :symbol (:tag node)) (:value node))))

(defn- branch-forms
  "The forms in the branches of `node`, a reader conditional; nil for another."
  [{:keys [tag children]}]
  (let [[{:keys [value]} branches] children]
    (when (and (= :reader-macro tag) (#{"?" "?@"} value))
      (cond->> (take-nth 2 (rest (syntax/code-children branches))) (= "?@" value) (mapcat syntax/code-children)))))

(defn- anchor-of
  "What `node`, a top-level form, is the anchor of, nil for none. A reader
  conditional is one where a branch has a definition: of the first."
  [env node]
  (if-not (= :list (:tag node))
    (first (filter #(= :def (:kind %)) (keep (partial anchor-of env) (branch-forms node))))
    (let [[head a] (syntax/code-children node)
          a (some-> a syntax/strip-meta)
          h (resolved-name env head)]
      (cond
        (and (= "ns" h) (:target-ns a) (= :definition (:role a)))
        {:kind :ns :ns (:target-ns a)}

        (and (definers h) (= :definition (:role a)) (:target-var a))
        {:kind :def :var (:target-var a)}

        (and (method-heads h) (= :reference (:role a)) (:target-var a))
        {:kind :method :var (:target-var a)}

        (extend-heads h)
        (cond-> {:kind :extend} (:target-var a) (assoc :var (:target-var a)))

        ;; a macro defining the var named in the usual name position
        (and (= :definition (:role a)) (:target-var a))
        {:kind :def :var (:target-var a)}))))

(defn- unit-macros
  "Ids of the macros outside the known namespaces that the expansion of a
  unit's items went through."
  [env file items]
  (set (for [item items
             k (get-in file [:expansion :macros (syntax/position item)])
             :let [[ns-name nm] (split-name k)]
             :when (not (known-nses ns-name))
             :let [id (var-in var-id env file nil ns-name nm)]
             :when id]
         id)))

(defn- nodes-in [items] (mapcat #(tree-seq :children :children %) items))

;; ---------------------------------------------------------------------------
;; Building

(defn- prepare [expansion {:keys [path text]}]
  (let [d (dialect path)
        nodes (try (syntax/parse text)
                   (catch Exception e
                     (throw (ex-info (str path " is not readable as Clojure: " (ex-message e))
                                     (merge {:path path} (select-keys (ex-data e) [:row :col]))
                                     e))))
        ns (when (#{:clj :cljs :cljc} d) (file-ns nodes))]
    {:path path :dialect d :nodes nodes :ns ns
     :index (when ns
              (cond-> (analysis/analyze text d)
                (= :cljc d) (analysis/analyze-also (map (partial branches/bared text nodes) (branches/unread nodes)))))
     :expansion (when ns (get expansion path))}))

(defn- tentative-macros
  "Whether each var the analyzer saw defined is a macro, before knowing which
  definitions are in code it understands."
  [files]
  (reduce (fn [m d]
            (update m (str (:ns d) "/" (:name d)) #(or % (boolean (:macro d)))))
          {}
          (mapcat #(apply concat (vals (get-in % [:index :defs]))) files)))

(defn- define-expanded-vars!
  "Creates the vars macro expansion says a file defines where the analyzer saw
  no definition: the names given to unknown definition macros."
  [env file]
  (let [symbols (into {} (comp (mapcat #(tree-seq :children :children %))
                               (filter #(= :symbol (:tag %)))
                               (map (juxt syntax/position identity)))
                      (:nodes file))]
    (doseq [[p roles] (get-in file [:expansion :roles])
            :let [[kind k] (decide roles)
                  [ns-name nm] (some-> k split-name)
                  node (get symbols p)
                  k (when k (def-key env file {:ns ns-name :name nm}))]
            :when (and (= :definition kind) node (nil? (:ns node)) (= nm (:name node))
                       (= ns-name (:ns file))
                       (not (contains? (get-in file [:index :defs]) p))
                       (not (get @(:vars env) k)))]
      (add-var! env k {:id ((:id-fn env)) :ns (ns-id! env (:key file)) :name nm :external? false
                       :macro? (boolean (get-in file [:expansion :vars (str ns-name "/" nm) :macro?]))
                       :declare-only? false}))))

(defn- define-vars!
  "Creates the project's vars from the definitions found in live code, and
  answers each file with its live definitions by position."
  [env files]
  (vec
   (for [file files]
     (if-not (:index file)
       file
       (let [live (live-symbols env file)
             defs (into (sorted-map) (filter (fn [[p _]] (contains? live p))) (get-in file [:index :defs]))]
         (doseq [[_ ds] defs
                 d ds
                 :let [k (def-key env file d)
                       [space] (split-name k)
                       declare? (contains? declares (:defined-by d))]]
           (if-let [v (get @(:vars env) k)]
             (when (and (:declare-only? v) (not declare?))
               ;; the real definition, not the declare, says what the var is
               (swap! (:vars env) update k assoc :declare-only? false :macro? (boolean (:macro d))))
             (add-var! env k {:id ((:id-fn env)) :ns (ns-id! env space) :name (str (:name d))
                              :macro? (boolean (:macro d)) :external? false :declare-only? declare?})))
         (define-expanded-vars! env file)
         (assoc file :live-defs defs))))))

(defn- edge-ids
  "A parsed require edge of `file` with its target as a namespace id and its refers as
  var ids (a name stays a string when it names no known var)."
  [env file {:keys [target refers on macros?] :as edge}]
  (let [platform (if macros? :clj on)]
    (cond-> (assoc edge :target (ns-id! env (first (keys-of env file platform target))))
      refers (assoc :refers (mapv #(or (var-in var-id env file platform target %) %) refers)))))

(defn orders-pruned
  "Graph `g` without what its `:order` conflicts say of units that are gone."
  {:examples {[{:units {1 {}} :conflicts {:a {:kind :order :units [1 2]} :b {:kind :order :units [2]} :c {:kind :rename}}}]
              {:units {1 {}} :conflicts {:a {:kind :order :units [1]} :c {:kind :rename}}}
              [{:units {} :conflicts {:b {:kind :order :units [2]}}}] {:units {}}
              [{:units {}}] {:units {}}}}
  [{:keys [units conflicts] :as g}]
  (let [left (into {} (for [[id c] conflicts
                            :let [c (cond-> c (= :order (:kind c)) (update :units #(filterv units %)))]
                            :when (or (not= :order (:kind c)) (seq (:units c)))]
                        [id c]))]
    (if (seq left) (assoc g :conflicts left) (dissoc g :conflicts))))

(defn with-origins
  "Graph `g` with the origin of each require edge worked out from its code: a
  require is :derived when the namespace's code reaches the target through
  it (a reference spelled through an alias, a refer, or the namespace's
  name), :explicit otherwise or with `:refer :all`."
  [g]
  (let [nm #(get-in g [:namespaces % :name])
        used (reduce (fn [m {:keys [ns units]}]
                       (update m ns (fnil into #{})
                               (for [n (nodes-in (mapcat #(get-in g [:units % :items]) units))
                                     :when (and (= :reference (:role n)) (#{:alias :refer :qualified} (:spelling n)))
                                     target (or (seq (map #(get-in g [:vars % :ns]) (named n))) [(:target-ns n)])]
                                 (nm target))))
                     {}
                     (filter :ns (vals (:files g))))]
    (update g :requires
            (fn [requires]
              (into {} (for [[ns-id items] requires]
                         [ns-id (mapv (fn [{:keys [edge] :as item}]
                                        (if-not edge
                                          item
                                          ;; one of some platforms, or for macros, is used by what is not followed, too
                                          {:edge (assoc edge :origin (if (and (not (:refer-all? edge)) (not (:on edge)) (not (:macros? edge))
                                                                              (contains? (get used ns-id) (nm (:target edge))))
                                                                       :derived
                                                                       :explicit))}))
                                      (requires/ordered items))]))))))

(defn tidied
  "Graph `g` with what follows from its code worked out again: the origins of its
  requires, and no order told of units that are gone."
  [g]
  (with-origins (orders-pruned g)))

(defn build
  "Builds the graph of `sources`, a seq of {:path :text}.
  Options:
    :externals  {\"ns/name\" {:macro? bool}} for code outside the project;
                defaults to clojure.core and clojure.test
    :id-fn      makes a new id; random UUIDs by default
    :expansion  what macro expansion found, by path (robertluo.clodolt.clojure.expansion)"
  ([sources] (build sources {}))
  ([sources {:keys [externals id-fn expansion] :or {id-fn random-uuid}}]
   (let [files (keyed (mapv (partial prepare expansion) sources))
         env {:id-fn id-fn
              :externals (or externals @default-externals)
              :project-nses (set (keep :key files))
              :key-names (into {} (map (juxt :key :ns)) files)
              :twins (twins-in files)
              :namespaces (atom {})
              :ns-names (atom {})
              :vars (atom {})
              :var-keys (atom {})}
         _ (doseq [n (sort (:project-nses env))] (ns-id! env n))
         env (assoc env :tentative (tentative-macros files))
         files (define-vars! env files)
         ns-forms (reduce (fn [m f] (if-let [n (and (:ns f) (first (filter ns-form? (:nodes f))))]
                                      (update m (:key f) #(or % [f n]))
                                      m))
                          {} files)
         parsed (update-vals ns-forms (comp parse-requires second))
         env (assoc env :ns-ctx (update-vals parsed ns-context))
         parsed (into {} (for [[k items] parsed, :let [[file] (ns-forms k)]]
                            [k (mapv #(cond-> % (:edge %) (update :edge (partial edge-ids env file))) items)]))
         code (mapv #(resolve-code env %) files)
         ;; realized here: building units assigns each var its :unit
         file-units (doall
                     (for [[file nodes] (map vector files code)]
                      (let [fid (id-fn)
                            nodes (if (:ns file) (mapv #(resolve-texts env file %) nodes) nodes)
                            units (for [u (unit/group nodes #(anchor-of env %))
                                        :let [ms (unit-macros env file (:items u))]]
                                    (cond-> (merge {:id (id-fn) :file fid :anchor (:anchor u) :items (:items u)}
                                                   (or (:identity u) {:kind :head}))
                                      (seq ms) (assoc :macros ms)))
                            units (vec units)]
                        (doseq [u units
                                n (nodes-in (:items u))
                                :when (and (= :definition (:role n)) (:target-var n))
                                id (cons (:target-var n) (:derived n))
                                :let [k (get @(:var-keys env) id)]]
                          (swap! (:vars env) update k #(cond-> % (nil? (:unit %)) (assoc :unit (:id u)))))
                        {:file {:id fid :path (:path file) :dialect (:dialect file)
                                :ns (some->> (:key file) (ns-id! env)) :units (mapv :id units)}
                         :units units
                         :ns (:ns file)})))
         requires (into {} (for [[k items] parsed :when (seq items)]
                             [(ns-id! env k) items]))]
     (with-origins
      {:namespaces (into {} (map (juxt :id identity)) (vals @(:namespaces env)))
      :vars (into {} (map (fn [v] [(:id v) (dissoc v :declare-only?)])) (vals @(:vars env)))
      :requires requires
      :files (into {} (map (fn [{:keys [file]}] [(:id file) file])) file-units)
      :units (into {} (comp (mapcat :units) (map (juxt :id identity))) file-units)}))))

;; ---------------------------------------------------------------------------
;; Comparing graphs

(defn canonical
  "The graph with ids replaced by names, so that two graphs of the same code
  compare equal."
  [{:keys [namespaces vars requires files units]}]
  (let [names (frequencies (map :name (vals namespaces)))
        homes (twins/homes {:files files})
        ns-name #(let [nm (get-in namespaces [% :name])] (if (< 1 (names nm 0)) (str nm " " (homes %)) nm))
        var-name #(let [v (get vars %)] (str (ns-name (:ns v)) "/" (:name v)))
        node (fn canon [n]
               (cond-> n
                 (:target-var n) (update :target-var var-name)
                 (:targets n) (update :targets update-vals var-name)
                 (:derived n) (update :derived #(mapv var-name %))
                 (:target-ns n) (update :target-ns ns-name)
                 (:children n) (update :children #(mapv canon %))))
        item (fn [{:keys [edge literal]}]
               (if edge
                 {:edge (cond-> (update edge :target ns-name)
                          (:refers edge) (update :refers #(mapv (fn [r] (if (string? r) r (var-name r))) %)))}
                 {:literal (node literal)}))
        unit (fn [u] {:identity (cond-> (select-keys u [:kind :var :ns :macros])
                                  (:var u) (update :var var-name)
                                  (:ns u) (update :ns ns-name)
                                  (:macros u) (update :macros #(set (map var-name %))))
                      :anchor (:anchor u)
                      :items (mapv node (:items u))})]
    {:namespaces (into (sorted-map) (map (juxt (comp ns-name :id) :external?)) (vals namespaces))
     :vars (into (sorted-map) (map (fn [[id v]] [(var-name id) (select-keys v [:macro? :external?])])) vars)
     :requires (into (sorted-map) (map (fn [[id items]] [(ns-name id) (mapv item items)])) requires)
     :files (into (sorted-map)
                  (map (fn [f] [(:path f) {:ns (some-> (:ns f) ns-name)
                                           :units (mapv #(unit (get units %)) (:units f))}]))
                  (vals files))}))

(defn differing-files
  "The paths of the files that graphs `a` and `b` do not hold alike, their ids
  aside."
  [a b]
  (let [of (fn [g] (let [{:keys [files requires]} (canonical g)] (update-vals files #(assoc % :requires (get requires (:ns %))))))
        x (of a), y (of b)]
    (vec (sort (filter #(not= (x %) (y %)) (into (set (keys x)) (keys y)))))))
