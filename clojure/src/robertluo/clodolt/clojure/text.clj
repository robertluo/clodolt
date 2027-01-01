(ns robertluo.clodolt.clojure.text
  "Code as text (docs/ai.md, Code as text): a definition, method or
  extension printed as Clojure source, as its namespace writes it, and read
  back from such text into the graph's nodes, its references edges.

    (defn greet \"Greets with [[str/upper-case]].\" [name]
      (str/upper-case (str \"hi \" name)))

  Reading never guesses: a symbol is what Clojure resolves it to in the
  namespace. A qualified one names a var through an alias or a namespace's
  name; a bare one, unless a form around it binds it (a parameter, a let),
  names the namespace's own var, a refer, or the language's core; else it
  is a symbol. So is one through an alias that code makes as it runs, a comment's
  own `(require '[a.b :as x])`. `#clj/sym x` keeps as a symbol one that would resolve (in
  a macro the analyzer does not know), `#clj/def x` marks a definition's
  name outside the usual name position, `#clj/ns my.ns` a reference to a
  namespace.

  Text is parsed with the syntax parser, not evaluated: the order of maps
  and sets, comments and the reader's shorthands are kept as written. What
  is printed reads back to the same nodes: printing and reading share one
  classifier of the symbols of a form, and the printer qualifies a
  reference where its bare name would not read back as it."
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.idle :as idle]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.twins :as twins]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.view :as view]))

(defn- refuse [msg] (throw (ex-info msg {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; What a namespace sees

(def ^:private special-forms
  #{"def" "if" "do" "let*" "letfn*" "loop*" "recur" "fn*" "quote" "var" "throw"
    "try" "catch" "finally" "monitor-enter" "monitor-exit" "new" "set!" "."
    "case*" "import*" "deftype*" "reify*" "&" "js*"})

(def ^:private core-nses #{"clojure.core" "cljs.core"})

(defn- spec-aliases
  "The alias nodes of the libspecs in `node`: `x` of `[a.b :as x]`."
  [node]
  (for [spec (tree-seq :children :children node) :when (= :vector (:tag spec))
        [k v] (partition 2 1 (syntax/code-children spec))
        :when (and (= :keyword (:tag k)) (#{":as" ":as-alias"} (:value k)))]
    v))

(defn context
  "What reading and printing in namespace `ns-id` of graph `g` look up."
  [g ns-id]
  (let [vars (into {} (for [v (vals (:vars g))] [[(:ns v) (:name v)] v]))
        items (get-in g [:requires ns-id])
        dialect (some #(when (= ns-id (:ns %)) (:dialect %)) (vals (:files g)))
        cores (if (= :cljs dialect) ["cljs.core" "clojure.core"] ["clojure.core" "cljs.core"])]
    {:g g
     :ns ns-id
     :ns-name (get-in g [:namespaces ns-id :name])
     ;; where bare names of the language are found, by the file's dialect
     :cores cores
     :items items
     :platforms (branches/platforms dialect)
     ;; what is another on one of them
     :by (into {} (for [p [:clj :cljs :bb :cljr] :let [its (requires/on items p)]]
                    [p {:platform p :edges (map :edge its) :aliases (requires/aliases-on items p) :several #{}
                        :cores (if (= :cljs p) ["cljs.core" "clojure.core"] ["clojure.core" "cljs.core"])}]))
     ;; the namespaces of each name, and where this one is
     :spaces (twins/by-name g)
     :path (get (twins/homes g) ns-id)
     :vars vars
     ;; of its own names, those that only a comment defines
     :idle (delay (idle/names g (for [[[at] v] vars :when (= ns-id at)] (:id v))))
     :edges (keep :edge items)
     :aliases (requires/aliases items)
     ;; of a JavaScript library, `["http" :as http]`: no namespace of the graph
     :foreign (into #{} (comp (keep :literal) (mapcat spec-aliases) (keep :name)) items)
     ;; an alias, or a name referred, that is another on another platform
     :several (into (into #{} (map #(vector :alias %)) (requires/open-aliases items))
                    (map #(vector :refer %)) (requires/open-refers #(if (uuid? %) (get-in g [:vars % :name]) %) items))}))

(defn- ns-name-of [cx id] (get-in cx [:g :namespaces id :name]))

(defn- var-at [cx ns-id nm] (get (:vars cx) [ns-id nm]))

(defn- ids-of
  "The namespaces that `ns-name` may be here, the likeliest first."
  [cx ns-name]
  (map :id (twins/ordered (:platform cx) (:path cx) (get (:spaces cx) ns-name))))

(defn- var-in "Var `nm` of the namespace that `ns-name` is here." [cx ns-name nm]
  (some #(var-at cx % nm) (ids-of cx ns-name)))

(defn- full-name
  "The qualified name of a var: {:var id} or {:name \"ns/name\"}."
  [cx {:keys [var name]}]
  (if var
    (let [v (get-in cx [:g :vars var])] (str (ns-name-of cx (:ns v)) "/" (:name v)))
    name))

(defn- same-var?
  "Whether targets `a` and `b` are one var: a name alone tells no two apart
  that are of namespaces of one name."
  [cx a b]
  (if (and (:var a) (:var b)) (= (:var a) (:var b)) (= (full-name cx a) (full-name cx b))))

(defn- known
  "Var `nm` of the namespace named `ns-name`: {:var id} when the graph has it,
  {:name \"ns/nm\"} for one of clojure.core and clojure.test it lacks yet."
  [cx ns-name nm]
  (if-let [v (var-in cx ns-name nm)]
    {:var (:id v)}
    (let [k (str ns-name "/" nm)]
      (when (contains? @graph/default-externals k) {:name k}))))

(defn- plain
  "What bare `nm` names in the namespace, as Clojure resolves it, and how
  that is spelled: [spelling target], or nil."
  [cx nm]
  (or (when-let [v (var-at cx (:ns cx) nm)] [:same-ns {:var (:id v)}])
      (some (fn [{:keys [target refers refer-all?]}]
              (or (some (fn [r]
                          (cond (uuid? r) (let [v (get-in cx [:g :vars r])]
                                            (when (= nm (:name v)) [:refer {:var r}]))
                                (= nm r) [:refer (or (known cx (ns-name-of cx target) nm)
                                                     {:name (str (ns-name-of cx target) "/" nm)})]))
                        refers)
                  (when refer-all?
                    (when-let [v (var-in cx (ns-name-of cx target) nm)] [:refer {:var (:id v)}]))))
            (:edges cx))
      ;; the language's public vars: a private one is not seen bare
      (some #(when (or (not= "clojure.core" %) (contains? @graph/default-externals (str % "/" nm)))
               (when-let [t (known cx % nm)] [:core t]))
            (:cores cx))))

(defn- library-like?
  "Whether a qualifier no namespace has is taken for a library's namespace
  rather than a class: its last segment starts in lower case."
  [q]
  (and (not= "js" q)
       (let [seg (peek (str/split q #"\."))]
         (and (seq seg) (Character/isLowerCase (.charAt ^String seg 0))))))

(defn- qualifier
  "What qualifier `q` names: [:alias ns-id], [:qualified ns-id], [:library
  q], or nil for a class, a JavaScript library's alias, or one that is several
  namespaces'."
  [cx q]
  (cond
    (contains? (:several cx) [:alias q]) nil
    (contains? (:aliases cx) q) [:alias (get (:aliases cx) q)]
    (contains? (:spaces cx) q) [:qualified (first (ids-of cx q))]
    ;; an alias only elsewhere is none here
    (some #(= q (:alias (:edge %))) (:items cx)) nil
    (contains? (:foreign cx) q) nil
    (library-like? q) [:library q]))

(defn made-aliases
  "The aliases that code among `nodes` makes as it runs, in a comment say:
  `(require '[a.b :as x])`, `(alias 'x 'a.b)`. `(name-of node)`: the bare name
  of the symbol at a call's head."
  [name-of nodes]
  (let [symbol-name #(when (= :symbol (:tag %)) (:name %))
        made (fn [n]
               (let [[head & args] (when (= :list (:tag n)) (syntax/code-children n))]
                 (case (when (= :symbol (:tag head)) (name-of head))
                   ("require" "require-macros" "use")
                   (map symbol-name (mapcat spec-aliases args))
                   "alias" (when (= :quote (:tag (first args))) [(symbol-name (first (:children (first args))))])
                   nil)))]
    (into #{} (comp (mapcat #(tree-seq :children :children %)) (mapcat made) (remove nil?)) nodes)))

(defn- made?
  "Whether qualifier `q` is an alias that code makes, and none of the
  namespace: code in the text read (:made cx), or beside it (:made-beside cx),
  a delay, where no namespace required has that name."
  [cx q]
  (and (not (contains? (:aliases cx) q))
       (or (contains? (:made cx) q)
           (and (:made-beside cx)
                (not-any? #(= q (ns-name-of cx (:target %))) (:edges cx))
                (contains? @(:made-beside cx) q)))))

(defn- beside
  "The aliases that code in the namespace of `cx` makes."
  [{:keys [g ns]}]
  (made-aliases #(or (:name %) (get-in g [:vars (:target-var %) :name]))
                (for [f (vals (:files g)) :when (= ns (:ns f)), u (:units f), i (get-in g [:units u :items])] i)))

(defn- project-ns? [cx id] (some #(= id (:ns %)) (vals (get-in cx [:g :files]))))

(defn- reference
  "The reference qualified symbol `q`/`nm` makes, spelled as written:
  {:target :spelling}, or {:missing \"q/nm\"} for a project namespace's var
  that is not there."
  [cx [kind x] nm]
  (case kind
    :library {:target {:name (str x "/" nm)} :spelling :qualified}
    (let [v (or (var-in cx (ns-name-of cx x) nm) (var-at cx x nm))]
      (if (and (nil? v) (project-ns? cx x))
        {:missing (str (ns-name-of cx x) "/" nm)}
        {:target (if v {:var (:id v)} {:name (str (ns-name-of cx x) "/" nm)})
         :spelling (if (= :alias kind) :alias :qualified)}))))

;; ---------------------------------------------------------------------------
;; Positions: which symbols name what a form defines, which strings are docs

(def ^:private tags #{"clj/sym" "clj/def" "clj/ns"})

(defn- tag-of
  "\"clj/sym\", \"clj/def\" or \"clj/ns\" for a node so tagged, else nil."
  [{:keys [tag children]}]
  (when (= :reader-macro tag)
    (tags (:value (first children)))))

(defn- code-of [node] (vec (syntax/code-children node)))

(defn- bare? [n] (and (= :symbol (:tag n)) (nil? (:ns n))))

(defn- macro? [cx {:keys [var name]}]
  (if var
    (boolean (get-in cx [:g :vars var :macro?]))
    (boolean (get-in @graph/default-externals [name :macro?]))))

(defn- head-target
  "What a call head names: [qualified-name macro?] for a var, [name false]
  for a bare head."
  [cx decide h]
  (when (= :symbol (:tag h))
    (let [d (decide h)]
      (cond
        (= :ref (:kind d)) [(full-name cx (:target d)) (macro? cx (:target d))]
        (and (= :literal (:kind d)) (bare? h)) [(:name h) false]))))

(def ^:private doc-definers #{"clojure.core/defn" "clojure.core/defn-" "clojure.core/defmacro" "clojure.core/defmulti"
                              "cljs.core/defn" "cljs.core/defn-" "cljs.core/defmacro" "cljs.core/defmulti"})
(def ^:private protocol-definers #{"clojure.core/defprotocol" "cljs.core/defprotocol"})
(def ^:private declarers #{"clojure.core/declare" "cljs.core/declare"})

(defn- string-at [code k] (when (= :string (:tag (get code k))) (get code k)))

(defn- doc-at
  "The docstring among `code`, the code children of a call to `ht`."
  [ht code]
  (cond
    (= "def" ht) (when (= 4 (count code)) (string-at code 2))
    (doc-definers ht) (when (>= (count code) 4) (string-at code 2))
    (protocol-definers ht) (string-at code 2)))

(def ^:private core-definers
  (set (for [c ["clojure.core" "cljs.core"]
             n ["defn" "defn-" "defmacro" "defmulti" "defonce" "defprotocol" "defrecord" "deftype"
                "definterface" "defstruct" "definline"]]
         (str c "/" n))))

(defn- definer?
  "`def`, the language's definers, or another macro named def-something:
  its second item is a name."
  [[ht macro?]]
  (let [[q nm] (str/split ht #"/" 2)]
    (or (= "def" ht)
        (core-definers ht)
        (and nm macro? (not (core-nses q)) (str/starts-with? nm "def")))))

(defn- names-at
  "The children of a call to `head` ([name macro?]), its code children
  `code`, at a name position."
  [head code]
  (cond
    (nil? head) nil
    (declarers (first head)) (rest code)
    (definer? head) (some-> (get code 1) syntax/strip-meta vector)))

;; ---------------------------------------------------------------------------
;; Walking a form: each symbol and string in its context

(defn- in-cores [names] (set (for [c core-nses n names] (str c "/" n))))

(def ^:private let-likes
  "Heads whose first vector binds by pairs, `[a 1 {:keys [b]} m]`."
  (in-cores ["let" "loop" "for" "doseq" "dotimes" "with-open" "when-let" "if-let" "when-some"
             "if-some" "when-first" "with-local-vars" "let*" "loop*"]))

(def ^:private fn-likes
  "Heads whose first vector binds whole: parameters, a record's fields."
  (into (in-cores ["fn" "fn*" "defn" "defn-" "defmacro" "definline" "bound-fn" "defrecord" "deftype"])
        ["clojure.test/are" "cljs.test/are"]))

(def ^:private named-fns
  "Those of `fn-likes` that may have a name of their own, for what is in them."
  (in-cores ["fn" "fn*"]))

(def ^:private impl-heads
  "Heads whose lists are methods, `(m [this x] …)`: their vector binds."
  (in-cores ["reify" "deftype" "defrecord" "extend-type" "extend-protocol" "proxy" "specify" "specify!"]))

(defn- key-names
  "The qualified symbols of `{:keys [a/b]}`, by its key `k` and value `v`."
  [k v]
  (when (and (= :keyword (:tag k)) (#{"keys" "syms"} (:name k)) (= :vector (:tag v)))
    (filter #(and (= :symbol (:tag %)) (:ns %)) (:children v))))

(defn- pattern-names
  "The names binding form `x` binds: a symbol, or destructuring (vectors, maps, hints
  aside). `{:keys [a/b]}` binds b, and a/b is there too: it is a key, and names no var."
  [x]
  (cond
    (bare? x) #{(:name x)}
    ;; ^long x binds x, not long
    (#{:meta :meta*} (:tag x)) (pattern-names (last (:children x)))
    (= :vector (:tag x)) (into #{} (mapcat pattern-names) (:children x))
    ;; {:keys [a] :as m :or {a 1} b :b}: names, not the defaults
    (#{:map :namespaced-map} (:tag x))
    (into #{} (mapcat (fn [[k v]]
                        (cond
                          (not= :keyword (:tag k)) (pattern-names k)
                          (#{"keys" "strs" "syms" "as"} (:name k))
                          (into (pattern-names v) (mapcat (juxt :name :value)) (key-names k v)))))
          (partition 2 (code-of (if (= :map (:tag x)) x (last (:children x))))))
    :else #{}))

(defn- pair-names
  "The names that vector `v` of a let or its kin binds, those of a `:let` in it too."
  [v]
  (into #{} (mapcat (fn [[b x]]
                      (cond (not= :keyword (:tag b)) (pattern-names b)
                            (and (= ":let" (:value b)) (= :vector (:tag x))) (pair-names x))))
        (partition 2 (code-of v))))

(defn- binds
  "Names a call binds over itself, as far as text tells: `head` is what its
  head names ([name macro?]), `code` its code children, `impl?` whether it is
  a method of a type. The bindings of let and its kin, the parameters of fn
  and its kin, and a fn's own name, those of an arity `([x] …)` and of a method,
  a catch's name, as->'s name. What of the call is outside them, `outside` and
  `in-turn?` say."
  [head code impl?]
  (let [ht (first head)
        v (first (filter #(= :vector (:tag %)) code))]
    (cond
      (= :vector (:tag (first code))) (pattern-names (first code))
      (and impl? (= :vector (:tag (second code)))) (pattern-names (second code))
      (nil? ht) #{}
      (let-likes ht) (if v (pair-names v) #{})
      ;; (defmethod m [dispatch value] [params] …)
      (#{"clojure.core/defmethod" "cljs.core/defmethod"} ht)
      (let [p (get code 3)] (if (= :vector (:tag p)) (pattern-names p) #{}))
      (fn-likes ht) (cond-> (pattern-names v)
                      (and (named-fns ht) (bare? (get code 1))) (conj (:name (get code 1))))
      (#{"clojure.core/letfn" "cljs.core/letfn"} ht)
      (into #{} (comp (filter #(= :list (:tag %))) (mapcat #(pattern-names (first (code-of %))))) (some-> v code-of))
      (#{"clojure.core/as->" "cljs.core/as->"} ht) (pattern-names (get code 2))
      (= "catch" ht) (pattern-names (get code 2))
      :else #{})))

(defn- outside
  "Those of `code`, a call's code children, that what it binds is not bound in: what
  as-> starts with, and what if-let does else."
  [[ht] code]
  (cond (#{"clojure.core/as->" "cljs.core/as->"} ht) (take 1 (drop 1 code))
        ((in-cores ["if-let" "if-some"]) ht) (drop 3 code)))

(defn- in-turn?
  "Whether `v` is the vector of a let or its kin, a call to `head` with `code`, each of
  whose names is bound for what comes after it only. with-local-vars binds its all at
  once; and where a conditional is among them, which are the pairs is not known."
  [[ht] code v]
  (and (let-likes ht)
       (not ((in-cores ["with-local-vars"]) ht))
       (identical? v (first (filter #(= :vector (:tag %)) code)))
       (not-any? #(= :reader-macro (:tag %)) (:children v))))

(defn- declared-elsewhere
  "`(declare x)` of a var another form defines refers to it."
  [cx nm]
  (when-let [v (var-at cx (:ns cx) nm)]
    (let [u (get-in cx [:g :units (:unit v)])
          [h] (some-> (:anchor u) (#(nth (:items u) %)) code-of)]
      (when-not (and u (some-> (:target-var h) (#(full-name cx {:var %})) declarers))
        {:kind :ref :target {:var (:id v)} :spelling :same-ns}))))

(defn- defined-idly
  "What name `nm` is where code that never runs defines it: a use of the var
  there is without it, else text. A graph read long ago has a var of such a
  name."
  [cx nm]
  (if-let [v (var-at cx (:ns cx) nm)]
    (if (contains? @(:idle cx) (:id v)) {:kind :name} {:kind :ref :target {:var (:id v)} :spelling :same-ns})
    {:kind :literal}))

(defn- same-ref?
  "Whether decision `d` is a reference to `var`, and to `targets` elsewhere."
  [cx d var targets]
  (and (= :ref (:kind d))
       (same-var? cx (:target d) {:var var})
       (= (set (keys (:targets d))) (set (keys targets)))
       (every? (fn [[p t]] (same-var? cx t {:var (get targets p)})) (:targets d))))

(defn- decide-one
  "`decide-symbol`, as one platform has it: that of `cx`."
  [cx ctx {:keys [ns name] :as n}]
  (cond
    (= :quote (:mode ctx)) (cond-> {:kind :literal} (:constant? ctx) (assoc :constant? true))
    (and (:key? ctx) (contains? (:bound ctx) (:value n))) {:kind :literal}
    ns (if-let [q (when-not (made? cx ns) (qualifier cx ns))]
         (let [{:keys [missing] :as r} (reference cx q name)]
           (if missing {:kind :missing :name missing} (assoc r :kind :ref)))
         {:kind :literal})
    (and (:idle? ctx) (contains? (:names ctx) n)) (defined-idly cx name)
    (contains? (:names ctx) n) (or (when (:declare? ctx) (declared-elsewhere cx name)) {:kind :name})
    (or (special-forms name) (contains? (:bound ctx) name) (contains? (:several cx) [:refer name])) {:kind :literal}
    :else (if-let [[sp t] (plain cx name)]
            {:kind :ref :target t :spelling sp}
            {:kind :literal})))

(defn- decide-symbol
  "What symbol `n` is, by its text, in context `ctx`: {:kind :ref :target
  :spelling}, {:kind :name}, {:kind :literal}, or {:kind :missing :name}. A
  bare symbol is what Clojure resolves it to in the namespace, unless it is
  bound around it (`(:bound ctx)`): a local. Where the platforms that read it,
  (:on ctx), have it be another var, `:targets` has those of all but the
  first; in a branch for another platform it is what Clojure has it be, as in
  the graph."
  [cx ctx n]
  (let [on (or (:on ctx) (:platforms cx))
        decided (for [p on :let [as (get-in cx [:by p])] :when as] [p (decide-one (merge cx as) ctx n)])
        core? #(= :core (:spelling (second %)))
        [[_ d :as one] & others] (or (seq (filter (comp #{:ref} :kind second) decided)) decided)
        others (remove #(or (let [t (:target (second %))] (if (and t (:target d)) (same-var? cx (:target d) t) (= t (:target d)))) (and (core? one) (core? %))) others)]
    (cond (empty? decided) {:kind :literal}
          (not= :ref (:kind d)) d
          ;; here it is a var, and there one that is missing
          :else (or (some (fn [[_ x]] (when (and (= :missing (:kind x)) (not (core? one)) (not= (:name x) (full-name cx (:target d)))) x)) decided)
                    (cond-> d (seq others) (assoc :targets (into {} (for [[p x] others] [p (:target x)]))))))))

(defn- annotate
  "`items` with each symbol and string annotated as `decide-symbol` and the
  positions say: ::decision on symbols, ::doc? on docstrings."
  [cx items]
  (let [cx (assoc cx :made (made-aliases :name items))
        decide (fn [ctx n] (decide-symbol cx ctx n))
        over (fn [ctx names] (update ctx :bound (fnil into #{}) names))
        ;; the pairs of a let: [its vector, the context after it]
        pairs (fn pairs [walk ctx v]
                (let [code (code-of v)
                      step (fn [[done ctx of] c]
                             (cond
                               (not-any? #(identical? c %) code) [(conj done (walk ctx c)) ctx of]
                               (nil? of) (let [names (if (= :keyword (:tag c)) #{} (pattern-names c))]
                                           [(conj done (walk (over ctx names) c)) ctx {:names names :let? (= ":let" (:value c))}])
                               (and (:let? of) (= :vector (:tag c))) (let [[c ctx] (pairs walk ctx c)] [(conj done c) ctx nil])
                               :else [(conj done (walk ctx c)) (over ctx (:names of)) nil]))
                      [done ctx] (reduce step [[] ctx nil] (:children v))]
                  [(assoc v :children done) ctx]))
        walk (fn walk [ctx n]
               (cond
                 (tag-of n) n
                 (= :symbol (:tag n)) (assoc n ::decision (decide ctx n))
                 (and (= :string (:tag n)) (:doc? ctx)) (assoc n ::doc? true)
                 ;; #?(:clj a :cljs b): each branch on its platform
                 (and (= :reader-macro (:tag n)) (#{"?" "?@"} (:value (first (:children n))))
                      (= :list (:tag (second (:children n)))))
                 (let [[t l] (:children n)
                       base (dissoc ctx :doc? :names :sig? :impl? :key? :threaded?)
                       standing (branches/standing (or (:on ctx) (:platforms cx)) (:children l))]
                   (assoc n :children [t (assoc l :children (mapv #(walk (assoc base :on %1) %2) standing (:children l)))]))
                 (:children n)
                 (let [base (dissoc ctx :doc? :names :sig? :impl? :key? :threaded?)
                       kids (:children n)
                       mode (case (:tag n)
                              (:quote :uneval) :quote
                              :syntax-quote (if (= :quote (:mode base)) :quote :sq)
                              (:unquote :unquote-splicing) (if (= :sq (:mode base)) nil (:mode base))
                              (:mode base))
                       base (assoc base :mode mode)
                       call? (and (#{:list :fn} (:tag n)) (not= :quote mode))
                       code (when call? (code-of n))
                       head (when call? (head-target cx #(decide base %) (first code)))
                       around base
                       base (cond-> base call? (over (binds head code (:impl? ctx)))
                                    (#{"clojure.core/comment" "cljs.core/comment"} (first head)) (assoc :idle? true))]
                   (if (and call? (nil? mode))
                     (let [ht (first head)
                           impl? (impl-heads ht)
                           sig-doc (when (and (:sig? ctx) (>= (count code) 3))
                                     (let [l (peek code)] (when (= :string (:tag l)) l)))
                           doc (or sig-doc (when-not (:sig? ctx) (doc-at ht code)))
                           names (set (concat (when-not (:sig? ctx) (filter bare? (names-at head code)))
                                              (when (:sig? ctx) (filter bare? [(first code)]))))
                           proto? (protocol-definers ht)
                           tests (syntax/case-tests ht (:threaded? ctx) kids)
                           threads? (syntax/threaders ht)
                           apart (outside head code)
                           ;; a name inside metadata: ^:private x
                           in-meta (fn walk-meta [m]
                                     (if (#{:meta :meta*} (:tag m))
                                       (assoc m :children (vec (concat (map #(walk base %) (butlast (:children m)))
                                                                       [(walk-meta (last (:children m)))])))
                                       (walk (assoc base :names names) m)))]
                       (assoc n :children
                              (mapv (fn [c]
                                      (cond
                                        (in-turn? head code c) (first (pairs walk around c))
                                        (some #(identical? c %) apart) (walk around c)
                                        (identical? c doc) (walk (assoc base :doc? true) c)
                                        (some #(identical? c %) tests) (walk (assoc base :mode :quote :constant? true) c)
                                        (and threads? (= :list (:tag c))) (walk (assoc base :threaded? true) c)
                                        (and (#{:meta :meta*} (:tag c)) (some names (tree-seq :children :children c))) (in-meta c)
                                        (contains? names c) (walk (assoc base :names names :declare? (declarers ht)) c)
                                        (and proto? (= :list (:tag c))) (walk (assoc base :sig? true) c)
                                        (and impl? (= :list (:tag c))) (walk (assoc base :impl? true) c)
                                        :else (walk base c)))
                                    kids)))
                     (let [key? (when (= :map (:tag n)) (into #{} (mapcat (fn [[k v]] (key-names k v))) (partition 2 (code-of n))))]
                       (assoc n :children
                              (mapv (fn [c]
                                      (if (and (seq key?) (= :vector (:tag c)))
                                        (assoc c :children (mapv #(walk (cond-> base (key? %) (assoc :key? true)) %) (:children c)))
                                        (walk base c)))
                                    kids)))))
                 :else n))]
    (mapv #(walk {} %) items)))

;; ---------------------------------------------------------------------------
;; Links in docstrings and comments

(defn- target-node
  "An open reference node to `target`."
  [tag target spelling]
  (cond-> {:tag tag :role :reference :spelling spelling}
    (:var target) (assoc :target-var (:var target))
    (:name target) (assoc :ref-name (:name target))))


(def ^:private link-pattern #"\[\[([^\[\]\s]+)\]\]")

(defn- link
  "What the text of a [[link]] names, as the importer reads links: a var
  through an alias or a namespace's name, or bare as the namespace sees
  it; else a namespace by its name. Nil when it names nothing known: it
  stays text."
  [cx text]
  (let [i (str/index-of text "/")
        [q nm] (if (and i (pos? i) (< i (dec (count text)))) [(subs text 0 i) (subs text (inc i))] [nil text])
        found (fn [spelling t] (when t (target-node :link t spelling)))]
    (if q
      (if-let [a (get (:aliases cx) q)]
        (found :alias (known cx (ns-name-of cx a) nm))
        (found :qualified (known cx q nm)))
      (or (when-let [[sp t] (plain cx nm)]
            (when (or (:var t) (contains? @graph/default-externals (:name t))) (found sp t)))
          (when-let [id (first (ids-of cx text))]
            {:tag :link :role :reference :target-ns id :spelling :qualified})))))

(defn- segments [cx text]
  (let [m (re-matcher link-pattern text)
        out (loop [start 0 out []]
              (if (.find m)
                (recur (.end m) (cond-> out
                                  (< start (.start m)) (conj [:text (subs text start (.start m))])
                                  true (conj [:link (.group m 1)])))
                (cond-> out (< start (count text)) (conj [:text (subs text start)]))))]
    (reduce (fn [acc [kind s]]
              (if-let [l (and (= :link kind) (link cx s))]
                (conj acc l)
                (let [t (if (= :link kind) (str "[[" s "]]") s)]
                  (if (= :text (:tag (peek acc)))
                    (conj (pop acc) (update (peek acc) :value str t))
                    (conj acc {:tag :text :value t})))))
            []
            out)))

;; ---------------------------------------------------------------------------
;; Reading

(defn- name-node [cx nm]
  (if-let [v (var-at cx (:ns cx) nm)]
    {:tag :symbol :role :definition :target-var (:id v)}
    {:tag :symbol :role :definition :new nm}))

(defn- read-tagged [cx n]
  (let [[_ x] (:children n)
        t (tag-of n)]
    (when-not (= :symbol (:tag x)) (refuse (str "#" t " takes a symbol")))
    (case t
      "clj/sym" (dissoc x ::decision)
      "clj/def" (if (:ns x) (refuse (str "#clj/def takes a bare name: " (:value x))) (name-node cx (:name x)))
      "clj/ns" (let [nm (:value x)]
                 (if-let [[kind id] (when-not (:ns x) (qualifier cx nm))]
                   (if (= :library kind)
                     {:tag :symbol :role :reference :ns-name nm :spelling :qualified}
                     {:tag :symbol :role :reference :target-ns id :spelling (if (= :alias kind) :alias :qualified)})
                   (refuse (str "#clj/ns names a namespace: " nm)))))))

(defn- alias-ref
  "`::alias/k` and `#::alias{}`: the reader resolves them, through an alias."
  [cx {:keys [tag ns name auto-resolved?] :as n}]
  (if-let [t (and auto-resolved? ns (get (:aliases cx) ns))]
    (cond-> {:tag tag :role :reference :target-ns t :spelling :alias}
      (= :keyword tag) (assoc :name name))
    n))

(defn- internal
  "Annotated node `n` as an internal node: references and names as edges."
  [cx problems n]
  (let [d (::decision n)]
    (cond
      (tag-of n) (read-tagged cx n)
      d (case (:kind d)
          :ref (cond-> (target-node :symbol (:target d) (:spelling d))
                 (:targets d) (assoc :targets (update-vals (:targets d) (some-fn :var :name))))
          :name (name-node cx (:name n))
          :literal (dissoc n ::decision)
          :missing (do (vswap! problems update :missing (fnil conj []) (:name d)) n))
      (::doc? n) (let [v (:value n)] {:tag :doc :children (segments cx (subs v 1 (dec (count v))))})
      (#{:keyword :map-qualifier} (:tag n)) (alias-ref cx n)
      (= :comment (:tag n)) (let [segs (segments cx (:value n))]
                              (if (some #(= :link (:tag %)) segs)
                                (cond-> {:tag :comment :children segs} (:trailing? n) (assoc :trailing? true))
                                n))
      (:children n) (assoc n :children (mapv #(internal cx problems %) (:children n)))
      :else n)))

(defn- check [problems]
  (when-let [missing (seq (:missing @problems))]
    (refuse (str "No var " (str/join ", " (distinct missing))))))

(defn read-items
  "The internal nodes of `text`, Clojure source in qualified form (see the
  namespace's doc), read in namespace `ns-id` of graph `g`. A reference
  to a var the graph lacks names it, `:ref-name`; a definition of one,
  `:new`. Throws, as a refused write, on a reference to a project's var
  that is not there, or unreadable text."
  [g ns-id text]
  (let [cx (context g ns-id)
        cx (assoc cx :made-beside (delay (beside cx)))
        nodes (try (syntax/parse text)
                   (catch Exception e (refuse (str "Not readable as Clojure: " (ex-message e)))))
        problems (volatile! {})
        items (mapv #(internal cx problems %) (annotate cx nodes))]
    (check problems)
    items))

(defn read-unit
  "Text `text` as the parts of a unit in namespace `ns-id` of graph `g`:
  {:before :form :after}, open nodes (docs/clojure.md). The form is its first
  code item, the comments above it come before. Throws as `read-items` does,
  and when there is no form."
  [g ns-id text]
  (let [items (read-items g ns-id text)
        i (first (keep-indexed (fn [i n] (when (not= :comment (:tag n)) i)) items))]
    (when-not i (refuse "The code holds no form"))
    {:before (subvec items 0 i) :form (nth items i) :after (subvec items (inc i))}))

;; ---------------------------------------------------------------------------
;; Printing

(defn- tagged [t x] {:tag :reader-macro :children [{:tag :symbol :value t :ns "clj" :name (subs t 4)} x]})

(defn- sym [value] (let [i (str/index-of value "/")]
                     (if (and i (pos? i) (< i (dec (count value))))
                       {:tag :symbol :value value :ns (subs value 0 i) :name (subs value (inc i))}
                       {:tag :symbol :value value :name value})))


(defn- var-text [cx {:keys [target-var spelling]}]
  (let [v (get-in cx [:g :vars target-var])
        a (when (= :alias spelling) (twins/alias-of (:g cx) (:items cx) (:ns v)))]
    (str (or a (ns-name-of cx (:ns v))) "/" (:name v))))

(defn- link-text
  "A link as it was written: through an alias, qualified, or bare."
  [cx {:keys [target-var target-ns spelling] :as l}]
  (cond
    (nil? target-var) (ns-name-of cx target-ns)
    (#{:alias :qualified} spelling) (var-text cx l)
    :else (get-in cx [:g :vars target-var :name])))

(defn- segments-text [cx segs]
  (apply str (map #(if (= :link (:tag %)) (str "[[" (link-text cx %) "]]") (:value %)) segs)))

(defn- in-branches
  "Var `v`, and those of `targets` elsewhere, each as `(text var)` in a
  branch."
  [text v targets]
  (branches/node (for [[p v] (into [[:clj v]] (sort-by key targets))] [p [(assoc (sym (text v)) ::was :ref ::var v)]])))

(defn- plain-node
  "Internal node `n` as text would parse it, each reference spelled as it
  was written; what each symbol was is kept as ::was (:ref, :name,
  :literal), and a reference's var as ::var."
  [cx n]
  (let [{:keys [tag role children]} n]
    (cond
      (= :doc tag) {:tag :string :value (str "\"" (segments-text cx children) "\"")}
      (and (= :comment tag) children) (cond-> {:tag :comment :value (segments-text cx children)}
                                        (:trailing? n) (assoc :trailing? true))
      (and (= :reference role) (= :symbol tag))
      (if-let [v (:target-var n)]
        (let [text #(if (#{:alias :qualified} (:spelling n)) (var-text cx (assoc n :target-var %)) (get-in cx [:g :vars % :name]))]
          (if (every? #(= (text v) (text %)) (vals (:targets n)))
            (cond-> (assoc (sym (text v)) ::was :ref ::var v) (:targets n) (assoc ::targets (:targets n)))
            (in-branches text v (:targets n))))
        (tagged "clj/ns" (sym (ns-name-of cx (:target-ns n)))))
      (= :reference role) (let [a (twins/alias-of requires/sure-alias-of (:g cx) (:items cx) (:target-ns n))
                                prefix (if a (str "::" a) (str ":" (ns-name-of cx (:target-ns n))))]
                            (if (= :keyword tag)
                              (cond-> {:tag :keyword :value (str prefix "/" (:name n)) :name (:name n)
                                       :ns (or a (ns-name-of cx (:target-ns n)))}
                                a (assoc :auto-resolved? true))
                              (cond-> {:tag :map-qualifier :value prefix :ns (or a (ns-name-of cx (:target-ns n)))}
                                a (assoc :auto-resolved? true))))
      (= :definition role) (assoc (sym (get-in cx [:g :vars (:target-var n) :name])) ::was :name)
      (= :symbol tag) (assoc (select-keys n [:tag :value :ns :name]) ::was :literal)
      children (assoc (select-keys n [:tag :trailing?]) :children (mapv #(plain-node cx %) children))
      :else (select-keys n [:tag :value :ns :name :auto-resolved? :trailing?]))))

(defn- fix
  "Annotated plain node `n` with what would not read back as it was made
  so: a symbol tagged #clj/sym, a name #clj/def, a reference written bare
  that would not name its var there written qualified. Sets `changed` when
  it changed anything."
  [cx changed n]
  (let [d (::decision n)
        made (fn [x] (vreset! changed true) x)
        clean #(dissoc % ::decision ::was ::var ::targets)]
    (cond
      d (case (::was n)
          :literal (if (= :literal (:kind d)) (dissoc n ::decision) (made (tagged "clj/sym" (clean n))))
          :name (if (= :name (:kind d)) (dissoc n ::decision) (made (tagged "clj/def" (clean n))))
          :ref (cond
                 (same-ref? cx d (::var n) (::targets n)) (dissoc n ::decision)
                 ;; a test of a case, as graphs had it once: it is what is written
                 (:constant? d) (dissoc n ::decision)
                 (:ns n) (dissoc n ::decision)
                 (::targets n) (made (in-branches #(full-name cx {:var %}) (::var n) (::targets n)))
                 :else (made (assoc (sym (full-name cx {:var (::var n)})) ::was :ref ::var (::var n))))
          (dissoc n ::decision))
      (:children n) (assoc (dissoc n ::doc?) :children (mapv #(fix cx changed %) (:children n)))
      :else (dissoc n ::doc?))))

(defn- printable
  "Plain items fixed until they read back as they were: each fix only
  takes bare symbols away, so it ends."
  [cx items]
  (loop [items items]
    (let [changed (volatile! false)
          fixed (mapv #(fix cx changed %) (annotate cx items))]
      (if @changed (recur fixed) fixed))))

(defn- strip [n]
  (cond-> (dissoc n ::was ::var ::targets ::decision ::doc?)
    (:children n) (update :children #(mapv strip %))))

(defn- compact
  "Items printed compactly, each on its line, a trailing comment on the
  line of the item it follows."
  [items]
  (let [sb (StringBuilder.)]
    (doseq [[prev {:keys [tag trailing?] :as item}] (map vector (cons nil items) items)]
      (when prev (.append sb (if (and (= :comment tag) trailing?) " " "\n")))
      (.append sb (syntax/node->str item)))
    (str sb)))

(defn- laid-out
  "Plain items as text, compact where the layout fails."
  [items]
  (try (str/trimr (view/render-units [{:items items}] nil view/default-options))
       (catch Exception _ (compact items))))

(defn- unit-items
  "The items of unit `u` of graph `g`, plain."
  [g u]
  (let [cx (context g (get-in g [:files (:file u) :ns]))]
    (mapv strip (printable cx (mapv #(plain-node cx %) (:items u))))))

(defn unit-text
  "Unit `u` of graph `g` as text, read back by `read-unit`, laid out (compact
  where the layout fails)."
  [g u]
  (laid-out (unit-items g u)))

;; ---------------------------------------------------------------------------
;; What a rewrite leaves out

(defn- attached
  "What stands around the form of unit `u` in graph `g`, in order:
  [[kind text]], the kind :before or :after for comments there, those in a
  row being one, and :form for a form."
  [g {:keys [anchor] :as u}]
  (->> (map-indexed vector (unit-items g u))
       (remove (fn [[i _]] (= i anchor)))
       (map (fn [[i {:keys [tag] :as x}]] [(cond (not= :comment tag) :form (< i anchor) :before :else :after) x]))
       (partition-by (fn [[kind x]] (if (= :form kind) x kind)))
       (mapcat (fn [xs] (if (= :form (ffirst xs)) (map (fn [[k x]] [k (laid-out [x])]) xs) [[(ffirst xs) (laid-out (map second xs))]])))
       vec))

(defn- fewer
  "The texts of `was` ([[kind text]]) that `now` is without, of the kinds it
  has fewer of. One whose place another took was rewritten, not left out."
  {:examples {[[[:before ";; a"]] []] [";; a"]
              [[[:before ";; a"]] [[:before ";; b"]]] []
              [[[:before ";; a"]] [[:after ";; a"]]] []
              [[[:before ";; a"] [:form "(t 1)"] [:form "(t 2)"]] [[:before ";; a"] [:form "(t 2)"]]] ["(t 1)"]
              [[[:form "(t 1)"] [:form "(t 2)"]] [[:form "(t 3)"]]] ["(t 1)" "(t 2)"]
              [[[:form "(t 1)"]] [[:form "(t 2)"] [:form "(t 3)"]]] []
              [[] [[:form "(t 1)"]]] []}}
  [was now]
  (let [left (update-vals (group-by first was) count), have (update-vals (group-by first now) count)
        there (set (map second now))]
    (vec (for [[kind text] was :when (and (< (have kind 0) (left kind)) (not (there text)))] text))))

(defn left-out
  "The comments and forms attached to unit `id` in graph `g` that it is
  without in `g2`, as text; nil when there are none, or it is not in both."
  [g g2 id]
  (let [[u u2] (map #(get-in % [:units id]) [g g2])]
    (when (and (:anchor u) (:anchor u2) (next (:items u)))
      (not-empty (fewer (attached g u) (attached g2 u2))))))

;; ---------------------------------------------------------------------------
;; What text would say, against what the graph says

(defn- alongside
  "Internal items with what their text says of each symbol: `(f node plain
  decision)` in place of each symbol the graph and the text both have."
  [cx items f]
  (let [go (fn go [n p]
             (cond
               (::decision p) (if (= :symbol (:tag n)) (f n p (::decision p)) n)
               (and (:children n) (= (count (:children n)) (count (:children p))))
               (assoc n :children (mapv go (:children n) (:children p)))
               :else n))]
    (mapv go items (annotate cx (mapv #(plain-node cx %) items)))))

(defn unknown
  "The symbols of unit `u` that are no reference in graph `g`, and would be
  read as one: [{:symbol text :var full-name}]. None in an ns form."
  [g u]
  (let [cx (context g (get-in g [:files (:file u) :ns]))
        acc (volatile! [])]
    (alongside cx (when (not= :ns (:kind u)) (:items u))
               (fn [n p d]
                 (when (and (= :literal (::was p)) (#{:ref :missing} (:kind d)))
                   (vswap! acc conj {:symbol (:value n) :var (if (= :ref (:kind d)) (full-name cx (:target d)) (:name d))}))
                 n))
    @acc))

(defn settled
  "Unit `u` with each reference written bare that would name something else in
  its namespace, a local or another var, written in full."
  [g u]
  (if (= :ns (:kind u))
    u
    (let [cx (context g (get-in g [:files (:file u) :ns]))]
      (update u :items
              (fn [items]
                (alongside cx items
                           (fn [n p d]
                             (if (and (= :ref (::was p)) (nil? (:ns p))
                                      (not (same-ref? cx d (::var p) (::targets p))))
                               (assoc n :spelling :qualified)
                               n))))))))
