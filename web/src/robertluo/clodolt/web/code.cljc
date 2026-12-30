(ns robertluo.clodolt.web.code
  "A change's code as the web client reads it: an index of its namespaces,
  vars and files, and how each node prints (its token), from the names the
  index holds. Nodes are the API's (docs/api.md, Nodes); a reference names
  its var by id, so printing it needs the var's name and how the namespace
  it is in spells it."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; The index

(defn index
  "The index of a change's `namespaces`, `vars` and `files` (entities as
  the API answers them), and of `units`, the definitions, methods and
  extensions it holds when it has them."
  [{:keys [namespaces vars files]}]
  (let [ns-by-id (into {} (map (juxt :ns/id identity)) namespaces)]
    {:namespaces (vec (sort-by :ns/name namespaces))
     :ns-by-id ns-by-id
     :ns-by-name (into {} (map (juxt :ns/name identity)) namespaces)
     :var-by-id (into {} (map (juxt :var/id identity)) vars)
     :vars-by-ns (group-by :var/ns vars)
     :var-by-definition (reduce (fn [m {:var/keys [definition] :as v}]
                                  (if (and definition (not (contains? m definition))) (assoc m definition v) m))
                                {} vars)
     :files (vec (sort-by :file/path files))
     :file-by-path (into {} (map (juxt :file/path identity)) files)}))

(defn with-vars
  "Index `ix` knowing vars `vs` besides its own, those it holds winning:
  to print code of another change (the other side of a diff)."
  [ix vs]
  (update ix :var-by-id #(merge (into {} (map (juxt :var/id identity)) vs) %)))

(defn project-namespaces
  "The namespaces of the project (not a library's), by name."
  [ix]
  (remove :ns/external? (:namespaces ix)))

(defn ns-of-var [ix v] (get-in ix [:ns-by-id (:var/ns v)]))

(defn qualified-name
  "\"ns/name\" of var `v`."
  [ix v]
  (str (:ns/name (ns-of-var ix v)) "/" (:var/name v)))

(defn aliased
  "The namespace that alias `a` is of in namespace `ns`: nil when it is of none, or
  of another on another platform."
  [ns a]
  (let [targets (distinct (keep (fn [{:require/keys [as as-alias] :as r}] (when (= a (or as as-alias)) (:require/ns r))) (:ns/requires ns)))]
    (when-not (next targets) (first targets))))

(defn alias-of
  "How namespace `ns` (the one code is in) names namespace `target-id`:
  its alias, or nil. On another platform it may be another's. The alias of another
  namespace of its name, as a/b.cljs beside its macros in a/b.clj, is its too."
  [ix ns target-id]
  (let [nm #(get-in ix [:ns-by-id % :ns/name])
        its (or (seq (filter #(= target-id (:require/ns %)) (:ns/requires ns)))
                (filter #(and (nm target-id) (= (nm target-id) (nm (:require/ns %)))) (:ns/requires ns)))]
    (some (fn [{:require/keys [as as-alias]}] (or as as-alias))
          ;; one that holds everywhere first
          (concat (remove :require/on its) (filter :require/on its)))))

;; ---------------------------------------------------------------------------
;; Tokens

(def ^:private prefixes
  {:quote "'" :syntax-quote "`" :unquote "~" :unquote-splicing "~@" :var "#'" :deref "@"
   :eval "#=" :discard "#_"})

(def ^:private brackets
  {:list ["(" ")"] :vector ["[" "]"] :set ["#{" "}"] :map ["{" "}"] :fn ["#(" ")"]})

(defn prefix-of [kind] (prefixes kind))

(defn- ref-text
  "A reference to var `var-id`, spelled `spelling`, in namespace `ns`; where it says
  something else on another platform, as a conditional."
  [ix ns {:ref/keys [var targets spelling name]}]
  (let [text (fn [var]
               (if-let [v (get-in ix [:var-by-id var])]
                 (case spelling
                   :alias (if-let [a (alias-of ix ns (:var/ns v))] (str a "/" (:var/name v)) (qualified-name ix v))
                   :qualified (qualified-name ix v)
                   (:var/name v))
                 (or (some-> name (str/replace #"^clojure\.core/" "")) "?")))
        one (text var), others (update-vals targets text)]
    (if (every? #{one} (vals others))
      one
      (str "#?(:clj " one (str/join (map (fn [[p t]] (str " " p " " t)) (sort others))) ")"))))

(defn- ns-ref-text [ix ns {:ref/keys [spelling] :as n}]
  (let [target (:ref/ns n)]
    (or (when (= :alias spelling) (alias-of ix ns target))
        (get-in ix [:ns-by-id target :ns/name])
        (:ref/ns-name n)
        "?")))

(defn- keyword-text [ix ns {:keyword/keys [name auto? ns-ref] :as k}]
  (let [kns (:keyword/ns k)]
    (cond
      ns-ref (str "::" (or (when-let [a (alias-of ix ns ns-ref)] (when (aliased ns a) a)) (get-in ix [:ns-by-id ns-ref :ns/name]) kns) "/" name)
      auto? (str "::" (when kns (str kns "/")) name)
      :else (str ":" (when kns (str kns "/")) name))))

(defn- name-text [ix {:name/keys [var new] :as n}]
  (or new
      (some-> (:name/ns n) (#(get-in ix [:ns-by-id % :ns/name])))
      (get-in ix [:var-by-id var :var/name])
      "?"))

(defn- segments-text
  "Segments as written (their text escapes and all), links as [[name]]."
  [ix ns segments]
  (str/join (for [{:doc/keys [text link]} segments]
              (if link
                (str "[[" (if (= :ref (:node/kind link)) (ref-text ix ns link) (ns-ref-text ix ns link)) "]]")
                text))))

(defn doc-text
  "A docstring as written."
  [ix ns {:doc/keys [segments]}]
  (str "\"" (segments-text ix ns segments) "\""))

(defn token
  "How leaf `node` prints, in namespace `ns` (an entity) of index `ix`;
  nil for a node that holds others."
  [ix ns node]
  (case (:node/kind node)
    :symbol (str (some-> (:symbol/ns node) (str "/")) (:symbol/name node))
    :keyword (keyword-text ix ns node)
    (:string :number :char :regex) (:literal/text node)
    :boolean (str (:boolean/value node))
    :nil "nil"
    :ref (ref-text ix ns node)
    :ns-ref (ns-ref-text ix ns node)
    :name (name-text ix node)
    :doc (doc-text ix ns node)
    :comment (or (:comment/text node) (segments-text ix ns (:comment/segments node)))
    nil))

(defn opening
  "What a node holding others prints before them, and after them."
  [node]
  (let [kind (:node/kind node)]
    (cond
      (brackets kind) (brackets kind)
      (= :namespaced-map kind)
      (let [{:map/keys [ns auto?] :as q} (:map/qualifier node)]
        [(cond auto? (str "#::" ns "{")
               (:map/ns-ref q) (str "#::" (or ns "") "{")
               :else (str "#:" ns "{"))
         "}"])
      (= :reader-conditional kind) [(if (:conditional/splicing? node) "#?@(" "#?(") ")"]
      :else nil)))

(defn children
  "The paths, relative to `node`, of the nodes it holds, in order."
  [node]
  (case (:node/kind node)
    (:list :vector :set :map :fn :namespaced-map :reader-conditional)
    (vec (for [i (range (count (:node/items node)))] [:node/items i]))
    (:quote :syntax-quote :unquote :unquote-splicing :var :deref :eval :discard :tagged)
    [[:node/form]]
    :meta [[:meta/value] [:node/form]]
    []))

(defn flat-text
  "`node` printed on one line (comments end it), for search and tests."
  [ix ns node]
  (or (token ix ns node)
      (case (:node/kind node)
        :meta (str (if (:meta/old-style? node) "#^" "^") (flat-text ix ns (:meta/value node)) " " (flat-text ix ns (:node/form node)))
        :tagged (str "#" (:tagged/tag node) " " (flat-text ix ns (:node/form node)))
        (if-let [p (prefixes (:node/kind node))]
          (str p (flat-text ix ns (:node/form node)))
          (if-let [[o c] (opening node)]
            (str o (str/join " " (map #(flat-text ix ns %) (:node/items node))) c)
            (str "#<" (some-> (:node/kind node) name) ">"))))))

;; ---------------------------------------------------------------------------
;; The ns form, for display

(defn- sym [s] {:node/kind :symbol :symbol/name s})
(defn- kw [s] {:node/kind :keyword :keyword/name s})

(defn- on-branch
  "`node` of a require as it stands in a conditional: alone in one of its own, as
  each says for itself where it holds."
  [{:require/keys [on unless]} node]
  (cond (not on) node
        (seq unless) {:node/kind :reader-conditional :conditional/splicing? true
                      :node/items (-> (into [] (mapcat (fn [k] [(kw (subs (str k) 1)) {:node/kind :vector :node/items []}])) unless)
                                      (conj (kw (subs (str on) 1)) {:node/kind :vector :node/items [node]}))}
        :else {:node/kind :reader-conditional :node/items [(kw (subs (str on) 1)) node]}))

(defn- require-node [{:require/keys [as as-alias refer refer-names refer-all? options form] :as r}]
  (or form
      {:node/kind :vector
       :node/items (cond-> [{:node/kind :ns-ref :ref/ns (:require/ns r) :ref/ns-name (:require/name r) :ref/spelling :qualified}]
                     as (into [(kw "as") (sym as)])
                     as-alias (into [(kw "as-alias") (sym as-alias)])
                     refer-all? (into [(kw "refer") (kw "all")])
                     (or (seq refer) (seq refer-names))
                     (into [(kw "refer")
                            {:node/kind :vector
                             :node/items (into (mapv (fn [v] {:node/kind :ref :ref/var v :ref/spelling :refer}) refer)
                                               (map sym refer-names))}])
                     (seq options) (into options))}))

(defn ns-form
  "Namespace `ns` (an entity) as its `ns` form, a node, for display."
  [ns]
  (let [{:ns/keys [meta more-meta doc requires clauses requires-at]} ns
        name-node {:node/kind :name :name/ns (:ns/id ns)}
        clause (fn [k rs] (when (seq rs) [{:node/kind :list :node/items (into [(kw k)] (map (fn [r] (on-branch r (require-node r))) rs))}]))
        reqs (concat (clause "require" (remove :require/macros? requires)) (clause "require-macros" (filter :require/macros? requires)))
        at (min (or requires-at 0) (count clauses))
        body (cond-> (vec (take at clauses))
               :always (into reqs)
               :always (into (drop at clauses)))]
    {:node/kind :list
     :node/items (cond-> [(sym "ns") (reduce (fn [named m] {:node/kind :meta :meta/value m :node/form named}) name-node (reverse (cond->> more-meta meta (cons meta))))]
                   doc (conj doc)
                   :always (into body))}))

;; ---------------------------------------------------------------------------
;; Units

(def unit-kinds
  "The collections holding a file's units, and each one's prefix."
  {:definitions "definition" :methods "method" :extensions "extension"})

(defn unit-attr [coll attr] (keyword (unit-kinds coll) attr))

(defn unit-key
  "[collection id] of unit entity `u` of collection `coll`."
  [coll u]
  [coll (get u (unit-attr coll "id"))])

(defn unit-parts
  "The top-level paths of unit `u` (an entity of collection `coll`):
  before, the form, after."
  [coll u]
  (let [a #(unit-attr coll %)]
    (vec (concat (for [i (range (count (get u (a "before"))))] [(a "before") i])
                 (when (get u (a "form")) [[(a "form")]])
                 (for [i (range (count (get u (a "after"))))] [(a "after") i])))))

(defn unit-label
  "A unit's name, for lists and headings: the var it defines (a method:
  its multimethod and dispatch value)."
  [ix coll u]
  (case coll
    :definitions (let [v (get-in ix [:var-by-id (first (:definition/vars u))])]
                   (or (:var/name v) "(definition)"))
    :methods (let [v (get-in ix [:var-by-id (:method/multi u)])
                   dispatch (get-in u [:method/form :node/items 2])]
               (str (or (:var/name v) "defmethod") (when dispatch (str " " (flat-text ix nil dispatch)))))
    :extensions (let [v (get-in ix [:var-by-id (:extension/protocol u)])]
                  (str "extend " (or (:var/name v) "")))
    "?"))
