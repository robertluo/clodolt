(ns robertluo.clodolt.web.edit
  "Structural editing (docs/web.md, Structural editing), pure: commands on
  a unit (a definition, method or extension entity), at a selection, a
  path into it as `web.layout` gives them (`[:definition/form :node/items
  2]`). A command answers [unit path], the unit edited and the selection
  after it, or nil when it does not apply there. Nothing is text: a typed
  token becomes one node (`read-token`), a reference by its var's id."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.code :as code]))

;; ---------------------------------------------------------------------------
;; Where things are

(defn- unit-prefix [path] (namespace (first path)))

(defn top-level?
  "Whether `path` is a part of the unit itself: its form, or one of the
  forms before or after it."
  [path]
  (or (= 1 (count path))
      (and (= 2 (count path)) (int? (second path)))))

(defn- parts [unit path]
  (let [p (unit-prefix path) k #(keyword p %)]
    (vec (concat (for [i (range (count (get unit (k "before"))))] [(k "before") i])
                 (when (get unit (k "form")) [[(k "form")]])
                 (for [i (range (count (get unit (k "after"))))] [(k "after") i])))))

(defn parent
  "The path of the node holding the one at `path`; nil at the top."
  [path]
  (cond
    (top-level? path) nil
    (int? (peek path)) (subvec path 0 (- (count path) 2))
    :else (pop path)))

(defn- siblings
  "The paths of the node at `path` and those beside it, in order."
  [unit path]
  (if (top-level? path)
    (parts unit path)
    (let [pp (parent path)]
      (mapv #(into pp %) (code/children (get-in unit pp))))))

(defn- index-of [xs x] (or (first (keep-indexed (fn [i y] (when (= x y) i)) xs)) -1))

(defn- step [unit path d]
  (let [ss (siblings unit path)
        i (index-of ss path)
        j (+ i d)]
    (when (and (<= 0 i) (< -1 j (count ss))) (ss j))))

(defn next-node [unit path] (step unit path 1))
(defn prev-node [unit path] (step unit path -1))

(defn first-child [unit path]
  (when-let [c (first (code/children (get-in unit path)))] (into path c)))

(defn- in-vector?
  "Whether the node at `path` is in a vector it can leave or have
  neighbours in: an item of a collection, or a form before or after."
  [path]
  (int? (peek path)))

(defn- vector-insert [v i x] (vec (concat (subvec v 0 i) [x] (subvec v i))))
(defn- vector-remove [v i] (vec (concat (subvec v 0 i) (subvec v (inc i)))))

;; ---------------------------------------------------------------------------
;; Commands

(defn replace-node
  "Puts `node` at `path`."
  [unit path node]
  [(assoc-in unit path node) path])

(defn- prefix-key [path k] (keyword (unit-prefix path) k))

(defn insert
  "Puts `node` after the one at `path` (`before?`: before it). After a
  unit's form is the first form after it; before it, the last before it."
  [unit path node before?]
  (cond
    (in-vector? path)
    (let [v (pop path) i (peek path) at (if before? i (inc i))]
      [(update-in unit v vector-insert at node) (conj v at)])

    (= 1 (count path))
    (let [k (prefix-key path (if before? "before" "after"))
          v (vec (get unit k []))
          at (if before? (count v) 0)]
      [(assoc unit k (vector-insert v at node)) [k at]])

    :else nil))

(defn delete
  "Removes the node at `path`. A node that is the only one its holder can
  hold (a quoted form) goes with its holder. A unit's form stays: a unit
  is deleted whole."
  [unit path]
  (cond
    (in-vector? path)
    (let [v (pop path) i (peek path)
          unit (update-in unit v vector-remove i)
          n (count (get-in unit v))]
      [unit (cond (< i n) path
                  (pos? n) (conj v (dec n))
                  (top-level? path) (first (parts unit path))
                  :else (parent path))])

    (top-level? path) nil
    :else (delete unit (parent path))))

(defn wrap
  "Puts the node at `path` in a new collection of `kind` (`:list`, `:vector`,
  `:map`, `:set`, `:fn`)."
  [unit path kind]
  [(update-in unit path (fn [n] {:node/kind kind :node/items [n]})) path])

(defn raise
  "Puts the node at `path` in the place of the one holding it."
  [unit path]
  (when-let [pp (parent path)]
    [(assoc-in unit pp (get-in unit path)) pp]))

(defn splice
  "Puts the items of the collection at `path` in its place."
  [unit path]
  (let [n (get-in unit path)]
    (when (and (in-vector? path) (contains? n :node/items) (seq (:node/items n)))
      (let [v (pop path) i (peek path)]
        [(update-in unit v (fn [xs] (vec (concat (subvec xs 0 i) (:node/items n) (subvec xs (inc i)))))) path]))))

(defn slurp-forward
  "Takes the node after the collection at `path` into it, last."
  [unit path]
  (let [n (get-in unit path)]
    (when (and (contains? n :node/items) (in-vector? path) (not (top-level? path)))
      (let [v (pop path) i (peek path) xs (get-in unit v)]
        (when (< (inc i) (count xs))
          [(assoc-in unit v (-> xs
                                (assoc i (update n :node/items conj (xs (inc i))))
                                (vector-remove (inc i))))
           path])))))

(defn barf-forward
  "Puts the last item of the collection at `path` after it."
  [unit path]
  (let [n (get-in unit path)]
    (when (and (seq (:node/items n)) (in-vector? path) (not (top-level? path)))
      (let [v (pop path) i (peek path) xs (get-in unit v)]
        [(assoc-in unit v (-> xs
                              (assoc i (update n :node/items pop))
                              (vector-insert (inc i) (peek (:node/items n)))))
         path]))))

(defn transpose
  "Swaps the node at `path` with the one after it."
  [unit path]
  (when (in-vector? path)
    (let [v (pop path) i (peek path) xs (get-in unit v)]
      (when (< (inc i) (count xs))
        [(assoc-in unit v (assoc xs i (xs (inc i)) (inc i) (xs i))) (conj v (inc i))]))))

(defn toggle-discard
  "Comments the node at `path` out (`#_`), or back in."
  [unit path]
  (let [n (get-in unit path)]
    (when-not (top-level? path)
      [(assoc-in unit path (if (= :discard (:node/kind n)) (:node/form n) {:node/kind :discard :node/form n})) path])))

(defn move-unit
  "File order `order` (ids) with unit `id` moved `d` places (-1 up, 1 down)."
  [order id d]
  (let [order (vec order) i (index-of order id) j (+ i d)]
    (when (and (<= 0 i) (< -1 j (count order)))
      (assoc order i (order j) j (order i)))))

(defn new-definition
  "The form of a new definition, `(head name)` with a body to fill:
  `defn` takes params."
  [head name]
  {:node/kind :list
   :node/items (cond-> [{:node/kind :ref :ref/name (str "clojure.core/" head)} {:node/kind :name :name/new name}]
                 (#{"defn" "defn-" "defmacro"} head) (conj {:node/kind :vector :node/items []})
                 (#{"def" "defonce"} head) (conj {:node/kind :nil}))})

;; ---------------------------------------------------------------------------
;; Tokens

(def special-forms
  #{"def" "if" "do" "let*" "quote" "var" "fn*" "loop*" "recur" "throw" "try" "catch" "finally"
    "monitor-enter" "monitor-exit" "new" "set!" "." "letfn*" "case*" "reify*" "deftype*" "import*" "&"})

(defn- literal [kind text] {:node/kind kind :literal/text text})

(defn- string-text
  "`t` as a string literal: closed when it is not."
  [t]
  (if (and (> (count t) 1) (str/ends-with? t "\"") (not (str/ends-with? t "\\\""))) t (str t "\"")))

(defn- keyword-node [ns t]
  (let [auto? (str/starts-with? t "::")
        body (subs t (if auto? 2 1))
        [kns kname] (if-let [i (str/index-of body "/")] [(subs body 0 i) (subs body (inc i))] [nil body])]
    (cond
      (and auto? kns)
      (if-let [target (code/aliased ns kns)]
        {:node/kind :keyword :keyword/name kname :keyword/ns-ref target :keyword/auto? true :keyword/ns kns}
        {:node/kind :keyword :keyword/name kname :keyword/auto? true :keyword/ns kns})
      auto? {:node/kind :keyword :keyword/name kname :keyword/auto? true}
      kns {:node/kind :keyword :keyword/ns kns :keyword/name kname}
      :else {:node/kind :keyword :keyword/name kname})))

(defn- var-candidates
  "References symbol text `t` may be, in namespace `ns`: vars of the
  change, best first, as candidates."
  [ix ns t]
  (let [[sns sname] (if-let [i (when (> (count t) 1) (str/index-of t "/" 1))] [(subs t 0 i) (subs t (inc i))] [nil t])
        ref (fn [v why] {:node {:node/kind :ref :ref/var (:var/id v)} :label t :hint why})
        named (fn [ns-id] (some #(when (= sname (:var/name %)) %) (get-in ix [:vars-by-ns ns-id])))]
    (if sns
      (let [target (or (code/aliased ns sns)
                       (get-in ix [:ns-by-name sns :ns/id]))
            target-ns (get-in ix [:ns-by-id target])
            ;; or of another namespace of that name, as macros are of a/b.clj beside a/b.cljs
            found (when target (some named (cons target (keep #(when (= (:ns/name target-ns) (:ns/name %)) (:ns/id %)) (:namespaces ix)))))]
        (cond
          (nil? target) []
          found [(ref found (str "var of " (:ns/name target-ns)))]
          (:ns/external? target-ns) [{:node {:node/kind :ref :ref/name (str (:ns/name target-ns) "/" sname)}
                                      :label t :hint (str "var of " (:ns/name target-ns) ", added")}]
          :else []))
      (let [own (named (:ns/id ns))
            referred (some (fn [r] (some #(when (= sname (get-in ix [:var-by-id % :var/name])) (get-in ix [:var-by-id %]))
                                         (:require/refer r)))
                           (:ns/requires ns))
            core-ns (get-in ix [:ns-by-name "clojure.core" :ns/id])
            core (when core-ns (named core-ns))
            others (for [v (vals (:var-by-id ix))
                         :when (and (= sname (:var/name v)) (not (contains? (set (remove nil? [own referred core])) v)) (not (:var/external? v)))]
                     (ref v (str "var of " (:ns/name (code/ns-of-var ix v)) ", required")))]
        (concat (when own [(ref own "var of this namespace")])
                (when referred [(ref referred (str "referred from " (:ns/name (code/ns-of-var ix referred))))])
                (if core
                  [(ref core "clojure.core")]
                  (when-not (or own referred (special-forms t))
                    [{:node {:node/kind :ref :ref/name (str "clojure.core/" sname)} :label t :hint "clojure.core, if it is there"}]))
                others)))))

(defn read-token
  "What text `t`, typed as one token in namespace `ns` (an entity) of
  index `ix`, may be: candidates {:node :label :hint}, the likeliest first.
  A symbol may be a var (a reference) or a local, a special form, data (a
  symbol): both are offered. Empty for text that is no token."
  [ix ns t]
  (let [t (str/trim (or t ""))]
    (cond
      (str/blank? t) []
      (str/starts-with? t "\"") [{:node (literal :string (string-text t)) :label (string-text t) :hint "string"}]
      (str/starts-with? t "#\"") [{:node (literal :regex (str "#" (string-text (subs t 1)))) :label t :hint "regex"}]
      (str/starts-with? t "\\") [{:node (literal :char t) :label t :hint "character"}]
      (re-matches #"[+-]?\d[\w./+-]*" t) [{:node (literal :number t) :label t :hint "number"}]
      (#{"true" "false"} t) [{:node {:node/kind :boolean :boolean/value (= "true" t)} :label t :hint "boolean"}]
      (= "nil" t) [{:node {:node/kind :nil} :label t :hint "nil"}]
      (re-matches #"::?[^\s()\[\]{}\"]+" t) [{:node (keyword-node ns t) :label t :hint "keyword"}]
      (re-find #"[\s()\[\]{}\"]" t) []
      :else
      (let [sym (let [i (when (> (count t) 1) (str/index-of t "/" 1))]
                  {:node (cond-> {:node/kind :symbol :symbol/name (if i (subs t (inc i)) t)}
                           i (assoc :symbol/ns (subs t 0 i)))
                   :label t
                   :hint (if (special-forms t) "special form" "symbol: a local, or data")})
            vars (var-candidates ix ns t)]
        ;; a var of the change first; a name no var has is likelier a
        ;; local than a library var not used yet
        (vec (if (or (special-forms t) (not-any? #(:ref/var (:node %)) vars))
               (cons sym vars)
               (concat vars [sym])))))))

(defn completions
  "Vars of the change whose name starts with text `t`, for a token being
  typed in namespace `ns`: candidates, at most `n`."
  [ix ns t n]
  (let [t (str/trim (or t ""))]
    (when (and (seq t) (re-matches #"[^\s()\[\]{}\"\\:#0-9][^\s()\[\]{}\"]*" t) (not (str/includes? t "/")))
      (let [here (:ns/id ns)
            core (get-in ix [:ns-by-name "clojure.core" :ns/id])
            rank (fn [v] (cond (= here (:var/ns v)) 0 (= core (:var/ns v)) 1 :else 2))]
        (->> (vals (:var-by-id ix))
             (filter #(str/starts-with? (:var/name %) t))
             (filter #(or (#{here core} (:var/ns %)) (not (:var/external? %))))
             (sort-by (juxt rank (comp count :var/name) :var/name))
             (take n)
             (map (fn [v] {:node {:node/kind :ref :ref/var (:var/id v)}
                           :label (:var/name v)
                           :hint (:ns/name (code/ns-of-var ix v))})))))))
