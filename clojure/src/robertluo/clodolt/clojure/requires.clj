(ns robertluo.clodolt.clojure.requires
  "The requires of a namespace, a vector of {:edge} and {:literal}: looked up, and as
  the clauses that say them. A namespace may be required more than once, on other
  platforms (`:on`, `:unless`: branches.clj) or for its macros (`:macros?`). Pure."
  (:require [robertluo.clodolt.clojure.branches :as branches]))

(defn edge-key
  "What there is one edge of in a namespace: its target, when nothing else is said."
  {:examples {[{:target "a" :alias "x"}] "a", [{:target "a" :on :clj}] ["a" :clj nil nil], [{:target "a" :macros? true}] ["a" nil nil true]}}
  [{:keys [target on unless macros?]}]
  (if (or on macros?) [target on unless macros?] target))

(defn ordered
  "`items` as they are printed: those for macros last."
  [items]
  (into (filterv (comp not :macros? :edge) items) (filter (comp :macros? :edge)) items))

(defn index-to
  "Where in `items` the edge to `target` is, one that holds everywhere before one that
  does not; nil without any. One for macros is none."
  {:examples {[[{:edge {:target "a" :on :clj}} {:literal 1} {:edge {:target "a"}}] "a"] 2
              [[{:literal 1} {:edge {:target "a" :on :clj}}] "a"] 1
              [[{:edge {:target "a" :macros? true}}] "a"] nil}}
  [items target]
  (let [found (keep-indexed (fn [i {:keys [edge]}] (when (and (= target (:target edge)) (not (:macros? edge))) [i edge])) items)]
    (first (or (first (remove (comp :on second) found)) (first found)))))

(defn edge-to
  "The edge to `target` in `items`, as `index-to`."
  [items target]
  (when-let [i (index-to items target)] (get-in items [i :edge])))

(defn- several
  "Of `pairs` [name target], the names with more than one target."
  [pairs]
  (into #{} (keep (fn [[k ps]] (when (next (distinct (map second ps))) k))) (group-by first pairs)))

(defn aliased [items] (for [{{:keys [alias target]} :edge} items :when alias] [alias target]))
(defn referred [items] (for [{{:keys [refers target]} :edge} items, r refers] [r target]))

(defn alias-of
  "How code names `target`: the alias it has everywhere, or else first has; nil
  without any. On another platform it may be another namespace's."
  {:examples {[[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "a" :alias "y"}}] "a"] "y", [[] "a"] nil}}
  [items target]
  (let [its (filter #(and (= target (:target %)) (:alias %)) (keep :edge items))]
    (:alias (or (first (remove :on its)) (first its)))))

(defn on
  "Those of `items` that are edges on `platform`."
  [items platform]
  (filterv #(some-> (:edge %) (branches/holds? platform)) items))

(defn aliases-on
  "{alias target} of code read on `platform`, of those aliases that are `alias-of`."
  {:examples {[[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "b" :alias "x" :on :cljs}}] :cljs] {"x" "b"}
              [[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "a" :alias "y" :on :cljs}}] :cljs] {}}}
  [items platform]
  (into {} (filter (fn [[a target]] (= a (alias-of items target)))) (aliased (on items platform))))

(defn aliases
  "{alias target}: how code names the namespaces required. One alias for each, the
  first it has everywhere, or else has; none that is another's on another platform."
  {:examples {[[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "b" :alias "x" :on :cljs}}]] {}
              [[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "a" :alias "y"}}]] {"y" "a"}
              [[{:edge {:target "a" :alias "x"}} {:edge {:target "a" :alias "x" :macros? true}}]] {"x" "a"}}}
  [items]
  (into {} (comp (remove (comp (several (aliased items)) first)) (filter (fn [[a target]] (= a (alias-of items target))))) (aliased items)))

(defn sure-alias-of
  "The alias of `target` in `aliases`: it is no other's on any platform."
  [items target]
  (when-let [a (alias-of items target)] (when (= target (get (aliases items) a)) a)))

(defn open-aliases "The aliases that are several namespaces'." [items] (several (aliased items)))
(defn refers "{name target} of the names referred from one namespace." [items]
  (let [pairs (referred items)] (into {} (remove (comp (several pairs) first)) pairs)))
(defn open-refers "The names referred, `named` by `(named refer)`, from several namespaces." [named items]
  (several (map #(update % 0 named) (referred items))))

;; ---------------------------------------------------------------------------
;; Clauses

(defn- places
  "Where the entry that node `n` is holds: {:on :unless} of each."
  [[n {:keys [on] :as at}]]
  (if on [at] (or (seq (map second (branches/entries n))) [nil])))

(defn- everywhere?
  "Whether each platform finds an entry among `entries`, [[node at]]: Clojure and
  babashka refuse a clause without any. ClojureScript does not."
  [entries]
  (let [ats (mapcat places entries)]
    (every? (fn [p] (some #(branches/holds? % p) ats))
            (cond-> [:clj :bb] (some #(some #{:cljr} (cons (:on %) (:unless %))) ats) (conj :cljr)))))

(defn- clause [k entries]
  (let [form (fn [nodes] {:tag :list :children (into [{:tag :keyword :value (str k) :name (name k)}] nodes)})]
    (cond (empty? entries) []
          (if (= :require k) (everywhere? entries) (some #(= [nil] (places %)) entries)) [(form (branches/together entries))]
          ;; a conditional as written: its entries again
          :else (let [opened (mapcat (fn [[n {:keys [on]} :as e]] (or (when-not on (branches/entries n)) [e])) entries)]
                  (if (every? (comp :on second) opened)
                    (branches/together (for [es (partition-by (comp (juxt :on :unless) second) opened)]
                                         [(form (map first es)) (second (first es))]))
                    [(form (branches/together entries))])))))

(defn clauses
  "The clauses of an ns form that say `items`: nodes, an edge as `(libspec edge)`."
  [items libspec]
  (let [entry (fn [{:keys [edge literal]}] (if edge [(libspec edge) edge] [literal nil]))
        [plain macros] ((juxt remove filter) (comp :macros? :edge) items)]
    (into (clause :require (map entry plain)) (clause :require-macros (map entry macros)))))
