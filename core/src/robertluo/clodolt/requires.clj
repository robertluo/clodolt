(ns robertluo.clodolt.requires
  "The requires of a namespace, a vector of {:edge} and {:literal}: looked up, and as
  the clauses that say them. A namespace may be required more than once, on other
  platforms (`:on`, `:unless`: branches.clj) or for its macros (`:macros?`). Pure."
  (:require [robertluo.clodolt.branches :as branches]))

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

(defn aliases
  "{alias target}: how code names the namespaces required. One alias for each, the
  first it has everywhere, or else has; none that is another's on another platform."
  {:examples {[[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "b" :alias "x" :on :cljs}}]] {}
              [[{:edge {:target "a" :alias "x" :on :clj}} {:edge {:target "a" :alias "y"}}]] {"y" "a"}
              [[{:edge {:target "a" :alias "x"}} {:edge {:target "a" :alias "x" :macros? true}}]] {"x" "a"}}}
  [items]
  (let [none (several (aliased items))]
    (into {} (for [[target its] (group-by (comp :target :edge) (filter #(and (get-in % [:edge :alias]) (not (none (get-in % [:edge :alias])))) items))
                   :let [{:keys [alias]} (:edge (or (first (remove (comp :on :edge) its)) (first its)))]]
               [alias target]))))

(defn alias-of
  "How code names `target`: its alias of `aliases`, or nil."
  [items target]
  (when (some #(and (= target (:target (:edge %))) (:alias (:edge %))) items)
    (some (fn [[a t]] (when (= t target) a)) (aliases items))))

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
