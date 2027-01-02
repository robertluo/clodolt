(ns robertluo.clodolt.decisions
  "Why a project is as it is, kept with its code (docs/data-model.md,
  Decisions). In a graph, under :decisions, by id (no key when there are
  none):

    {:id :name :why :about #{[:var id] [:ns id]} :where [clause …] :enforced? true
     :reports [{path [form-text …]} …] :passes [{path [form-text …]} …]}

  In the place of `:where` may be `:check :proofs`, the name of what tells, a
  program's (docs/checks.md). `:where`, which it may have, is a rule (`robertluo.clodolt.rules`);
  `:reports` and `:passes` are examples of it, each the files of a small project:
  code the rule is to find something in, and code it is to find nothing in. In a
  directory they are the file at `path`, which names what they are about."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.rules :as rules]))

(def path "Where the decisions are in a directory." "clodolt/decisions.edn")

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

(defn with-decisions
  "Graph `g` holding `decisions`, by id, and no key for none."
  [g decisions]
  (if (seq decisions) (assoc g :decisions decisions) (dissoc g :decisions)))

(defn link
  "What a decision is about, as a graph has it, from the API's id of it."
  [x]
  (if-let [v (:var/id x)] [:var v] [:ns (:ns/id x)]))

(defn rule-text
  "Rule `where` as text. The API has it so: in a pattern, `?unit` would be the
  pattern's own variable."
  [where]
  (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false, *print-meta* false]
    (pr-str where)))

(defn rule-of
  "The rule that `x`, text or clauses, is."
  [x]
  (if (string? x)
    (try (edn/read-string x) (catch Exception e (refuse :invalid-mutation "A rule does not read: " (ex-message e))))
    x))

;; ---------------------------------------------------------------------------
;; Examples of a rule

(def ^:private example-keys [:reports :passes])

(defn- form-text
  "Form `x` as text, with the metadata that was written, and not where."
  {:examples {['(defn f [x] (g x))] "(defn f [x] (g x))", ['(def ^:private a "b")] "(def ^{:private true} a \"b\")"}}
  [x]
  (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false, *print-meta* true]
    (pr-str (walk/prewalk (fn [x] (if (instance? clojure.lang.IObj x)
                                    (with-meta x (not-empty (dissoc (meta x) :line :column :end-line :end-column)))
                                    x))
                          x))))

(defn examples-of
  "Examples `x`, text or data, [{path [form …]} …], as a decision keeps them."
  [x]
  (let [bad (fn [& s] (apply refuse :invalid-mutation "Examples of a rule are [{\"src/a.clj\" [form …]} …]: " s))
        x (if (string? x) (try (edn/read-string x) (catch Exception e (bad "they do not read: " (ex-message e)))) x)]
    (when-not (and (vector? x) (seq x)) (bad "not " (pr-str x)))
    (vec (for [example x]
           (do (when-not (and (map? example) (seq example)) (bad "not " (pr-str example)))
               (into (sorted-map)
                     (for [[file forms] example]
                       (do (when-not (and (string? file) (re-find #"[^/]\.clj[cs]?$" file)) (bad (pr-str file) " is no path of a file of code"))
                           (when-not (and (sequential? forms) (seq forms) (every? seq? forms)) (bad file " holds a vector of forms, lists"))
                           [file (mapv form-text forms)]))))))))

(defn sources
  "The files of `example`, as `graph/build` takes them."
  {:examples {[{"a.clj" ["(ns a)" "(def x 1)"]}] [{:path "a.clj" :text "(ns a)\n\n(def x 1)\n"}]}}
  [example]
  (vec (for [[file forms] example] {:path file :text (str (str/join "\n\n" forms) "\n")})))

(defn examples-text
  "`examples` as text, forms as they are written, lines after the first `indent`
  further in."
  {:examples {[[{"a.clj" ["(ns a)" "(def x 1)"] "b.clj" ["(ns b)"]} {"c.clj" ["(ns c)"]}] 1]
              "[{\"a.clj\" [(ns a)\n            (def x 1)]\n   \"b.clj\" [(ns b)]}\n  {\"c.clj\" [(ns c)]}]"}}
  [examples indent]
  (let [in (fn [n] (str "\n" (str/join (repeat (+ indent n) " "))))]
    (str "[" (str/join (in 1) (for [example examples]
                                (str "{" (str/join (in 2) (for [[file forms] example]
                                                            (str (pr-str file) " [" (str/join (in (+ 4 (count (pr-str file)))) forms) "]")))
                                     "}")))
         "]")))

(defn disagreement
  "How the rule of a decision is not as its examples say, nil when it is:
  `found-in` answers the names of what the rule finds in one."
  {:examples {[{["a"] ["x"], ["b"] []} {:reports [["a"]] :passes [["b"]]}] nil
              [{["a"] ["x"], ["b"] []} {:reports [["a"] ["b"]] :passes [["b"] ["a"]]}]
              "it finds nothing in example 2 of :reports; it finds x in example 2 of :passes"
              [{} {}] nil}}
  [found-in {:keys [reports passes]}]
  (let [nth-of (fn [k i] (str " in example " (inc i) " of " k))]
    (not-empty
      (str/join "; " (concat (for [[i x] (map-indexed vector reports) :when (empty? (found-in x))]
                               (str "it finds nothing" (nth-of :reports i)))
                             (for [[i x] (map-indexed vector passes), :let [names (seq (found-in x))] :when names]
                               (str "it finds " (str/join ", " names) (nth-of :passes i))))))))

(defn same-rule?
  "Whether decisions `a` and `b` have one rule, and the same examples of it."
  [a b]
  (= (select-keys a (cons :where example-keys)) (select-keys b (cons :where example-keys))))

(defn- ruled
  "Decision `d`, without what is only for a rule when it has none, or only for
  what has a rule or a check."
  {:examples {[{:where 1 :enforced? true :reports 2}] {:where 1 :enforced? true :reports 2}
              [{:check :c :enforced? true :reports 2}] {:check :c :enforced? true}, [{:enforced? true :passes 2}] {}}}
  [{:keys [where check] :as d}]
  (cond-> (if where d (apply dissoc d example-keys)) (not (or where check)) (dissoc :enforced?)))

(defn as-side
  "Decision `d` as a conflict holds it: what it is about in one order."
  [d]
  (update d :about #(vec (sort-by str %))))

(defn there? [g [kind id]] (contains? (get g (case kind :var :vars :ns :namespaces)) id))

(defn pruned
  "Graph `g` with no decision about what is not in it any more."
  [g]
  (cond-> g
    (:decisions g) (update :decisions update-vals (fn [d] (update d :about #(into #{} (filter (partial there? g)) %))))))

(defn- made
  "A decision of these, checked, with nothing in it that says nothing."
  [{:keys [id name why about where check enforced? reports passes]}]
  (when (str/blank? name) (refuse :invalid-mutation "A decision has a name"))
  (when (and where check) (refuse :invalid-mutation "A decision has a rule (where) or a check, not both: " name))
  (when (and enforced? (not (or where check))) (refuse :invalid-mutation "Only a decision with a rule (where) or a check is enforced: " name))
  (when (and (or reports passes) (nil? where)) (refuse :invalid-mutation "Only a decision with a rule (where) has examples of it: " name))
  (cond-> {:id id :name name :why (or why "") :about (set about)}
    where (assoc :where (rules/check where))
    check (assoc :check check)
    reports (assoc :reports reports)
    passes (assoc :passes passes)
    enforced? (assoc :enforced? true)))

;; ---------------------------------------------------------------------------
;; Writing one

(defn put
  "Graph `g` with decision `id` made, or changed, as `v` says, attributes of the
  API. A nil `:decision/where` takes the rule out, and its examples; those, nil,
  only them; a nil `:decision/check` the check."
  [g id {:decision/keys [name why about where check enforced? reports passes] :as v}]
  (let [old (get-in g [:decisions id])
        about (map link about)
        d (cond-> (or old {:id id})
            (contains? v :decision/name) (assoc :name name)
            (contains? v :decision/why) (assoc :why why)
            (contains? v :decision/about) (assoc :about about)
            (contains? v :decision/where) (assoc :where (rule-of where))
            (contains? v :decision/check) (assoc :check check)
            (some (fn [k] (and (contains? v k) (nil? (k v)))) [:decision/where :decision/check]) ruled
            (contains? v :decision/reports) (assoc :reports (some-> reports examples-of))
            (contains? v :decision/passes) (assoc :passes (some-> passes examples-of))
            (contains? v :decision/enforced?) (assoc :enforced? enforced?))]
    (doseq [[_ x :as link] about] (when-not (there? g link) (refuse :not-found "Nothing " x " to be about")))
    (when (some #(and (= (:name d) (:name %)) (not= id (:id %))) (vals (:decisions g)))
      (refuse :invalid-mutation "Decision " (:name d) " exists"))
    (assoc-in g [:decisions id] (made d))))

(defn delete [g id]
  (when-not (get-in g [:decisions id]) (refuse :not-found "No decision " id))
  (with-decisions g (dissoc (:decisions g) id)))

;; ---------------------------------------------------------------------------
;; Merging

(defn merged
  "The decisions of a merge, attribute by attribute: {:decisions :conflicts},
  what both sides wrote differently being a conflict, {:id :kind :decision
  :decision id :labels :detail {:base :ours :theirs}}, ours standing. One
  deleted on one side and changed on the other is kept. Two that end up
  with one name are told apart by a number."
  [base ours theirs labels id-fn]
  (let [[bs os ts] (map :decisions [base ours theirs])
        one (fn [id]
              (let [[b o t] (map #(get % id) [bs os ts])]
                (cond
                  (= o t) [o]
                  (= o b) [(or t (when (not= o b) o))]
                  (= t b) [o]
                  (nil? o) [t]
                  (nil? t) [o]
                  :else
                  (let [ks [:name :why :where :check :enforced? :reports :passes]
                        clash (filter (fn [k] (and (not= (k o) (k t)) (not= (k o) (k b)) (not= (k t) (k b)))) ks)
                        d (reduce (fn [d k] (let [v (if (= (k o) (k b)) (k t) (k o))] (if (some? v) (assoc d k v) (dissoc d k)))) o ks)
                        about (let [[ab ao at] (map #(set (:about %)) [b o t])]
                                (set/union (set/intersection ao at) (set/difference ao ab) (set/difference at ab)))
                        ;; a rule of one side and a check of the other: ours stands
                        two? (and (:where d) (:check d))
                        d (cond-> (assoc d :about about) two? (-> (dissoc :where :check) (merge (select-keys o [:where :check]))))]
                    [(ruled d)
                     (when (or two? (seq clash))
                       {:id (id-fn) :kind :decision :decision id :labels labels :detail (update-vals {:base b :ours o :theirs t} #(some-> % as-side))})]))))
        all (for [id (sort (set (mapcat keys [bs os ts]))) :let [[d c] (one id)] :when d] [d c])
        ;; ours keep their names, the same decision made twice is one
        by-age (sort-by (fn [[d]] [(if (os (:id d)) 0 1) (str (:id d))]) all)]
    (loop [[[d c] & more] by-age, names {}, out {}, conflicts []]
      (if (nil? d)
        {:decisions out :conflicts conflicts}
        (let [like (names (:name d))]
          (if (and like (= (dissoc like :id) (dissoc d :id)))
            (recur more names out conflicts)
            (let [nm (if like
                       (first (remove names (map #(str (:name d) "-" %) (iterate inc 2))))
                       (:name d))
                  d (assoc d :name nm)]
              (recur more (assoc names nm d) (assoc out (:id d) d) (cond-> conflicts c (conj c))))))))))

(defn take-side
  "Graph `g` with the decision conflict `c` is about as `side` has it."
  [g {:keys [decision detail]} side]
  (if-let [d (get detail side)]
    (pruned (assoc-in g [:decisions decision] (update d :about set)))
    (with-decisions g (dissoc (:decisions g) decision))))

;; ---------------------------------------------------------------------------
;; In a file

(defn name-of
  "The symbol naming `link` in `g`."
  [g [kind id]]
  (let [ns-name (fn [id] (get-in g [:namespaces id :name]))]
    (if (= :var kind)
      (let [{:keys [ns name]} (get-in g [:vars id])] (symbol (ns-name ns) name))
      (symbol (ns-name id)))))

(defn by-name
  "What the names in graph `g` are of: {symbol link}."
  [g]
  (into {} (concat (for [[id] (:vars g)] [(name-of g [:var id]) [:var id]])
                   (for [[id] (:namespaces g)] [(name-of g [:ns id]) [:ns id]]))))

(defn names
  "What decision `d` of `g` is about, by name."
  [g d]
  (sort-by str (map (partial name-of g) (filter (partial there? g) (:about d)))))

(defn quoted
  "String `s` as EDN, its lines kept."
  [s]
  (str \" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")) \"))

(defn text
  "The file of the decisions of graph `g`, nil when there are none. `tag-of`
  names a conflict in it, by its id."
  [g tag-of]
  (when (seq (:decisions g))
    (let [conflicts (group-by :decision (filter #(= :decision (:kind %)) (vals (:conflicts g))))
          plain (fn [d] (cond-> (select-keys d [:name :why :where :check :enforced? :reports :passes]) (seq (:about d)) (assoc :about (vec (names g d)))))
          one (fn [{:keys [id name why where check enforced? reports passes] :as d}]
                (str (str/join (for [{:keys [id labels detail]} (sort-by (comp str :id) (conflicts id))]
                                 (str "\n ;; " (tag-of id) ": written on both sides, this is as on " (:ours labels) "; on " (:theirs labels)
                                      ": " (pr-str (plain (:theirs detail))) "; delete this line once resolved\n ")))
                     "{:name " (quoted name)
                     (when-not (str/blank? why) (str "\n  :why " (quoted why)))
                     (when (seq (:about d)) (str "\n  :about [" (str/join " " (names g d)) "]"))
                     (when where (str "\n  :where [" (str/join "\n          " (map pr-str where)) "]"))
                     (when check (str "\n  :check " (pr-str check)))
                     (when enforced? "\n  :enforced? true")
                     (when reports (str "\n  :reports " (examples-text reports 11)))
                     (when passes (str "\n  :passes " (examples-text passes 10)))
                     "}"))]
      (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false]
        (str ";; Why this project is as it is, and what it keeps to: its decisions,\n"
             ";; kept by CloDolt with its code (docs/data-model.md, Decisions).\n"
             "[" (str/join "\n\n " (map one (sort-by :name (vals (:decisions g))))) "]\n")))))

(defn- parsed
  "The decisions a file holding `text` says, `:about` being symbols, and
  examples as a decision keeps them."
  [text]
  (let [bad (fn [& s] (apply refuse :invalid-mutation path ": " s))
        ds (try (edn/read-string text) (catch Exception e (bad "does not read: " (ex-message e))))]
    (when-not (and (vector? ds) (every? map? ds)) (bad "is a vector of maps"))
    (doseq [{:keys [name why about where check enforced?] :as d} ds]
      (when-let [k (first (remove #{:name :why :about :where :check :enforced? :reports :passes} (keys d)))] (bad "no " k " in a decision"))
      (when-not (string? name) (bad "a decision has a :name, a string"))
      (when-not (and (or (nil? why) (string? why)) (or (nil? about) (and (vector? about) (every? symbol? about)))
                     (or (nil? where) (vector? where)) (or (nil? check) (keyword? check)) (or (nil? enforced?) (boolean? enforced?)))
        (bad "decision " name " is {:name string :why string :about [symbol] :where [clause] :check keyword :enforced? boolean :reports [{path [form]}] :passes [{path [form]}]}")))
    (when-let [[n] (first (filter #(> (val %) 1) (frequencies (map :name ds))))] (bad "two decisions are named " n))
    (mapv (fn [d] (reduce (fn [d k] (cond-> d (some? (k d)) (update k examples-of))) d example-keys)) ds)))

(defn same-text?
  "Whether files holding `a` and `b` say the same, layout aside."
  [a b]
  (let [comments (fn [s] (filter #(str/starts-with? (str/triml %) ";") (str/split-lines s)))]
    (and (= (try (parsed a) (catch clojure.lang.ExceptionInfo _ nil)) (parsed b))
         (= (map str/trim (comments a)) (map str/trim (comments b))))))

(defn read-back
  "The decisions of graph `g`, read from file `text` (nil: there is none) of a
  view of graph `old`: those it had are known by their names, or, when one
  was only renamed, by what they say. What was renamed in the code is still
  what a decision is about, by its old name too; what is gone is not."
  [text old g]
  (when text
    (let [[was now] (map by-name [old g])
          ds (parsed text)
          named (into {} (map (juxt :name identity)) (vals (:decisions old)))
          left (remove (comp (set (map :name ds)) :name) (vals (:decisions old)))
          says (fn [d] [(or (:why d) "") (:where d) (:check d)])]
      (into {}
            (for [d ds
                  :let [old-one (or (named (:name d))
                                    (let [like (filter #(= (says d) (says %)) left)] (when (= 1 (count like)) (first like))))
                        link (fn [s]
                               (let [before (was s)]
                                 (cond
                                   (contains? (:about old-one) before) (when (there? g before) before)
                                   (now s) (now s)
                                   (and before (there? g before)) before
                                   :else (refuse :invalid-mutation path ": decision " (:name d) " is about " s ", which is not there"))))
                        id (or (:id old-one) (random-uuid))]]
              [id (made (assoc d :id id :about (keep link (:about d))))])))))
