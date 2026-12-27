(ns robertluo.clodolt.decisions
  "Why a project is as it is, kept with its code (docs/data-model.md,
  Decisions). In a graph, under :decisions, by id (no key when there are
  none):

    {:id :name :why :about #{[:var id] [:ns id]} :where [clause …] :enforced? true}

  `:where`, which it may have, is a rule (`robertluo.clodolt.rules`). In a
  directory they are the file at `path`, which names what they are about."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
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
  [{:keys [id name why about where enforced?]}]
  (when (str/blank? name) (refuse :invalid-mutation "A decision has a name"))
  (when (and enforced? (nil? where)) (refuse :invalid-mutation "Only a decision with a rule (where) is enforced: " name))
  (cond-> {:id id :name name :why (or why "") :about (set about)}
    where (assoc :where (rules/check where))
    enforced? (assoc :enforced? true)))

;; ---------------------------------------------------------------------------
;; Writing one

(defn put
  "Graph `g` with decision `id` made, or changed, as `v` says, attributes of the
  API. A nil `:decision/where` takes the rule out."
  [g id {:decision/keys [name why about where enforced?] :as v}]
  (let [old (get-in g [:decisions id])
        about (map link about)
        d (cond-> (or old {:id id})
            (contains? v :decision/name) (assoc :name name)
            (contains? v :decision/why) (assoc :why why)
            (contains? v :decision/about) (assoc :about about)
            (contains? v :decision/where) (assoc :where (rule-of where))
            (and (contains? v :decision/where) (nil? where)) (dissoc :enforced?)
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
                  (let [ks [:name :why :where :enforced?]
                        clash (filter (fn [k] (and (not= (k o) (k t)) (not= (k o) (k b)) (not= (k t) (k b)))) ks)
                        d (reduce (fn [d k] (let [v (if (= (k o) (k b)) (k t) (k o))] (if (some? v) (assoc d k v) (dissoc d k)))) o ks)
                        about (let [[ab ao at] (map #(set (:about %)) [b o t])]
                                (set/union (set/intersection ao at) (set/difference ao ab) (set/difference at ab)))
                        d (assoc d :about about)]
                    [(if (:where d) d (dissoc d :enforced?))
                     (when (seq clash)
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

(defn names
  "What decision `d` of `g` is about, by name."
  [g d]
  (sort-by str (map (partial name-of g) (filter (partial there? g) (:about d)))))

(defn- quoted
  "String `s` as EDN, its lines kept."
  [s]
  (str \" (-> s (str/replace "\\" "\\\\") (str/replace "\"" "\\\"")) \"))

(defn text
  "The file of the decisions of graph `g`, nil when there are none. `tag-of`
  names a conflict in it, by its id."
  [g tag-of]
  (when (seq (:decisions g))
    (let [conflicts (group-by :decision (filter #(= :decision (:kind %)) (vals (:conflicts g))))
          plain (fn [d] (cond-> (select-keys d [:name :why :where :enforced?]) (seq (:about d)) (assoc :about (vec (names g d)))))
          one (fn [{:keys [id name why where enforced?] :as d}]
                (str (str/join (for [{:keys [id labels detail]} (sort-by (comp str :id) (conflicts id))]
                                 (str "\n ;; " (tag-of id) ": written on both sides, this is as on " (:ours labels) "; on " (:theirs labels)
                                      ": " (pr-str (plain (:theirs detail))) "; delete this line once resolved\n ")))
                     "{:name " (quoted name)
                     (when-not (str/blank? why) (str "\n  :why " (quoted why)))
                     (when (seq (:about d)) (str "\n  :about [" (str/join " " (names g d)) "]"))
                     (when where (str "\n  :where [" (str/join "\n          " (map pr-str where)) "]"))
                     (when enforced? "\n  :enforced? true")
                     "}"))]
      (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false]
        (str ";; Why this project is as it is, and what it keeps to: its decisions,\n"
             ";; kept by CloDolt with its code (docs/data-model.md, Decisions).\n"
             "[" (str/join "\n\n " (map one (sort-by :name (vals (:decisions g))))) "]\n")))))

(defn- parsed
  "The decisions a file holding `text` says, `:about` being symbols."
  [text]
  (let [bad (fn [& s] (apply refuse :invalid-mutation path ": " s))
        ds (try (edn/read-string text) (catch Exception e (bad "does not read: " (ex-message e))))]
    (when-not (and (vector? ds) (every? map? ds)) (bad "is a vector of maps"))
    (doseq [{:keys [name why about where enforced?] :as d} ds]
      (when-let [k (first (remove #{:name :why :about :where :enforced?} (keys d)))] (bad "no " k " in a decision"))
      (when-not (string? name) (bad "a decision has a :name, a string"))
      (when-not (and (or (nil? why) (string? why)) (or (nil? about) (and (vector? about) (every? symbol? about)))
                     (or (nil? where) (vector? where)) (or (nil? enforced?) (boolean? enforced?)))
        (bad "decision " name " is {:name string :why string :about [symbol] :where [clause] :enforced? boolean}")))
    (when-let [[n] (first (filter #(> (val %) 1) (frequencies (map :name ds))))] (bad "two decisions are named " n))
    ds))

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
    (let [index (fn [g] (into {} (concat (for [[id] (:vars g)] [(name-of g [:var id]) [:var id]])
                                         (for [[id] (:namespaces g)] [(name-of g [:ns id]) [:ns id]]))))
          [was now] (map index [old g])
          ds (parsed text)
          by-name (into {} (map (juxt :name identity)) (vals (:decisions old)))
          left (remove (comp (set (map :name ds)) :name) (vals (:decisions old)))
          says (fn [d] [(or (:why d) "") (:where d)])]
      (into {}
            (for [d ds
                  :let [old-one (or (by-name (:name d))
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

(defn taken
  "`sources` ({:path :text}) without the file of the decisions, and its text."
  [sources]
  [(vec (remove #(= path (:path %)) sources)) (some #(when (= path (:path %)) (:text %)) sources)])
