(ns robertluo.clodolt.boundary
  "Where the parts of a project meet: what the code of each uses of the others', and
  who uses its (docs/data-model.md, Where parts meet). What a part is, the caller says.
  Pure."
  (:require [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.definition :as definition]
            [robertluo.clodolt.reach :as reach]))

(defn- code-of
  "Unit `u` of `g` without what runs nothing: docs, comments and examples."
  [g u]
  (update (definition/itself g (reach/running g u)) :items (partial into [] (keep affected/said))))

(defn- many "{k #{v}} of `pairs`." [pairs] (reduce (fn [m [k v]] (update m k (fnil conj #{}) v)) {} pairs))

(defn- uses
  "{unit-id #{unit-id}}: the units of `g` whose vars each of `units` uses, itself aside."
  [g units]
  (into {} (for [u units]
             [(:id u) (into #{} (comp (keep #(get-in g [:vars % :unit])) (remove #{(:id u)})) (affected/uses (code-of g u)))])))

(defn- carried-out
  "{unit-id #{unit-id}}: the units that are what one of `units` does when called: the
  methods of a multimethod, the implementations of a protocol."
  [g units]
  (let [has (affected/provided g)]
    (many (for [u units, v (:part (has (:id u))) :let [of (get-in g [:vars v :unit])] :when (and of (not= of (:id u)))] [of (:id u)]))))

(defn boundary
  "The parts of graph `g`, `(part-of namespace-name)` being the part a namespace is in,
  nil for one to be left out: {part answer}, as `robertluo.clodolt/boundary` tells."
  [g part-of]
  (let [ns-of (fn [u] (get-in g [:namespaces (get-in g [:files (:file u) :ns]) :name]))
        parts (into {} (for [n (distinct (keep ns-of (affected/placed g))), :let [p (part-of n)] :when (some? p)] [n p]))
        units (filterv (comp parts ns-of) (affected/placed g))
        part (into {} (map (juxt :id (comp parts ns-of))) units)
        uses (update-vals (uses g units) #(into #{} (filter part) %))
        carried-out (carried-out g units)
        crossing (for [[a bs] uses, b bs :when (not= (part a) (part b))] [a b])
        named (into {} (map (juxt :id (partial affected/entry g))) units)
        names #(vec (sort (map (comp :name named) %)))
        entries (fn [ids more] (vec (for [{:keys [id]} units :when (contains? ids id)] (merge (named id) {:unit id :part (part id)} (more id)))))]
    (into {} (for [[p own] (group-by (comp part :id) units)
                   :let [mine? #(= p (part %))
                         used (many (for [[a b] crossing :when (mine? a)] [b a]))
                         users (many (for [[a b] crossing :when (mine? b)] [a b]))
                         beyond (into #{} (comp (mapcat #(concat (uses %) (carried-out %))) (filter part) (remove mine?) (remove used)) (keys used))]]
               [p {:namespaces (vec (sort (distinct (map ns-of own))))
                   :uses (entries used (fn [id] {:by (names (used id))}))
                   :beyond (entries beyond (constantly nil))
                   :used-by (entries users (fn [id] {:uses (names (users id))}))}]))))
