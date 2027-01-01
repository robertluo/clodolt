(ns robertluo.clodolt.unused
  "The definitions of a graph that nothing uses. Pure (docs/data-model.md, What
  nothing uses).

  What is used is reached from what runs with no code of the project's asking:
  forms that are run as a file is loaded, methods and extensions of a library's,
  files of data that name code, the functions of the project's views, `-main`, and
  what is marked `^:export`. To require, refer or declare a name is no use of it.
  A name that is not resolved counts as a use of what it may name (`uses`), so
  what is told is surely named by nothing."
  (:require [clojure.string :as str]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.reach :as reach]
            [robertluo.clodolt.rules :as rules]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.uses :as uses]))

(defn- loose
  "Unit `u` with only the forms beside what it is about, which run as it is
  loaded: no definition and no `ns`."
  [g {:keys [items] at :anchor :as u}]
  (let [others (definition/beside g u)
        u (assoc u :items (vec (keep-indexed (fn [i form] (when-not (and (= i at) (not= :reader-macro (:tag form))) form)) items)))]
    (definition/without u others)))

(defn- protocols-of
  "The names of the protocols that the form of an extension, `extend-type` or
  `extend-protocol`, says."
  [form]
  (let [[head & more] (syntax/code-children form)]
    (filter #(= :symbol (:tag %)) (if (= "extend-protocol" (last (str/split (str (:value head)) #"/"))) (take 1 more) (rest more)))))

(defn- by-itself?
  "Whether unit `u` is run with nothing of the project's calling it: no
  definition, or a method or an extension of what is a library's."
  [g {:keys [kind var] :as u}]
  (let [external? (fn [v] (get-in g [:vars v :external?]))]
    (case kind
      (:def :ns) false
      :method (boolean (external? var))
      ;; one named by nothing known is a library's
      :extend (boolean (some #(or (nil? (:target-var %)) (external? (:target-var %))) (protocols-of (definition/anchor u))))
      true)))

(defn- called-from-outside
  "The vars of graph `g` that are called by name from outside its code."
  [g]
  (concat (for [e (vals (get-in g [:entities :views])), [a v] e :when (not= :text (get-in g [:kinds :views :attributes a :type]))
                l (kinds/links v) :when (map? l) :let [id (:var/id l)] :when id]
            id)
          (for [[id {:keys [name unit]}] (:vars g) :when unit
                :let [u (get-in g [:units unit])]
                :when (or (= "-main" name)
                          (some #(and (= id (:var %)) (definition/exported? g %)) (cons u (definition/beside g u))))]
            id)))

(defn unused
  "The definitions of graph `g` that nothing uses, by file: [{:in :name :file}],
  `:by` naming those that use one and are unused themselves, `:tested? true` on
  those that only tests use, and `:private? true` on those that nothing outside
  may use either: a public one may be there for who uses the project.

  Of what is there for tests, what they do not use. Not a test.

  With `before`, a graph, those that were not so there."
  ([g]
   (let [naming (uses/naming g)
         ;; all is loaded, and not for being used
         {:keys [units of] :as known} (assoc (reach/facts g) :loading {})
         tests (reach/of-tests g known)
         test-ids (into #{} (comp (remove :own) (map :id)) tests)
         theirs (reach/beside-tests g test-ids)
         for-tests? (fn [id] (contains? theirs (:ns (units id))))
         starts (fn [ids] (concat (filter #(by-itself? g (:unit (units %))) ids)
                                  (mapcat of (mapcat #(let [{:keys [unit ns]} (units %)] (uses/uses g naming ns (loose g unit))) ids))))
         reached (partial reach/closure known (constantly false))
         live (reached (concat (starts (remove for-tests? (keys units))) (mapcat of (called-from-outside g))))
         tested (reached (concat (starts (filter for-tests? (keys units))) (mapcat :from tests)))
         used? (fn [id] (or (live id) (contains? test-ids id) (and (for-tests? id) (tested id))))
         named (fn [id] (affected/entry g (:unit (units id))))
         users (reduce (fn [m [used id]] (update m used (fnil conj (sorted-set)) (:name (named id)))) {}
                       (for [[id {:keys [uses unit]}] units :when (and (#{:def :method :extend} (:kind unit)) (not (used? id)))
                             ;; a method is a part of its multimethod
                             v uses :let [used (get-in g [:vars v :unit])] :when (and used (not= used id) (not= v (:var unit)))]
                         [used id]))
         privates (rules/privates g)]
     (vec (sort-by (juxt :file :name)
                   (for [[id {{:keys [kind var]} :unit}] units :when (and (= :def kind) (not (used? id)))
                         :let [by (users id)]]
                     (cond-> (named id)
                       (privates var) (assoc :private? true)
                       (tested id) (assoc :tested? true)
                       by (assoc :by (vec by))))))))
  ([before g]
   (let [so (into #{} (map :in) (unused before))]
     (filterv (comp not so :in) (unused g)))))
