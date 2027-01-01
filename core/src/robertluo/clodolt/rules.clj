(ns robertluo.clodolt.rules
  "What a decision may ask of code (docs/data-model.md, Decisions): a query,
  as Datalog clauses, for what must not be. `found` answers it.

  A rule comes from anyone who may write a change, on another machine too,
  and Datalog may call any function: so a clause is of `relations`, of
  `predicates`, or a pattern of the attributes of code, and nothing else.
  That is checked each time a rule runs, not only when it is written."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [datalog.parser :as parser]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.syntax :as syntax]))

(def ^:private vocabulary
  "The relations a rule is written with, as Datalog rules. `?x` is a unit, a
  var or a namespace, where a relation has a rule for it."
  '[;; unit ?u refers to var ?v; to something of namespace ?n
    [(uses ?u ?v) [?u :unit/uses ?v]]
    [(uses-ns ?u ?n) [?u :unit/uses ?v] [?v :var/ns ?n]]
    [(uses-ns ?u ?n) [?u :unit/uses-ns ?n]]
    [(defines ?u ?v) [?v :var/unit ?u]]
    [(requires ?a ?b) [?r :require/ns ?a] [?r :require/target ?b]]
    ;; the namespace of a unit or a var
    [(in-ns ?x ?n) [?x :unit/file ?f] [?f :file/ns ?n]]
    [(in-ns ?x ?n) [?x :var/ns ?n]]
    ;; the name of a var, without its namespace's, or of a namespace
    [(named ?x ?name) [?x :var/name ?name]]
    [(named ?x ?name) [?x :ns/name ?name]]
    ;; the file of a unit, a var or a namespace
    [(in-file ?x ?path) [?x :unit/file ?f] [?f :file/path ?path]]
    [(in-file ?x ?path) [?x :var/unit ?u] [?u :unit/file ?f] [?f :file/path ?path]]
    [(in-file ?x ?path) [?f :file/ns ?x] [?f :file/path ?path]]
    [(under ?x ?dir) (in-file ?x ?path) [(clojure.string/starts-with? ?path ?dir)]]
    ;; in a file that holds tests
    [(test ?x) [?x :unit/file ?f] [?t :unit/file ?f] [?t :unit/uses ?d] [?d :var/name "deftest"]]
    [(test ?x) [?f :file/ns ?x] [?t :unit/file ?f] [?t :unit/uses ?d] [?d :var/name "deftest"]]
    [(macro ?v) [?v :var/macro? true]]
    [(external ?x) [?x :var/external? true]]
    [(external ?x) [?x :ns/external? true]]])

(def relations
  "How many arguments each relation takes. `private` is worked out from the
  code (`privates`)."
  (into {'private 1} (map (fn [[[nm & args]]] [nm (count args)])) vocabulary))

(def predicates
  "What a rule may call, and what that is."
  '{= =, not= not=, < <, > >, <= <=, >= >=, contains? contains?
    starts-with? clojure.string/starts-with?, ends-with? clojure.string/ends-with?, includes? clojure.string/includes?})

(def subjects
  "The variables that stand for what a rule finds, the first bound being what
  is against it; and the id of each."
  '[[?unit :unit/id] [?var :var/id] [?ns :ns/id]])

;; ---------------------------------------------------------------------------
;; Checking

(defn- refuse [& s] (throw (ex-info (apply str s) {:type :invalid-mutation})))

(defn- variable? [x] (and (symbol? x) (nil? (namespace x)) (str/starts-with? (name x) "?") (not (str/includes? (name x) "--"))))
(defn- constant? [x] (or (string? x) (number? x) (keyword? x) (boolean? x) (uuid? x)))
(defn- argument? [x] (or (= '_ x) (variable? x) (constant? x)))

(defn- compiled
  "Clause `c` as Datahike takes it, having checked it."
  [c]
  (let [all (fn [cs] (when (empty? cs) (refuse "Nothing in " (pr-str c))) (mapv compiled cs))
        ;; Datahike takes `and` as a branch of an `or`, and nowhere else
        branches (fn [bs]
                   (when (empty? bs) (refuse "Nothing in " (pr-str c)))
                   (mapv (fn [b] (if (and (seq? b) (= 'and (first b)))
                                   (list* 'and (all (rest b)))
                                   (compiled b)))
                         bs))
        vars! (fn [vs] (when-not (and (vector? vs) (seq vs) (every? variable? vs)) (refuse "Not variables: " (pr-str vs) " in " (pr-str c))) vs)]
    (cond
      (and (seq? c) (= 'and (first c))) (refuse "`and` is for a branch of an `or`: " (pr-str c))
      (and (seq? c) (= 'not (first c))) (list* 'not (all (rest c)))
      (and (seq? c) (= 'or (first c))) (list* 'or (branches (rest c)))
      (and (seq? c) (= 'not-join (first c))) (list* 'not-join (vars! (second c)) (all (drop 2 c)))
      (and (seq? c) (= 'or-join (first c))) (list* 'or-join (vars! (second c)) (branches (drop 2 c)))

      (seq? c)
      (let [[nm & args] c, n (relations nm)]
        (when-not n (refuse "No relation " (pr-str nm) ": there are " (str/join ", " (sort (map name (keys relations))))))
        (when (not= n (count args)) (refuse (pr-str c) ": " nm " takes " n (if (= 1 n) " argument" " arguments")))
        (when-not (every? argument? args) (refuse "Not a clause: " (pr-str c)))
        c)

      (and (vector? c) (= 1 (count c)) (seq? (first c)))
      (let [[nm & args] (first c), f (predicates nm)]
        (when-not f (refuse "No predicate " (pr-str nm) ": there are " (str/join ", " (sort (map name (keys predicates))))))
        (when-not (and (seq args) (every? #(or (argument? %) (and (set? %) (every? constant? %))) args)) (refuse "Not a clause: " (pr-str c)))
        [(apply list f args)])

      (and (vector? c) (<= 2 (count c) 3) (every? argument? c)
           (keyword? (second c)) (#{"unit" "var" "ns" "file" "require"} (namespace (second c))))
      c

      :else (refuse "Not a clause: " (pr-str c)))))

(defn- bound
  "The variables that clauses `where` bind: none in a `not`, those in every
  branch of an `or`."
  [where]
  (into #{} (mapcat (fn [c]
                      (cond
                        (and (vector? c) (seq? (first c))) nil
                        (vector? c) (filter variable? c)
                        :else (case (first c)
                                (not not-join) nil
                                and (bound (rest c))
                                or (apply set/intersection (map #(bound [%]) (rest c)))
                                or-join (second c)
                                (filter variable? (rest c))))))
        where))

(defn- query
  "The query for `where`, having checked it, and the attributes of the ids it
  finds: [query attributes]."
  [where]
  (when-not (and (vector? where) (seq where)) (refuse "A rule is a vector of clauses"))
  (let [clauses (mapv compiled where)
        ids (filterv (comp (bound where) first) subjects)
        id-var (fn [v] (symbol (str (name v) "--id")))]
    (when (empty? ids) (refuse "A rule finds ?unit, ?var or ?ns: a clause outside `not` names one"))
    [{:find (mapv (comp id-var first) ids)
      :in '[$ %]
      :where (vec (concat clauses
                          ;; a version a conflict holds is in no file
                          (when (some (comp #{'?unit} first) ids) '[[?unit :unit/pos _]])
                          (for [[v attr] ids] [v attr (id-var v)])))}
     (mapv second ids)]))

(defn check
  "`where`, a decision's, as it is to be kept; a refusal when it is no rule."
  [where]
  (let [[q] (query where)]
    (try (parser/parse q)
         (catch Exception e (refuse "Not a rule: " (ex-message e)))))
  where)

;; ---------------------------------------------------------------------------
;; Finding

(defn- private?
  "[head flagged?] of the form that defines what the unit is about."
  [{:keys [items anchor]}]
  (let [[head nm] (some-> anchor (->> (nth items)) syntax/code-children)
        flagged? (fn flagged? [n]
                   (when (#{:meta :meta*} (:tag n))
                     (let [[m inner] (syntax/code-children n)]
                       (or (= ":private" (:value m))
                           (some (fn [[k v]] (and (= ":private" (:value k)) (= "true" (:value v))))
                                 (partition 2 (syntax/code-children m)))
                           (flagged? inner)))))]
    [head (boolean (some-> nm flagged?))]))

(defn privates
  "The ids of the private vars of graph `g`."
  [g]
  (set (for [[id {:keys [unit]}] (:vars g)
             :when unit
             :let [u (get-in g [:units unit])
                   [head flagged?] (when (= :def (:kind u)) (private? (or (first (filter #(= id (:var %)) (definition/beside g u))) u)))]
             :when (or flagged? (= "defn-" (or (get-in g [:vars (:target-var head) :name]) (:value head))))]
         id)))

(defn found
  "What rule `where` finds in the code of graph `g`: a set of {:unit/id :var/id
  :ns/id}, each with what it bound. `ask` answers a Datalog query, taking rules,
  on that code as a database (`store/asking`)."
  [ask g where]
  (let [[q attrs] (query where)
        rules (cond-> vocabulary
                (some #{'private} (mapcat #(filter symbol? (tree-seq coll? seq %)) where))
                (conj [(list 'private '?v) '[?v :var/id ?id] [(list 'contains? (privates g) '?id)]]))]
    (into #{} (map #(zipmap attrs %)) (ask q rules))))
