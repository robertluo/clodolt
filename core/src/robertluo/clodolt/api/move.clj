(ns robertluo.clodolt.api.move
  "Moving a definition to another namespace (docs/api.md, Definitions): a pure
  function from a graph to a graph, as the writes of `api.edit` are.

  What refers to a var does so by its id, so nothing that uses it changes but
  how the use is spelled, and the requires that takes. What a move cannot keep
  the meaning of is refused, with what is in its way: a private var on the
  other side, a circular dependency, a name taken, an order of definitions,
  a symbol that may or may not name the var."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [robertluo.clodolt.api.code :as code]
            [robertluo.clodolt.api.edit :as edit]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.view :as view]))

(def ^:private cores #{"clojure.core" "cljs.core"})

(defn- ns-name-of [g id] (get-in g [:namespaces id :name]))
(defn- ns-of [g u] (get-in g [:files (:file u) :ns]))
(defn- full-name [g v] (str (ns-name-of g (get-in g [:vars v :ns])) "/" (get-in g [:vars v :name])))
(defn- names [xs] (str/join ", " (sort (distinct xs))))

(defn- unit-name [g u]
  (cond (:var u) (full-name g (:var u))
        (:ns u) (ns-name-of g (:ns u))
        :else (get-in g [:files (:file u) :path])))

;; ---------------------------------------------------------------------------
;; Walking units

(defn- walk
  "`items` with `f` applied to each node, parents first: `(f node where)`,
  `where` holding :text? inside a docstring or a comment, :var? right
  under a #', :on, those of platforms `on` that read it, and :idle? in code that
  never runs, as graph `g` has it."
  ([items f] (walk nil nil items f))
  ([g on items f]
   (let [go (fn go [where n]
              (let [n (f n where)
                    head (when (= :list (:tag n)) (first (syntax/code-children n)))
                    under {:idle? (or (:idle? where) (= :uneval (:tag n)) (boolean (and g head (edit/never-runs? g (:target-var head)))))
                           :text? (or (:text? where) (contains? #{:doc :comment} (:tag n))) :var? (= :var (:tag n)) :on (:on where)}
                    [t l :as kids] (:children n)]
                (cond
                  (nil? kids) n
                  (and (= :reader-macro (:tag n)) (#{"?" "?@"} (:value t)))
                  (assoc n :children [t (assoc l :children (mapv #(go (assoc under :on %1) %2) (branches/standing (:on where) (:children l)) (:children l)))])
                  :else (assoc n :children (mapv (partial go under) kids)))))]
     (mapv (partial go {:on on}) items))))

(defn- references
  "The references in `items` to vars, on any platform: [{:var :text? :var?}]."
  [items]
  (let [acc (volatile! [])]
    (walk items (fn [n where]
                  (when (= :reference (:role n))
                    (vswap! acc into (map #(assoc where :var %)) (graph/named n)))
                  n))
    @acc))

(defn- used-by
  "The vars the code of `items` uses, docs and comments aside."
  [items]
  (set (map :var (remove :text? (references items)))))

(defn- head-name [g form] (let [h (first (syntax/code-children form))]
                            (if-let [v (:target-var h)] (get-in g [:vars v :name]) (:value h))))

(defn- declare? [g item] (and (= :list (:tag item)) (= "declare" (head-name g item))))

(defn- declared [g item] (when (declare? g item) (used-by (rest (syntax/code-children item)))))

;; ---------------------------------------------------------------------------
;; Declares: they stay with what they are of

(defn- without-items
  "Unit `u` with `f` applied to its items, those it answers nil for gone."
  [{:keys [items anchor] :as u} f]
  (let [kept (map-indexed (fn [i x] [i (f x)]) items)]
    (assoc u
           :items (vec (keep second kept))
           :anchor (when anchor (count (filter (fn [[i x]] (and (< i anchor) x)) kept))))))

(defn- undeclared
  "Graph `g` with no declare of `vars` in file `file-id`."
  [g file-id vars]
  (reduce (fn [g uid]
            (let [u (get-in g [:units uid])
                  u2 (without-items u (fn [item]
                                        (if-not (some vars (declared g item))
                                          item
                                          (let [[h & more] (:children item)
                                                left (remove #(vars (:target-var %)) more)]
                                            (when (seq (remove #(= :comment (:tag %)) left))
                                              (assoc item :children (vec (cons h left))))))))]
              (if (empty? (:items u2))
                (-> g (update :units dissoc uid)
                    (update-in [:files file-id :units] #(vec (remove #{uid} %))))
                (assoc-in g [:units uid] u2))))
          g (get-in g [:files file-id :units])))

(defn- leaving-declares
  "Graph `g` with the declares attached to unit `uid` given to its
  namespace's form instead."
  [g uid]
  (let [u (get-in g [:units uid])
        form (nth (:items u) (:anchor u))
        declares (filter #(and (not (identical? % form)) (declare? g %)) (:items u))
        ns-unit (some #(when (= :ns (get-in g [:units % :kind])) %) (get-in g [:files (:file u) :units]))]
    (if (empty? declares)
      g
      (-> g
          (assoc-in [:units uid] (without-items u #(when-not (some (partial identical? %) declares) %)))
          (update-in [:units ns-unit :items] into declares)))))

;; ---------------------------------------------------------------------------
;; What is refused before anything is done

(defn- check-kind! [g u]
  (when (#{"defrecord" "deftype" "definterface"} (head-name g (nth (:items u) (:anchor u))))
    (edit/refuse (str (unit-name g u) " is a class too, named after its namespace: a type is not moved yet"))))

(defn- check-names!
  "Refuses a name that namespace `to` has already, its own or referred."
  [g vars to]
  (let [taken (into {} (concat (for [v (vals (:vars g)) :when (= to (:ns v))] [(:name v) (:id v)])
                               (for [{:keys [edge]} (get-in g [:requires to])
                                     r (concat (:refers edge)
                                               (when (:refer-all? edge)
                                                 (for [v (vals (:vars g)) :when (= (:target edge) (:ns v))] (:id v))))]
                                 (if (string? r) [r r] [(get-in g [:vars r :name]) r]))))
        clash (for [v vars :let [nm (get-in g [:vars v :name]) t (taken nm)] :when (and t (not (vars t)))] nm)]
    (when (seq clash)
      (edit/refuse (str (ns-name-of g to) " has a " (names clash) " already")))))

(defn- check-symbols!
  "Refuses symbols that text would take for a var, and that the graph does
  not know to be one: in a macro it cannot see into, a use of the var and a
  local of its name look alike."
  [g u vars]
  (let [moved (set (map #(full-name g %) vars))
        from (ns-name-of g (ns-of g u))
        bare (set (map #(get-in g [:vars % :name]) vars))
        ;; reading every unit as text is slow, and few hold such a symbol
        may? (fn [x] (some #(and (= :symbol (:tag %)) (not (:role %)) (bare (:name %)))
                           (mapcat #(tree-seq :children :children %) (:items x))))
        in (fn [x pred]
             (for [{:keys [symbol var]} (code/unknown g x) :when (pred symbol var)]
               (str symbol " in " (unit-name g x))))
        doubtful (concat (in u (fn [_ var] (not (cores (first (str/split var #"/" 2))))))
                         (mapcat (fn [x] (when (and (not= (:id x) (:id u)) (ns-of g x) (may? x))
                                           ;; its full name can be nothing else: it is rewritten
                                           (in x (fn [symbol var] (and (moved var) (not (str/starts-with? symbol (str from "/"))))))))
                                 (vals (:units g))))]
    (when (seq doubtful)
      (edit/refuse (str "Not known to be a var or a local, inside a macro that is not understood: " (names doubtful)
                        ". Write each with its namespace's full name, or rename the local")))))

;; ---------------------------------------------------------------------------
;; Classes

(defn- imports
  "The classes the ns form of `ns-id` imports: {simple-name package}."
  [g ns-id]
  (let [u (some #(when (and (= :ns (:kind %)) (= ns-id (:ns %))) %) (vals (:units g)))]
    (into {} (for [clause (some-> (:anchor u) (->> (nth (:items u))) :children)
                   :when (and (= :list (:tag clause)) (= ":import" (:value (first (:children clause)))))
                   spec (rest (syntax/code-children clause))
                   entry (if (= :symbol (:tag spec))
                           (let [i (str/last-index-of (:value spec) ".")]
                             (when i [[(subs (:value spec) (inc i)) (subs (:value spec) 0 i)]]))
                           (let [[p & cs] (syntax/code-children spec)] (for [c cs] [(:value c) (:value p)])))]
               entry))))

(defn- classes-named
  "The names in `items` that may be a class's: `File`, `File.`, `File/sep`."
  [items]
  (let [acc (volatile! #{})]
    (walk items (fn [n _]
                  (when (and (= :symbol (:tag n)) (not (:role n)))
                    (vswap! acc conj (or (:ns n) (str/replace (str (:value n)) #"\.$" ""))))
                  n))
    @acc))

(defn- import-classes
  "Graph `g` with namespace `to` importing the classes unit `u` names that its
  namespace `from` imports."
  [g u from to]
  (let [there (imports g from)
        here (imports g to)
        named (classes-named (:items u))
        types (for [x (vals (:units g))
                    :when (and (= :def (:kind x)) (= from (ns-of g x))
                               (#{"defrecord" "deftype" "definterface"} (head-name g (nth (:items x) (:anchor x)))))
                    :let [nm (get-in g [:vars (:var x) :name])]
                    :when (or (named nm) ((used-by (:items u)) (:var x)))]
                nm)
        wanted (select-keys there named)
        clash (for [[c p] wanted :when (and (here c) (not= p (here c)))] c)
        missing (remove (fn [[c _]] (here c)) wanted)
        sym (fn [s] {:tag :symbol :value s :name s})]
    (when (seq types)
      (edit/refuse (str (unit-name g u) " uses the class of a type its namespace defines: " (names types))))
    (when (seq clash)
      (edit/refuse (str (ns-name-of g to) " imports another class named " (names clash))))
    (if (empty? missing)
      g
      (let [uid (some (fn [[id x]] (when (and (= :ns (:kind x)) (= to (:ns x))) id)) (:units g))
            clause {:tag :list
                    :children (into [{:tag :keyword :value ":import" :name "import"}]
                                    (for [[p cs] (sort-by key (group-by val missing))]
                                      {:tag :list :children (into [(sym p)] (map sym) (sort (map key cs)))}))}]
        (update-in g [:units uid :items (get-in g [:units uid :anchor]) :children] conj clause)))))

;; ---------------------------------------------------------------------------
;; Spelling

(defn- edge-index [g ns-id target]
  (requires/index-to (get-in g [:requires ns-id]) target))

(defn- edge-to [g ns-id target] (when-let [i (edge-index g ns-id target)] (get-in g [:requires ns-id i :edge])))

(defn- like-edge!
  "Namespace `to` requiring `target` as `edge`, another namespace's, does:
  under its alias, unless that is taken or it has one."
  [g* to target {:keys [alias alias-kind extra] :as edge}]
  (let [g @g*
        i (edge-index g to target)
        free? (and alias (not-any? #(and (= alias (:alias %)) (branches/meet? edge %)) (keep :edge (get-in g [:requires to]))))
        named (when free? {:alias alias :alias-kind (or alias-kind :as)})]
    (cond
      (nil? i) (vswap! g* update-in [:requires to] (fnil conj [])
                       {:edge (cond-> (merge {:target target :origin :derived} named (select-keys edge [:on :unless])) extra (assoc :extra extra))})
      (nil? (:alias (edge-to g to target))) (vswap! g* update-in [:requires to i :edge] merge named)
      ;; an :as-alias loads nothing
      (and (= :as alias-kind) (= :as-alias (:alias-kind (edge-to g to target))))
      (vswap! g* assoc-in [:requires to i :edge :alias-kind] :as))))

(defn- referable?
  "Whether namespace `ns-id` can refer `var` by its bare name on platforms `on`."
  [g ns-id on var]
  (let [nm (get-in g [:vars var :name])
        clashes? (fn [r] (and (not= var r) (= nm (if (string? r) r (get-in g [:vars r :name])))))]
    (and (not-any? #(and (= ns-id (:ns %)) (= nm (:name %))) (vals (:vars g)))
         (not-any? (fn [{:keys [edge]}] (and edge (some (partial branches/holds? edge) on) (some clashes? (:refers edge))))
                   (get-in g [:requires ns-id])))))

(defn- refer!
  "How `var` is spelled in `ns-id` when it is to be referred there on platforms `on`."
  [g* ns-id on var]
  (let [g @g*]
    (cond
      (:refer-all? (edge-to g ns-id (get-in g [:vars var :ns]))) :refer
      (referable? g ns-id on var) (edit/spell! g* ns-id {:var-id var :spelling :refer :on on})
      :else (edit/spell! g* ns-id {:var-id var :spelling :alias :on on}))))

(defn- respelled!
  "Reference `n`, read in `ns-id` on platforms `on`, spelled as it was or as what it
  names now needs."
  [g* ns-id on {:keys [target-var targets spelling] :as n}]
  (cond
    ;; the ones elsewhere are referred by requires of their own
    (seq targets) (edit/spell-node! g* ns-id on n (if (#{:alias :qualified} spelling) spelling
                                                    (when (every? #(referable? @g* ns-id [%] (graph/named-on n %)) on) :refer)))
    (= ns-id (get-in @g* [:vars target-var :ns])) (assoc n :spelling :same-ns)
    (= :refer spelling) (assoc n :spelling (refer! g* ns-id on target-var))
    :else (assoc n :spelling (edit/spell! g* ns-id {:var-id target-var :spelling (when (not= :same-ns spelling) spelling) :on on}))))

(defn- respell-uses
  "The items of a unit of `ns-id` that stays, its references to `vars` spelled
  as they are to be, now that those are elsewhere than in namespace `from`."
  [g* ns-id from vars items]
  (let [spell (fn [text?]
                (fn [{:keys [spelling] :as n} {:keys [on idle?] :as where}]
                  (let [was-of #(let [v (graph/named-on n %)] (if (some #{v} vars) from (get-in @g* [:vars v :ns])))]
                    (cond
                      (not (and (= :reference (:role n)) (some vars (graph/named n)) (= text? (boolean (:text? where))))) n
                      text? (assoc n :spelling (edit/link-spelling @g* ns-id (:target-var n) spelling))
                      (and idle? (not= from ns-id) (edit/unasked? @g* ns-id was-of on spelling)) n
                      :else (respelled! g* ns-id (cond->> on idle? (edit/held-on @g* ns-id was-of)) n)))))
        on (edit/platforms @g* ns-id)]
    ;; text last: it is spelled by the requires that code made
    (as-> items $ (walk @g* on $ (spell false)) (walk @g* on $ (spell true)))))

(defn- respell-moved
  "The items of the unit moved from namespace `from` to `to`, saying there what
  they said in `before`, the graph it was in."
  [g* before from to items]
  (let [from-name (ns-name-of before from)
        on (edit/platforms @g* to)
        own? #(and (:auto-resolved? %) (nil? (:ns %)) (not (:role %)))
        spell (fn [text?]
                (fn [n where]
                  (let [{:keys [role tag spelling target-var targets target-ns]} n
                        ;; asked once the requires are there
                        target-of #(or target-ns (get-in @g* [:vars (graph/named-on n %) :ns]))
                        on #(cond->> (:on where) (:idle? where) (edit/held-on @g* to target-of))
                        target (or target-ns (get-in @g* [:vars target-var :ns]))
                        edge (when target (edge-to before from target))]
                    (cond
                      ;; ::k and #::{} are of the namespace they are written in
                      (and (= :keyword tag) (own? n)) (-> (dissoc n :auto-resolved?)
                                                          (assoc :ns from-name :value (str ":" from-name "/" (:name n))))
                      (and (= :map-qualifier tag) (own? n)) (-> (dissoc n :auto-resolved?)
                                                                (assoc :ns from-name :value (str ":" from-name)))
                      (or (not= :reference role) (not= text? (boolean (:text? where)))) n
                      (and target-ns (= :symbol tag)) n
                      target-ns (do (when (and edge (not= to target)) (like-edge! g* to target edge)) n)
                      text? (assoc n :spelling (edit/link-spelling @g* to target-var spelling))
                      (seq targets) (do (doseq [v (graph/named n), :let [t (get-in @g* [:vars v :ns]), edge (edge-to before from t)] :when (and edge (not= to t))]
                                          (like-edge! g* to t edge))
                                        (if (and (:idle? where) (edit/unasked? @g* to target-of (:on where) spelling)) n (respelled! g* to (on) n)))
                      (= to target) (assoc n :spelling :same-ns)
                      (= :core spelling) n
                      (= from target) (assoc n :spelling (edit/spell! g* to {:var-id target-var :on (on)}))
                      ;; written in full, of what nothing here required
                      (nil? edge) (assoc n :spelling :qualified)
                      (= :refer spelling) (assoc n :spelling (refer! g* to (on) target-var))
                      :else (do (like-edge! g* to target edge)
                                (assoc n :spelling (edit/spell! g* to {:var-id target-var :spelling spelling :on (on)})))))))]
    (as-> items $ (walk @g* on $ (spell false)) (walk @g* on $ (spell true)))))

(defn- written-apart
  "Graph `g` with the references of unit `uid` that are written otherwise on another
  platform, two namespaces of one alias having two there, as the conditionals they are read as."
  [g uid]
  (let [ns-id (ns-of g (get-in g [:units uid]))]
    (update-in g [:units uid :items] walk
               (fn [n _] (if (and (= :symbol (:tag n)) (seq (:targets n))) (view/as-read g ns-id n) n)))))

(defn- full-names
  "Items with the full names of vars, where they are no reference (quoted, in
  an EDN file), as they are now: `renamed` is {old new}."
  [items renamed]
  (walk items (fn [n _]
                (if-let [now (when (and (= :symbol (:tag n)) (not (:role n))) (renamed (:value n)))]
                  (assoc n :value now :ns (first (str/split now #"/" 2)))
                  n))))

(defn- move-refers
  "Requires that refer `vars` refer them from where they are, in namespace `to`."
  [g vars to]
  (let [g* (volatile! g)]
    (doseq [[ns-id items] (:requires g), i (range (count items))
            :let [edge (get-in items [i :edge]), refers (:refers edge)
                  moved (filter vars refers)]
            :when (seq moved)]
      (vswap! g* update-in [:requires ns-id i :edge]
              (fn [edge] (let [left (vec (remove vars refers))]
                           (if (seq left) (assoc edge :refers left) (dissoc edge :refers)))))
      (when (not= ns-id to)
        (doseq [v moved] (refer! g* ns-id (filterv (partial branches/holds? edge) (edit/platforms g ns-id)) v))))
    @g*))

;; ---------------------------------------------------------------------------
;; Order, privacy, circles

(defn- place
  "Graph `g` with unit `uid` placed in its file: after `follows`, or else
  before the first that uses it, or last. Refused where something would be
  used before it is defined."
  [g uid vars follows]
  (let [u (get-in g [:units uid])
        file (:file u)
        g (if follows (edit/place g file uid follows) (edit/place g file uid nil))
        others (vec (remove #{uid} (get-in g [:files file :units])))
        items #(get-in g [:units % :items])
        ;; a declare is enough
        there (reduce (fn [m [i x]]
                        (reduce #(update %1 %2 (fnil min i) i) m
                                (concat (shape/defined-vars (get-in g [:units x])) (mapcat #(declared g %) (items x)))))
                      {} (map-indexed vector others))
        needs (->> (used-by (:items u)) (remove vars) (keep #(when-let [i (there %)] [i %])) sort last)
        user (first (keep-indexed (fn [i x] (when (some vars (used-by (items x))) i)) others))
        at (if follows
             (.indexOf ^java.util.List (get-in g [:files file :units]) uid)
             (or user (count others)))
        too-early (fn [what before] (edit/refuse (str what " would be used before it is defined, by " before
                                                      ": reorder " (get-in g [:files file :path]) " first, or declare it")))]
    (when (and needs (<= at (first needs)))
      (too-early (full-name g (second needs)) (unit-name g u)))
    (when (and user (< user at))
      (too-early (unit-name g u) (unit-name g (get-in g [:units (nth others user)]))))
    (assoc-in g [:files file :units] (vec (concat (subvec others 0 at) [uid] (subvec others at))))))

(defn- check-private!
  "Refuses a private var used from another namespace, by the unit moved or of
  it, naming them as they are in `before`. #'a.b/c may."
  [before g uid vars]
  (let [private? (definition/privates g)
        bad (for [x (vals (:units g))
                  {:keys [var text? var?]} (references (:items x))
                  :when (and (not text?) (not var?) (private? var)
                             (or (= uid (:id x)) (vars var))
                             (not= (ns-of g x) (get-in g [:vars var :ns])))]
              (str (full-name before var) ", used by " (unit-name before (get-in before [:units (:id x)]))))]
    (when (seq bad)
      (edit/refuse (str "Private, and its use would be in another namespace: " (str/join "; " (sort (distinct bad))))))))

(defn- loads
  "What each namespace loads: {ns-id #{ns-id}}."
  [g]
  (update-vals (:requires g) (fn [items] (set (keep (fn [{:keys [edge]}] (when (not= :as-alias (:alias-kind edge)) (:target edge))) items)))))

(defn- check-circles! [before after]
  (let [was (loads before)
        now (loads after)
        path (fn [from to]
               (loop [todo [[from]] seen #{from}]
                 (when-let [[p & more] (seq todo)]
                   (if (= to (peek p))
                     p
                     (let [next-ones (remove seen (now (peek p)))]
                       (recur (concat more (map #(conj p %) next-ones)) (into seen next-ones)))))))]
    (doseq [[a bs] now, b (set/difference bs (get was a #{}))]
      (when-let [p (path b a)]
        (edit/refuse (str "Namespaces would depend on each other in a circle: "
                          (str/join " -> " (map #(ns-name-of after %) (cons a p)))))))))

;; ---------------------------------------------------------------------------

(defn definition
  "Graph `g` with definition `id` moved to the file at `path`, after `follows`
  (as in the API) or where what it uses is defined and what uses it is not yet.
  Its var, what is about it and its history stay what they are."
  [g id path follows]
  (let [u (edit/the-unit g id :def)
        file (edit/the-file g path)
        from (ns-of g u)
        to (:ns file)
        vars (set (shape/defined-vars u))
        _ (when-not to (edit/refuse (str path " has no namespace: a definition goes in one")))
        _ (when (not= (:dialect file) (get-in g [:files (:file u) :dialect]))
            (edit/refuse (str path " is not of the dialect the definition is written in")))
        _ (check-kind! g u)
        _ (check-names! g vars to)
        _ (check-symbols! g u vars)
        g1 (-> g (undeclared (:file u) vars) (leaving-declares id) (import-classes u from to))
        moved-names (into {} (for [v vars] [(full-name g v) (str (ns-name-of g to) "/" (get-in g [:vars v :name]))]))
        ;; what is run by its methods keeps being loaded with them
        methods? (some #(and (#{:method :extend} (:kind %)) (vars (:var %)) (= from (ns-of g %))) (vals (:units g)))
        users (for [x (vals (:units g1)) :when (and (not= id (:id x)) (some (comp vars :var) (references (:items x))))] (:id x))
        g2 (-> (reduce #(assoc-in %1 [:vars %2 :ns] to) g1 vars)
               (update-in [:files (:file u) :units] (fn [us] (vec (remove #{id} us))))
               (assoc-in [:units id :file] (:id file))
               (move-refers vars to))
        g* (volatile! g2)
        moved (respell-moved g* g from to (get-in g2 [:units id :items]))
        _ (vswap! g* assoc-in [:units id :items] moved)
        _ (doseq [x users]
            (let [items (respell-uses g* (ns-of g2 (get-in g2 [:units x])) from vars (get-in g2 [:units x :items]))]
              (vswap! g* assoc-in [:units x :items] items)))
        g3 (update @g* :units update-vals #(update % :items full-names moved-names))
        g4 (edit/finish g (place g3 id vars follows)
                        (if methods? (into {} (for [x users :let [n (ns-of g2 (get-in g2 [:units x]))] :when (not= n from)] [n #{from}])) {}))
        ;; bare names that something there would take for another
        g5 (reduce (fn [g x] (update-in g [:units x] #(code/settled g %)))
                   g4 (distinct (concat (get-in g4 [:files (:id file) :units]) users)))
        g6 (reduce written-apart g5 (cons id users))]
    (check-private! g g6 id vars)
    (check-circles! g g6)
    g6))
