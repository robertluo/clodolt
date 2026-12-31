(ns robertluo.clodolt.affected
  "What differs between two graphs of a project, and what depends on it (see
  docs/data-model.md, What a change affects).

  How a unit differs:
    :added :removed
    :renamed    its var has another name or namespace, its namespace another
                name
    :arguments  what its callers must pass: arities, destructured keys, a
                record's fields; not the names of positional arguments
    :body       anything else it does
    :examples   what its metadata gives as examples of it
    :requires   the namespaces its ns form asks for by hand
    :text       only how it reads: docs, comments, spelling
  A rename, examples and a text reach no further: every use follows the first,
  none sees the others. The rest reach what uses the unit's vars, and what uses
  that, and so on."
  (:require [clojure.set :as set]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.definition :as definition]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.mentions :as mentions]
            [robertluo.clodolt.syntax :as syntax]))

;; ---------------------------------------------------------------------------
;; A unit

(defn- nodes-of [unit] (mapcat #(tree-seq :children :children %) (:items unit)))

(defn- read-as
  "The items of `unit` as they read, but for where an ns form prints its
  requires: those are compared apart, and most only follow the code."
  [unit]
  (letfn [(kept [node] (cond-> node
                         (:children node) (update :children #(into [] (comp (remove (comp #{:requires} :tag)) (map kept)) %))))]
    (cond->> (:items unit) (= :ns (:kind unit)) (mapv kept))))

(defn said
  "`node` without what only says how it reads; nil when that is all it is."
  [node]
  (when-not (#{:comment :doc :uneval} (:tag node))
    (cond-> (dissoc node :spelling)
      (:children node) (assoc :children (into [] (keep said) (:children node))))))

(defn- parameters
  "What parameter vector `v` asks of a caller: how many, and the shape of what
  is taken apart; with `names?`, the names too."
  [names? v]
  (for [p (map syntax/strip-meta (syntax/code-children v))]
    (cond (or names? (not= :symbol (:tag p))) (said p)
          (= "&" (:value p)) :rest
          :else :one)))

(defn- arities
  "The parameter vectors in `forms`, what follows a function's name."
  [names? forms]
  (let [forms (map syntax/strip-meta forms)
        vectors (fn [xs] (filter #(= :vector (:tag %)) xs))]
    (set (map (partial parameters names?)
              (or (seq (take 1 (vectors forms)))
                  (for [f forms :when (= :list (:tag f))
                        :let [a (some-> (first (syntax/code-children f)) syntax/strip-meta)]
                        :when (= :vector (:tag a))]
                    a))))))

(defn- passed
  "What the callers of what `form` defines must pass, or nil when it is no
  definition known to take arguments."
  [g form]
  (let [[_ _ & more] (when form (syntax/code-children form))]
    (case (definition/name-of-head g form)
      ("defn" "defn-" "defmacro" "definline") (arities false more)
      ("defrecord" "deftype") (arities true more)
      "defprotocol" (set (for [m more :when (= :list (:tag m))
                               :let [[n & ps] (syntax/code-children m)]]
                           [(:target-var (syntax/strip-meta n))
                            (set (for [p (map syntax/strip-meta ps) :when (= :vector (:tag p))] (parameters false p)))]))
      nil)))

(defn- arguments
  "`passed` of what `unit` is about; of a conditional, by what its branches define."
  [g unit]
  (let [form (definition/anchor unit)]
    (if (= :reader-macro (:tag form))
      (not-empty (into #{} (keep (fn [{:keys [var items on]}] (when-let [ps (passed g (first items))] [var on ps]))) (definition/beside g unit)))
      (passed g form))))

(defn- asked-requires
  "The requires of namespace `ns` that its code does not account for."
  [g ns]
  (set (remove #(= :derived (get-in % [:edge :origin])) (get-in g [:requires ns]))))

(defn- how
  "How unit `b` of graph `after` differs from `a`, its like in `before`; nil
  when it does not."
  [before after a b]
  (cond
    (nil? a) #{:added}
    (nil? b) #{:removed}
    :else
    (let [called (fn [g u] (if (= :ns (:kind u))
                             (get-in g [:namespaces (:ns u) :name])
                             (when (= :def (:kind u)) (select-keys (get-in g [:vars (:var u)]) [:ns :name]))))
          ;; a declare around the form says nothing but that something comes later
          code (fn [g u] (let [form (definition/anchor u)]
                           (into [] (comp (remove #(and (not (identical? % form)) (= "declare" (definition/name-of-head g %)))) (keep said)) (read-as (definition/itself g u)))))
          examples (fn [g u] (some-> (definition/examples g u) said))
          reads? (not= (read-as a) (read-as b))
          args? (not= (arguments before a) (arguments after b))
          code? (and reads? (not= (code before a) (code after b)))
          hows (cond-> #{}
                 (not= (called before a) (called after b)) (conj :renamed)
                 args? (conj :arguments)
                 (and code? (not args?)) (conj :body)
                 (and reads? (not= (examples before a) (examples after b))) (conj :examples)
                 (and (= :ns (:kind b)) (not= (asked-requires before (:ns a)) (asked-requires after (:ns b)))) (conj :requires))]
      (cond (seq hows) hows
            reads? #{:text}))))

;; ---------------------------------------------------------------------------
;; A graph

(defn- placed
  "The units of `g` that are in its files, by id, in order; the versions a
  conflict holds are not."
  [g]
  (for [f (sort-by :path (vals (:files g))), uid (:units f), :let [u (get-in g [:units uid])] :when u] u))

(defn- references
  "The vars unit `u` refers to, on any platform, once per reference."
  [u]
  (mapcat graph/named (filter #(= :reference (:role %)) (nodes-of u))))

(defn uses
  "The vars unit `u` refers to, or was expanded by."
  [u]
  (into (set (:macros u)) (references u)))

(defn provided
  "Of graph `g`: {unit-id {:own vars :part vars}}, what depends on a unit being
  what uses these: the vars it defines, and those it is a part of, the
  multimethod of a method, the methods of a protocol it implements."
  [g]
  (let [own (reduce (fn [m [id v]] (cond-> m (:unit v) (update (:unit v) (fnil conj #{}) id))) {} (:vars g))
        units (placed g)
        protocols (into {} (for [u units :when (definition/defined-with? g u #{"defprotocol"})] [(:var u) (own (:id u))]))]
    (into {} (for [u units]
               [(:id u) {:own (own (:id u) #{})
                         :part (cond
                                 (= :method (:kind u)) #{(:var u)}
                                 (or (= :extend (:kind u)) (definition/defined-with? g u #{"defrecord" "deftype"}))
                                 (into #{} (mapcat protocols) (uses u))
                                 :else #{})}]))))

(defn entry
  "What names unit `u` of `g`: `:in`, the API's id of it, its `:name` and
  `:file`."
  [g u]
  (let [path (get-in g [:files (:file u) :path])
        ns-name (fn [id] (get-in g [:namespaces id :name]))
        v (get-in g [:vars (:var u)])]
    {:in (case (:kind u)
           :ns {:ns/id (:ns u)}
           :def {:definition/id (:id u)}
           :method {:method/id (:id u)}
           :extend {:extension/id (:id u)}
           {:file/path path})
     :name (cond v (str (ns-name (:ns v)) "/" (:name v))
                 (= :ns (:kind u)) (ns-name (:ns u))
                 :else path)
     :file path}))

(defn- assets-changed [before after]
  (for [path (sort (set (mapcat (comp keys :assets) [before after])))
        :let [[a b] (map #(get-in % [:assets path]) [before after])]
        :when (not (and a b
                        (= (boolean (:executable? a)) (boolean (:executable? b)))
                        (java.util.Arrays/equals ^bytes (:content a) ^bytes (:content b))))]
    {:in {:asset/path path} :name path :file path
     :how (cond (nil? a) #{:added} (nil? b) #{:removed} :else #{:body})}))

(defn- decisions-changed [before after]
  (for [id (sort (set (mapcat (comp keys :decisions) [before after])))
        :let [[a b] (map #(get-in % [:decisions id]) [before after])]
        :when (not= a b)]
    {:in {:decision/id id} :name (:name (or b a)) :file decisions/path
     :how (cond (nil? a) #{:added} (nil? b) #{:removed}
                (= (dissoc a :name) (dissoc b :name)) #{:renamed}
                :else #{:body})}))

(defn- platforms-changed [before after]
  (for [n (platforms/of-both before after)
        :let [[a b] (map #(get-in % [:platforms n]) [before after])]
        :when (not= a b)]
    {:in {:platform/name n} :name (str n) :file platforms/path
     :how (cond (nil? a) #{:added} (nil? b) #{:removed} :else #{:body})}))

(defn- to-reread
  "What of `after` is about something whose doing changed, by `does`, [[unit how]],
  or that is gone: its `:decisions`, and `:entities` of the project's kinds."
  [before after does]
  (let [vars-of (fn [g] (reduce (fn [m [id v]] (cond-> m (:unit v) (update (:unit v) (fnil conj #{}) [:var id]))) {} (:vars g)))
        by-unit (map vars-of [before after])
        touched (into #{} (for [[u _] does, link (concat (mapcat #(% (:id u)) by-unit)
                                                          (keep (fn [g] (when-let [n (get-in g [:files (:file u) :ns])] [:ns n])) [before after]))]
                            link))]
    {:entities (mentions/to-reread before after (into #{} (map (fn [[k id]] {(if (= :var k) :var/id :ns/id) id})) touched))
     :decisions
     (vec (for [{:keys [id name why about]} (sort-by :name (vals (:decisions after)))
          :let [was (get-in before [:decisions id :about])
                gone (when was (remove (partial decisions/there? after) was))
                hit (concat (map (partial decisions/name-of after) (filter touched about))
                            (map (partial decisions/name-of before) gone))]
          ;; one written here was written knowing
          :when (and was (seq hit))]
      {:in {:decision/id id} :name name :why why :about (vec (sort (distinct (map str hit))))}))}))

(defn- to-run?
  "Whether `unit` of `g` is a test that runs somewhere: on a platform the project is
  for. One in a file of ClojureScript is told of all the same, declared or not."
  [g {:keys [file] :as unit}]
  (let [{:keys [path dialect]} (get-in g [:files file])]
    (and (definition/test? g unit)
         (or (= :cljs dialect) (boolean (seq (platforms/running g path (definition/read-on g unit))))))))

(defn affected
  "What graph `after` has different from graph `before`, and what in `after`
  depends on it, as far as references tell:

    :changed  [{:in :name :file :how}], definitions, namespaces and other files
    :direct   [{:in :name :file :uses}], what uses one of those itself, `:uses`
              being their names; it may have changed too
    :reached  [{:in :name :file}], what uses those, and so on
    :tests    the names of the namespaces of tests among all of these, those that
              run on a platform the project is for
    :decisions [{:in :name :why :about}], those about something whose doing
              changed, `:about` naming it: whether they still hold is to be
              read again
    :entities [{:in :kind :name :about}], those of the project's own kinds,
              sections of its docs say, that refer to such a thing"
  [before after]
  (let [was (into {} (map (juxt :id identity)) (placed before))
        units (placed after)
        is (into {} (map (juxt :id identity)) units)
        changed (concat (for [u units :let [h (how before after (was (:id u)) u)] :when h] [u h])
                        (for [u (placed before) :when (not (is (:id u)))] [u #{:removed}]))
        does (remove (fn [[_ h]] (empty? (disj h :renamed :examples :text))) changed)
        [before-has after-has] (map provided [before after])
        ;; var -> the units changed that it depends on
        seeds (reduce (fn [m [v uid]] (update m v (fnil conj #{}) uid))
                      {}
                      (for [[u h] does
                            has (map #(get % (:id u)) [before-has after-has])
                            ;; what is new has no use yet but by what is new, too
                            v (concat (:part has) (when-not (h :added) (:own has)))
                            :when (get-in after [:vars v])]
                        [v (:id u)]))
        users (reduce (fn [m [v uid]] (update m v (fnil conj #{}) uid))
                      {}
                      (for [u units, v (uses (definition/itself after u))] [v (:id u)]))
        direct (reduce (fn [m [uid of]] (update m uid (fnil into #{}) of))
                       {}
                       (for [[v of] seeds, uid (users v) :let [others (disj of uid)] :when (seq others)] [uid others]))
        reached (loop [seen (set (keys direct)) todo (vec seen)]
                  (if-let [uid (peek todo)]
                    (let [{:keys [own part]} (after-has uid)
                          more (remove seen (mapcat users (set/union own part)))]
                      (recur (into seen more) (into (pop todo) (distinct) more)))
                    seen))
        ;; what only its examples depend on it by reaches a unit, and no further
        examples (for [u units :let [node (definition/examples after u)] :when node] [(:id u) (disj (set (references {:items [node]})) (:var u))])
        moved (into #{} (mapcat (comp (fn [{:keys [own part]}] (concat own part)) after-has)) reached)
        direct (reduce (fn [m [uid vars]] (let [of (disj (into #{} (mapcat seeds) vars) uid)] (cond-> m (seq of) (update uid (fnil into #{}) of))))
                       direct examples)
        reached (into reached (for [[uid vars] examples :when (or (direct uid) (some moved vars))] uid))
        name-of (fn [uid] (if-let [u (is uid)] (:name (entry after u)) (:name (entry before (was uid)))))
        ns-of (fn [uid] (get-in after [:files (:file (is uid)) :ns]))
        runs (into (set (keep (comp ns-of :id first) does)) (keep ns-of) reached)]
    (merge
     (to-reread before after does)
    {:changed (into (vec (for [[u h] changed] (assoc (entry (if (h :removed) before after) u) :how h)))
                    (concat (assets-changed before after) (decisions-changed before after) (platforms-changed before after)))
     :direct (vec (for [u units :let [of (direct (:id u))] :when of]
                    (assoc (entry after u) :uses (vec (sort (set (map name-of of)))))))
     :reached (vec (for [u units :when (and (reached (:id u)) (not (direct (:id u))))] (entry after u)))
     :tests (vec (sort (set (for [u units :let [ns (ns-of (:id u))]
                                  :when (and (runs ns) (some (partial to-run? after) (cons u (definition/beside after u))))]
                              (get-in after [:namespaces ns :name])))))})))

;; ---------------------------------------------------------------------------
;; Two sides

(defn- does-other
  "How `b` of graph `after` does other than `a` of `before`: what `how`
  answers, of :arguments and :body; nil when both do the same."
  [before after a b]
  (when (and a b (not (identical? a b)))
    (not-empty (set/intersection #{:arguments :body} (or (how before after a b) #{})))))

(defn stale-uses
  "What merging graphs `ours` and `theirs`, from their merge base `base`, does
  not tell of, being no conflict: uses one side added of what the other
  changed, so written for what it was. Answers [{:in :name :file :side :uses
  [{:in :name :how}]}], `:side` (:ours or :theirs) being who added the uses.
  With `merged`, what was made of the merge, only those of which neither the
  user nor the used was touched since."
  [base ours theirs merged]
  (let [by-id (fn [g] (into {} (map (juxt :id identity)) (placed g)))
        was (by-id base)
        now (some-> merged by-id)
        kept? (fn [g u] (or (nil? now)
                            (when-let [m (now (:id u))] (not (does-other g merged u m)))))
        side (fn [who user changer]
               (let [mine (by-id user)
                     changed (into {} (for [u (placed changer)
                                            :let [h (does-other base changer (was (:id u)) u)]
                                            ;; changed here too, it is a conflict, or the same
                                            :when (and h (not (does-other base user (was (:id u)) (mine (:id u)))) (kept? changer u))]
                                        [(:id u) (assoc (select-keys (entry changer u) [:in :name]) :how h)]))]
                 (when (seq changed)
                   (for [u (placed user)
                         :let [old (was (:id u))]
                         :when (and (not= (:items u) (:items old)) (kept? user u))
                         :let [before (frequencies (references old))
                               new (distinct (for [[v n] (frequencies (references u))
                                                   :when (> n (before v 0))
                                                   :let [uid (get-in base [:vars v :unit])]
                                                   :when (and (not= uid (:id u)) (changed uid))]
                                               (changed uid)))]
                         :when (seq new)]
                     (assoc (if merged (entry merged (now (:id u))) (entry user u))
                            :side who :uses (vec (sort-by :name new)))))))]
    (vec (concat (side :ours ours theirs) (side :theirs theirs ours)))))

;; ---------------------------------------------------------------------------
;; A change, and what is under it

(defn same?
  "Whether units `a` and `b` do the same, `g` naming what they refer to."
  [g a b]
  (boolean (and a b (not (does-other g g a b)))))

(defn done-in
  "The ids of the units of graph `g`, a change's, that are not as in `under`,
  what it sits on."
  [under g]
  (let [was (into #{} (map :id) (placed under))]
    (set (for [{:keys [id items]} (placed g)
               :when (not (and (was id) (= items (get-in under [:units id :items]))))]
           id))))

(defn around
  "The ids of the units that matter to whether what a change did in units `ids`
  of its graph `g` was written for what is `under` it: those, what they
  use, and what uses them there."
  [under g ids]
  (let [defined (into #{} (keep (fn [[v {:keys [unit]}]] (when (ids unit) v))) (:vars g))]
    (into (set ids)
          (concat (for [id ids, v (references (get-in g [:units id])) :let [uid (get-in g [:vars v :unit])] :when uid] uid)
                  (for [u (placed under) :when (some defined (references u))] (:id u))))))

(defn stale-since
  "`stale-uses` of a rebase: what a change did in units `ids` of its graph `g`,
  written when what is `under` it had `then` ({unit-id unit}) for those
  `around` them. `:theirs` is the change."
  [under g ids around then]
  (let [units (:units under)
        base (assoc under :units (merge (apply dissoc units around) then))
        ;; what it did, on what there was
        did (assoc g :units (merge (:units base) (select-keys (:units g) ids)))]
    (stale-uses base under did g)))
