(ns robertluo.clodolt.clojure.sync
  "Reconciles the graph built from an edited view with the base graph the view
  was exported from: what is the same keeps its id, renames are inferred, and
  units whose text was not edited are kept as stored. See docs/data-model.md,
  Editing through the file view.

  `reconcile` answers the graph to store and a report, or throws when the
  edit deletes a var that is still used."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.idle :as idle]
            [robertluo.clodolt.clojure.twins :as twins]
            [robertluo.clodolt.clojure.view :as view]))

;; ---------------------------------------------------------------------------
;; Helpers

(defn- nodes-of [unit] (mapcat #(tree-seq :children :children %) (:items unit)))

(defn- one-to-one
  "Keeps the pairs [a b] in which a and b each occur once."
  [pairs]
  (let [pairs (distinct pairs)
        as (frequencies (map first pairs))
        bs (frequencies (map second pairs))]
    (into {} (filter (fn [[a b]] (and (= 1 (as a)) (= 1 (bs b))))) pairs)))

(defn- qualified [g var-id]
  (let [v (get-in g [:vars var-id])]
    (str (get-in g [:namespaces (:ns v) :name]) "/" (:name v))))

;; ---------------------------------------------------------------------------
;; Namespaces and files

(defn- moved
  "{b a} of the namespaces `as` and `bs`, {id {:file its-file's-name :defines names}},
  that are the same in another place: they define mostly the same, more so than any
  other two of them do, those with files of one name before others."
  {:examples {[{1 {:file "u.clj" :defines #{"a" "b" "c"}}, 2 {:file "v.clj" :defines #{"d" "e"}}}
               {3 {:file "w.clj" :defines #{"a" "b" "x"}}, 4 {:file "v.clj" :defines #{"d" "e"}}}] {3 1, 4 2}
              [{1 {:file "u.clj" :defines #{"a" "b"}}, 2 {:file "u.cljs" :defines #{"a" "b"}}}
               {3 {:file "u.cljs" :defines #{"a" "b"}}, 4 {:file "u.clj" :defines #{"a" "b"}}}] {3 2, 4 1}
              [{1 {:file "u.clj" :defines #{"a" "b"}}, 2 {:file "u.clj" :defines #{"a" "b"}}}
               {3 {:file "u.clj" :defines #{"a" "b"}}}] {}
              [{1 {:file "u.clj" :defines #{"-main"}}} {2 {:file "v.clj" :defines #{"-main"}}}] {}
              [{1 {:file "u.clj" :defines #{}}} {2 {:file "u.clj" :defines #{}}}] {}}}
  [as bs]
  (let [likeness (fn [a b]
                   (let [same-file? (= (:file a) (:file b))
                         shared (count (filter (:defines a) (:defines b)))
                         part (/ (* 2 shared) (max 1 (+ (count (:defines a)) (count (:defines b)))))]
                     (when (and (<= 3/5 part) (or same-file? (< 1 shared)))
                       [part (if same-file? 1 0)])))
        pairs (for [[i a] as, [j b] bs :let [l (likeness a b)] :when l] [i j l])
        ;; that of `side` most like each of the other, if it is one
        best (fn [side other]
               (into {} (for [[k ps] (group-by other pairs)
                              :let [[[p l] [_ l2]] (sort-by second #(compare %2 %1) (map (juxt side peek) ps))]
                              :when (not= l l2)]
                          [k p])))
        for-b (best first second), for-a (best second first)]
    (into {} (filter (fn [[b a]] (= b (for-a a)))) for-b)))

(defn- by-definitions
  "Those of the namespaces of `g` with a file that `which` picks, as `moved` takes them."
  [g which]
  (let [defined (reduce (fn [m v] (if (:external? v) m (update m (:ns v) (fnil conj #{}) (:name v)))) {} (vals (:vars g)))]
    (into {} (for [[id path] (twins/homes g) :when (which id)]
               [id {:file (last (str/split path #"/")) :defines (get defined id #{})}]))))

(defn- match-namespaces
  "{new-ns-id old-ns-id}: by name (`twins/matching`), a namespace renamed in a
  file that kept its path, and one that is elsewhere under another name (`moved`)."
  [old new]
  (let [by-name (twins/matching old new)
        kept (set (vals by-name))
        old-files (into {} (map (juxt :path identity)) (vals (:files old)))
        renames (for [f (vals (:files new))
                      :let [of (old-files (:path f))]
                      :when (and of (:ns f) (:ns of))
                      :when (and (not (by-name (:ns f))) (not (kept (:ns of))))]
                  [(:ns f) (:ns of)])
        in-place (merge by-name (one-to-one renames))]
    (merge in-place (moved (by-definitions old (complement (set (vals in-place))))
                           (by-definitions new (complement in-place))))))

(defn- match-files
  "{new-file-id old-file-id}: by path, and a file moved with its namespace."
  [old new ns-map]
  (let [old-by-path (into {} (map (juxt :path :id)) (vals (:files old)))
        new-paths (set (map :path (vals (:files new))))
        by-path (into {} (keep (fn [{:keys [id path]}] (when-let [o (old-by-path path)] [id o])))
                      (vals (:files new)))
        gone (remove #(new-paths (:path %)) (vals (:files old)))
        moved (for [f (vals (:files new))
                    :when (and (not (old-by-path (:path f))) (:ns f))
                    of gone
                    :when (= (get ns-map (:ns f)) (:ns of))]
                [(:id f) (:id of)])]
    (merge by-path (one-to-one moved))))

;; ---------------------------------------------------------------------------
;; Units

(defn- unit-keys
  "Each unit of `g` with a key under which it matches its counterpart, ids
  translated by `ids`: a var's or namespace's unit anywhere; other units by
  kind, target and order within their file."
  [g ids]
  (for [f (vals (:files g))
        [k us] (group-by (fn [u] (let [target (or (some->> (:var u) (ids :var)) (some->> (:ns u) (ids :ns)))]
                                   (if (and target (#{:def :ns} (:kind u)))
                                     [(:kind u) target]
                                     [(:kind u) target (ids :file (:id f))])))
                         (map #(get-in g [:units %]) (:units f)))
        [i u] (map-indexed vector us)]
    [(conj k i) (:id u)]))

(defn- match-units
  "{new-unit-id old-unit-id}."
  [old new ns-map file-map var-map]
  (let [old-ids (fn [_ id] id)
        new-ids (fn [kind id] (when id (get (case kind :var var-map :ns ns-map :file file-map) id id)))
        old-keys (into {} (unit-keys old old-ids))]
    (into {} (keep (fn [[k id]] (when-let [o (old-keys k)] [id o]))) (unit-keys new new-ids))))

(defn- grouped-as
  "The units of file `f` of `new` with its forms in the groups that `units`, those
  of a file of `old` which says the same, have; nil when a name of theirs is not
  in `new`."
  [old new f units]
  (let [var-in (into {} (for [v (vals (:vars new))] [(qualified new (:id v)) (:id v)]))
        mine (map #(get-in new [:units %]) (:units f))
        macros (into #{} (mapcat :macros) mine)
        named (map #(some->> (:var %) (qualified old) var-in) units)]
    (when (every? true? (map #(= (some? (:var %1)) (some? %2)) units named))
      (first (reduce (fn [[made items] [u v]]
                       (let [[its more] (split-at (count (:items u)) items)]
                         [(conj made (cond-> (-> (select-keys u [:kind :anchor]) (assoc :id (random-uuid) :file (:id f) :items (vec its)))
                                       v (assoc :var v)
                                       (:ns u) (assoc :ns (:ns f))
                                       (seq macros) (assoc :macros macros)))
                          more]))
                     [[] (mapcat :items mine)]
                     (map vector units named))))))

(defn- regrouped
  "Graph `new` with the forms of each file that says what it said in `old` in the units
  they were in: which form goes with which is not what an unedited file changes."
  [old new]
  (let [old-files (into {} (map (juxt :path identity)) (vals (:files old)))
        units-in (fn [g f] (map #(get-in g [:units %]) (:units f)))
        groups (partial map (juxt :kind :anchor (comp count :items)))
        says (fn [g f] (map #(view/node-text g (:ns f) %) (mapcat :items (units-in g f))))]
    (reduce (fn [new {:keys [id path] :as f}]
              (let [o (old-files path)
                    units (when (and o (not= (groups (units-in old o)) (groups (units-in new f))) (= (says old o) (says new f)))
                            (grouped-as old new f (units-in old o)))]
                (if-not units
                  new
                  (let [home (into {} (for [u units, n (nodes-of u) :when (= :definition (:role n)), v (graph/named n)] [v (:id u)]))]
                    (-> new
                        (update :units #(into (apply dissoc % (:units f)) (map (juxt :id identity)) units))
                        (assoc-in [:files id :units] (mapv :id units))
                        (update :vars #(reduce (fn [vs [v u]] (cond-> vs (vs v) (assoc-in [v :unit] u))) % home)))))))
            new (vals (:files new)))))

;; ---------------------------------------------------------------------------
;; Renames

(defn- aligned
  "Pairs of leaves at the same place in two trees, as far as their shapes agree."
  [a b]
  (cond
    (and (:children a) (:children b))
    (if (and (= (:tag a) (:tag b)) (= (count (:children a)) (count (:children b))))
      (mapcat aligned (:children a) (:children b))
      [])
    (or (:children a) (:children b)) []
    :else [[a b]]))

(defn- reference-votes
  "[old-var new-var] for each place where the base referred to an unmatched
  old var and the view now refers to an unmatched new var."
  [old new unit-map old-free new-free]
  (for [[nu ou] unit-map
        [a b] (aligned {:children (get-in old [:units ou :items])}
                       {:children (get-in new [:units nu :items])})
        [ov nv] (distinct (map (fn [p] [(graph/named-on a p) (graph/named-on b p)]) [:clj :cljs]))
        :when (and ov nv (old-free ov) (new-free nv))]
    [ov nv]))

(defn- body-text
  "The text of the unit defining var `id`, its own name blanked out."
  [g id]
  (when-let [u (get-in g [:units (get-in g [:vars id :unit])])]
    (view/unit-text (assoc-in g [:vars id :name] "§") u)))

(defn- infer-renames
  "{new-var old-var} for the vars renamed, and the ambiguous candidates."
  [old new unit-map old-free new-free]
  (let [votes (reference-votes old new unit-map old-free new-free)
        by-refs (one-to-one votes)
        old-left (remove (set (keys by-refs)) old-free)
        new-left (remove (set (vals by-refs)) new-free)
        old-bodies (into {} (keep (fn [o] (when-let [t (body-text old o)] [o t]))) old-left)
        new-bodies (into {} (keep (fn [n] (when-let [t (body-text new n)] [n t]))) new-left)
        ;; in the new text, what still reads as the old name (a call to
        ;; itself, a [[link]] to itself) is the var's own name too
        own-name (fn [o] (re-pattern (str "(?<![^\\s\\[\\](){}\"'`~@^#])"
                                          (java.util.regex.Pattern/quote (get-in old [:vars o :name]))
                                          "(?![^\\s\\[\\](){}\"])")))
        ;; no name has these in it: they are as they were, whatever is renamed
        shape #(str/replace % #"[^\s\[\](){}\"]" "")
        shaped (group-by (comp shape val) new-bodies)
        body-pairs (for [[o text] old-bodies
                         :let [alike (shaped (shape text))] :when alike
                         :let [own (own-name o)]
                         [n new-text] alike
                         :when (= text (str/replace new-text own "\u00a7"))]
                     [o n])
        by-body (one-to-one body-pairs)
        renamed (merge by-refs by-body)
        ambiguous (->> (concat votes body-pairs)
                       (remove (fn [[o n]] (or (contains? renamed o) (some #{n} (vals renamed)))))
                       distinct)]
    {:renames (set/map-invert renamed)
     :ambiguous ambiguous}))

;; ---------------------------------------------------------------------------
;; Reconciling

(defn- edges? [node] (boolean (or (:role node) (some :role (:children node)))))

(defn- unspelled?
  "Whether `o`, a reference of old by an alias or a referred name, cannot be
  what `n` says, which reads the same and is none: namespace `ns-id` of `new`
  has neither."
  [new ns-id o n]
  (let [edges (keep :edge (get-in new [:requires ns-id]))]
    (and (not (edges? n))
         (case (:spelling o)
           :alias (boolean (and (:ns n) (not-any? #(= (:ns n) (:alias %)) edges)))
           :refer (not-any? (fn [{:keys [refers refer-all?]}]
                              (or refer-all? (some #(= (:name n) (if (string? %) % (get-in new [:vars % :name]))) refers)))
                            edges)
           false))))

(defn- restore-edges
  "The tree of an edited unit with the base's edges kept wherever its text
  still reads as in the base view: a symbol, a docstring, a comment. So a
  rename reaches the unedited parts of an edited unit, and what expansion
  found there stays."
  [old new old-ns new-ns o n]
  (let [tag (:tag n)]
    (cond
      (and (:children o) (:children n) (= (:tag o) tag) (not (#{:doc :comment} tag))
           (= (count (:children o)) (count (:children n))))
      (assoc n :children (mapv (partial restore-edges old new old-ns new-ns) (:children o) (:children n)))

      (and (edges? o) (not (edges? n)) (= (:tag o) tag) (not (unspelled? new new-ns o n))
           (= (view/node-text old old-ns o) (view/node-text new new-ns n)))
      o

      :else n)))

(defn- remap-node [ids node]
  (cond-> node
    (:target-var node) (update :target-var #(ids :var %))
    (:targets node) (update :targets update-vals #(ids :var %))
    (:target-ns node) (update :target-ns #(ids :ns %))
    (:derived node) (update :derived #(mapv (partial ids :var) %))
    (:children node) (update :children #(mapv (partial remap-node ids) %))))

(defn- remap-require [ids {:keys [edge] :as item}]
  (if edge
    {:edge (cond-> (update edge :target #(ids :ns %))
             (:refers edge) (update :refers #(mapv (fn [r] (if (string? r) r (ids :var r))) %)))}
    item))

(defn- literal-uses
  "Those of `literals`, [unit symbol-node] by the name of the symbol, that read as the
  var `ns-name`/`nm`."
  [g literals ns-id ns-name nm]
  (for [[u n] (literals nm)
        :let [file (get-in g [:files (:file u)])
              reqs (keep :edge (get-in g [:requires (:ns file)]))
              aliases (set (keep #(when (= ns-id (:target %)) (:alias %)) reqs))
              referred? (some #(and (= ns-id (:target %)) (some #{nm} (:refers %))) reqs)]
        :when (if-let [q (:ns n)]
                (or (= q ns-name) (aliases q))
                (or (= ns-id (:ns file)) referred?))]
    {:path (:path file) :text (:value n)}))

(defn- by-name
  "The literal symbols in `units` with one of `names`, but locals, as `literal-uses`
  takes them."
  [units names]
  (group-by (comp :name second)
            (for [u units, n (nodes-of u) :when (and (= :symbol (:tag n)) (nil? (:role n)) (names (:name n)) (not (graph/local? n)))] [u n])))

(defn- another?
  "Whether unit `n`, which reads as unit `o` did, means something else
  somewhere: another var, or another namespace, for what is required or
  defined around it now. `ids` has what of old each of new is. What `n`, of
  `new`, means nothing by is as it was, if its namespace still has what it was
  spelled by."
  [ids new o n]
  (boolean
   (some (fn [[a b]]
           (let [was (graph/named a), now (graph/named b)]
             (or (unspelled? new (get-in new [:files (:file n) :ns]) a b)
                 (and (seq was) (seq now) (not-any? (set was) (map (partial ids :var) now)))
                 (and (:target-ns a) (:target-ns b) (not= (:target-ns a) (ids :ns (:target-ns b)))))))
         (aligned {:children (:items o)} {:children (:items n)}))))

(defn- place-after
  "`order` with each of `extra` placed after its nearest predecessor in
  `old-order` that `order` holds (or first)."
  [order old-order extra]
  (reduce (fn [order x]
            (let [pred (last (filter (set order) (take-while #(not= x %) old-order)))
                  at (if pred (inc (.indexOf ^java.util.List order pred)) 0)]
              (vec (concat (subvec order 0 at) [x] (subvec order at)))))
          (vec order)
          (filter (set extra) old-order)))

(defn reconcile
  "The graph to store for `new`, built from a view edited from `old`, keeping
  old ids for what is the same, and a report. Throws ex-info when a var that
  is deleted is still used. Options:
    :open        ids of the conflicts of `old` still marked in the view (their
                 regions were left out of `new`): kept as they are; the others
                 are resolved
    :re-resolve  ids of units of `old` to take from `new` even if unchanged
    :again?      whether what is unchanged is taken from `new` too, but for the
                 edges only `old` has"
  ([old new] (reconcile old new {}))
  ([old new {:keys [open re-resolve again?] :or {open #{} re-resolve #{}}}]
  (let [;; what is read again has no names that only comments define
        old (cond-> old again? (idle/as-text (idle/names old (keys (:vars old)))))
        new (cond->> new (not again?) (regrouped old))
        open-conflicts (select-keys (:conflicts old) open)
        forced (set (for [c (vals open-conflicts) :when (= :unit (:kind c))
                          id (cons (:unit c) (vals (:sides c)))
                          :when id]
                      id))
        forced-defs (set (for [id forced, n (nodes-of (get-in old [:units id]))
                               :when (= :definition (:role n)) :when (:target-var n)]
                           (:target-var n)))
        ns-map (match-namespaces old new)
        file-map (match-files old new ns-map)
        var-key (fn [ns-of v] [(ns-of (:ns v)) (:name v)])
        old-vars (into {} (map (fn [v] [(var-key identity v) (:id v)])) (vals (:vars old)))
        direct (into {} (keep (fn [v] (when-let [o (old-vars (var-key #(get ns-map % %) v))] [(:id v) o])))
                     (vals (:vars new)))
        project-var? (fn [g id] (not (get-in g [:vars id :external?])))
        old-free (set (remove forced-defs
                              (filter (partial project-var? old)
                                      (set/difference (set (keys (:vars old))) (set (vals direct))))))
        idle (idle/names old old-free)
        new-free (set (filter (partial project-var? new) (set/difference (set (keys (:vars new))) (set (keys direct)))))
        unit-map0 (match-units old new ns-map file-map direct)
        {:keys [renames ambiguous]} (infer-renames old new unit-map0 (set/difference old-free idle) new-free)
        var-map (merge direct renames)
        unit-map (match-units old new ns-map file-map var-map)
        ids (fn [kind id] (get (case kind :var var-map :ns ns-map :file file-map :unit unit-map) id id))
        ;; a unit is kept when its text says what it said in the base view, and means it
        unchanged? (fn [nu ou] (= (view/unit-text old (get-in old [:units ou]))
                                  (view/unit-text new (get-in new [:units nu]))))
        kept0 (set (keep (fn [[nu ou]]
                           (when (and (unchanged? nu ou) (not (another? ids new (get-in old [:units ou]) (get-in new [:units nu])))) nu))
                         unit-map))
        ;; stale macros: kept units expanded through a macro whose unit changed
        changed-vars (set (for [nu (keys (:units new))
                                :when (not (kept0 nu))
                                n (nodes-of (get-in new [:units nu]))
                                :when (= :definition (:role n))
                                :when (:target-var n)]
                            (ids :var (:target-var n))))
        ;; a var gone whose name is another's now: another namespace of its name's
        still-named (delay (into #{} (map #(qualified new %)) (keys (:vars new))))
        gone (into #{} (filter #(@still-named (qualified old %))) (remove (set (vals var-map)) (filter (partial project-var? old) (keys (:vars old)))))
        stale (set (filter #(let [u (get-in old [:units (unit-map %)])]
                              (or (some changed-vars (:macros u)) (and (seq gone) (some gone (mapcat graph/named (nodes-of u))))))
                           kept0))
        kept (set (remove #(or again? (re-resolve (unit-map %))) (set/difference kept0 stale)))
        units (into {}
                    (for [[nu u] (:units new)
                          :let [id (ids :unit nu)
                                file (ids :file (:file u))]]
                      [id (if (kept nu)
                            (assoc (get-in old [:units id]) :file file)
                            (cond-> (-> (let [ou (get-in old [:units (unit-map nu)])]
                                              ;; an edited unit keeps edges where its text did not
                                              ;; change; one resolved again does not
                                              (if (and ou (not (stale nu)) (not (re-resolve (unit-map nu))))
                                                (restore-edges old new
                                                               (get-in old [:files (:file ou) :ns])
                                                               (get-in new [:files (:file u) :ns])
                                                               {:children (:items ou)} {:children (:items u)})
                                                {:children (:items u)}))
                                        (as-> r (remap-node ids r))
                                        (as-> r (assoc u :items (:children r)))
                                        (assoc :id id :file file))
                              (:var u) (update :var #(ids :var %))
                              (:ns u) (update :ns #(ids :ns %))
                              (:macros u) (update :macros #(set (map (partial ids :var) %)))))]))
        ;; units of conflicts still open, as they were
        units (into units (for [id forced] [id (get-in old [:units id])]))
        ;; vars: the view's, under their old ids where matched; and old ones
        ;; that units kept as stored (or edges kept in edited ones) still
        ;; define, or library vars they still use
        in-kept (for [u (vals units), n (nodes-of u)
                      id (graph/named n)]
                  [(= :definition (:role n)) id])
        from-old (set (for [[definition? id] in-kept
                            :let [v (get-in old [:vars id])]
                            :when (and v (or definition? (:external? v)))]
                        id))
        vars (merge
              (into {} (for [id from-old :when (not (some #{id} (vals var-map)))]
                         [id (get-in old [:vars id])]))
              (into {} (for [[nid v] (:vars new)
                             :let [id (ids :var nid)]]
                         [id (cond-> (assoc v :id id :ns (ids :ns (:ns v)))
                               (:unit v) (update :unit #(ids :unit %)))])))
        files (into {} (for [[nid f] (:files new)
                             :let [id (ids :file nid)
                                   order (mapv (partial ids :unit) (:units f))
                                   open-here (filter #(and (forced %) (= id (get-in old [:units % :file])))
                                                     (get-in old [:files id :units]))]]
                         [id (cond-> (assoc f :id id :units (place-after order (get-in old [:files id :units]) open-here))
                               (:ns f) (update :ns #(ids :ns %)))]))
        ;; a name that only a comment defined goes with it, its uses being text
        units (let [dead (into #{} (remove vars) idle)] (cond-> units (seq dead) (update-vals (partial idle/unit-as-text (assoc old :files files) dead))))
        deleted (remove #(or (vars %) (idle %)) (filter (partial project-var? old) (keys (:vars old))))
        names (delay (by-name (vals (apply dissoc (:units new) kept)) (into #{} (map #(get-in old [:vars % :name])) deleted)))
        used (when (seq deleted)
               (let [deleted? (set deleted)]
                 (group-by first (for [u (vals units), n (nodes-of u), id (graph/named n) :when (deleted? id)] [id u]))))
        uses (for [d deleted
                   :let [v (get-in old [:vars d])
                         ns-name (get-in old [:namespaces (:ns v) :name])]
                   use (concat
                        (for [[_ u] (used d)]
                          {:path (get-in files [(:file u) :path]) :text (:name v)})
                        (when-not (gone d)
                          (literal-uses new @names
                                        (get (set/map-invert ns-map) (:ns v) (:ns v)) ns-name (:name v))))]
               (assoc use :var (str ns-name "/" (:name v))))]
    (when (seq uses)
      (throw (ex-info (str "Deleting vars that are still used: "
                           (->> uses (map :var) distinct sort (str/join ", ")))
                      {:uses (vec (distinct uses))})))
    (let [namespaces (into {} (for [[nid n] (:namespaces new)
                                    :let [id (ids :ns nid)]]
                                [id (assoc n :id id)]))
          referenced-ns (set (concat (map :ns (vals vars))
                                     (for [u (vals units), n (nodes-of u) :when (:target-ns n)] (:target-ns n))))
          namespaces (merge (into {} (for [id referenced-ns
                                           :when (and (not (namespaces id)) (get-in old [:namespaces id]))]
                                       [id (get-in old [:namespaces id])]))
                            namespaces)
          requires (into {} (for [[nid items] (:requires new)]
                              [(ids :ns nid) (mapv (partial remap-require ids) items)]))
          result (cond-> (graph/with-origins
                           {:namespaces namespaces :vars vars :requires requires :files files :units units})
                   (:assets new) (assoc :assets (:assets new))
                   (seq open-conflicts) (assoc :conflicts open-conflicts))
          ;; units in files: the versions a conflict holds are not counted
          old-units (set (mapcat :units (vals (:files old))))]
      {:graph result
       :report {:renamed (sort (for [[nv ov] renames] [(qualified old ov) (qualified new nv)]))
                :namespaces-renamed (sort (for [[nn on] ns-map
                                                :let [a (get-in old [:namespaces on :name])
                                                      b (get-in new [:namespaces nn :name])]
                                                :when (not= a b)]
                                            [a b]))
                :ambiguous (sort (for [[o n] ambiguous] [(qualified old o) (qualified new n)]))
                :conflicts {:resolved (- (count (:conflicts old)) (count open-conflicts))
                            :open (count open-conflicts)}
                :units {:kept (count kept)
                        :changed (count (filter old-units (map #(ids :unit %) (remove kept (keys (:units new))))))
                        :added (count (remove old-units (mapcat :units (vals files))))
                        :removed (count (remove (set (mapcat :units (vals files))) old-units))
                        :re-resolved (count stale)}}}))))
