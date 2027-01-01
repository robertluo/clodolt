(ns robertluo.clodolt.merge
  "Three-way merge of graphs, with conflicts as values (see docs/data-model.md,
  Diff and merge). The three graphs share ids: the merge base, ours (the
  branch merged into) and theirs (the branch merged). What changed on one
  side only is taken from it; a unit changed on both sides, differently, is a
  conflict recorded in the graph with all its versions. The result is always a
  valid graph.

  A conflict: {:id :kind :labels {:ours :theirs} ...}
    :unit        :unit, the unit in conflict (no items of its own), and
                 :sides {:base :ours :theirs}, a unit id each, nil if deleted
    :rename      :var renamed on both sides; :detail {:base :ours :theirs}
    :order       :units, a run of them in one file, moved on both sides to
                 different places, ours standing; :detail {:base :ours
                 :theirs}, the unit each has them after, nil for the first
    :name-clash  :var added on both sides under one name; it is renamed until
                 resolved; :detail {:name}
    :entity      one of a kind the project declares, and
    :kind        a kind, written on both sides, ours standing (kinds.clj)
    :decision    :decision written on both sides, ours standing; :detail
                 {:base :ours :theirs}, each whole
    :asset       :path, a text file holding both versions between markers"
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.lists :as lists]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.twins :as twins]
            [robertluo.clodolt.clojure.view :as view])
  (:import (java.nio ByteBuffer)
           (java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets)))

;; ---------------------------------------------------------------------------
;; Helpers

(defn- pick
  "The three-way choice between versions of something (nil when absent):
  [:same v], [:ours v], [:theirs v] or [:conflict]."
  [b o t]
  (cond (= o t) [:same o]
        (= o b) [:theirs t]
        (= t b) [:ours o]
        :else [:conflict]))

(defn- chosen
  "The value `pick` chose; ours when it found a conflict."
  [b o t]
  (let [[how v] (pick b o t)] (if (= :conflict how) o v)))

(defn- nodes-of [unit] (mapcat #(tree-seq :children :children %) (:items unit)))

(defn- defined-by [unit]
  (set (for [n (nodes-of unit)
             :when (and (= :definition (:role n)) (:target-var n))
             id (cons (:target-var n) (:derived n))]
         id)))

(defn- referenced-by [unit]
  (set (concat (mapcat graph/named (nodes-of unit))
               (when (:var unit) [(:var unit)])
               (:macros unit))))

(defn- merge-order
  "The order of both sides, as `lists/merged` has it: what one moved is where it
  moved it, ours standing where both did. What a side took out, and is kept all
  the same, is after its nearest predecessor on ours, theirs, or the base. Only
  the items `keep?` accepts."
  {:examples {[[1 2] [1 2] [2 3 1] any?] [2 3 1], [[1 2] [1 2 4] [2 3 1] any?] [2 3 1 4]
              [[1 2 3] [1 3] [1 2 3] any?] [1 2 3], [[1 2 3] [1 3] [1 2 3] odd?] [1 3], [nil [1 1] nil any?] [1]}}
  [b o t keep?]
  (let [place (fn [res xs]
                (reduce (fn [res [i x]]
                          (if (or (not (keep? x)) (some #{x} res))
                            res
                            (let [pred (last (filter (set res) (take i xs)))
                                  at (if pred (inc (.indexOf ^java.util.List res pred)) 0)]
                              (vec (concat (subvec res 0 at) [x] (subvec res at))))))
                        res
                        (map-indexed vector xs)))]
    (-> (filterv keep? (first (apply lists/merged (map (comp vec distinct) [b o t])))) (place o) (place t) (place b))))

(defn- stands-after
  "What `x` stands after in `xs`, of those that are `there?`; nil for the first."
  {:examples {[[1 2 3] #{1 3} 3] 1, [[1 2 3] #{3} 3] nil}}
  [xs there? x]
  (last (filter there? (take-while #(not= x %) xs))))

(defn- order-conflicts
  "The conflicts of file `f`, as merged, whose units `b`, `o` and `t` have in these
  orders. `code?` are the units that may be moved: no ns form is."
  {:examples {[(constantly 0) :l {:units [4 1 2 3]} [1 2 3 4] [4 1 2 3] [1 4 2 3] any?]
              [{:id 0 :kind :order :units [4] :labels :l :detail {:base 3 :ours nil :theirs 1}}]
              [(constantly 0) :l {:units [1 2]} [1 2] [2 1] [1 2] any?] []}}
  [id-fn labels {:keys [units]} b o t code?]
  (let [there? (set (filter code? units))]
    (vec (for [run (lists/moved-apart (distinct b) (distinct o) (distinct t))
               :let [run (filterv there? run), x (first run)]
               :when x]
           {:id (id-fn) :kind :order :units run :labels labels
            :detail {:base (stands-after b there? x) :ours (stands-after units there? x) :theirs (stands-after t there? x)}}))))

(defn- short-id [id] (subs (str id) 0 8))

(defn- text-of
  "Bytes as UTF-8 text, or nil when they are not."
  [^bytes bs]
  (when bs
    (try (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                         (.onMalformedInput CodingErrorAction/REPORT)
                         (.onUnmappableCharacter CodingErrorAction/REPORT))
                       (ByteBuffer/wrap bs)))
         (catch CharacterCodingException _ nil))))

(defn- line-block [s] (cond (empty? s) "" (str/ends-with? s "\n") s :else (str s "\n")))

(defn- sanitize [label] (str/replace (str label) #"[^A-Za-z0-9-]+" "-"))

;; ---------------------------------------------------------------------------
;; Units

(defn- reread?
  "Whether unit `u` of graph `g` says what `b`, that of `base`, does: it was only
  read again. Names are those of `base`: another is no edit of a unit."
  [base g b u]
  (and b u
       (= (view/unit-text base b)
          (view/unit-text (-> g (update :vars merge (:vars base)) (update :namespaces merge (:namespaces base))) u))))

(defn- decide-units
  "Each unit decided: {:id :how :unit}, :how one of :same :ours :theirs
  :conflict. An edit goes over the same read again."
  [base ours theirs unit-ids]
  (for [uid unit-ids
        :let [b (get-in base [:units uid]) o (get-in ours [:units uid]) t (get-in theirs [:units uid])
              [how v] (pick b o t)
              [how v] (cond (not= :conflict how) [how v]
                            (reread? base ours b o) [:theirs t]
                            (reread? base theirs b t) [:ours o]
                            :else [how v])]]
    {:id uid :how how :unit v :b b :o o :t t}))

(defn- unit-conflict
  "A unit in conflict: its id kept, its versions copied as side units."
  [id-fn labels {:keys [id b o t]}]
  (let [cid (id-fn)
        anchor (or o t b)
        side (fn [u] (when u (assoc u :id (id-fn))))
        sides {:base (side b) :ours (side o) :theirs (side t)}]
    {:conflict {:id cid :kind :unit :unit id :labels labels
                :sides (update-vals sides #(some-> % :id))}
     :main (-> (select-keys anchor [:id :file :kind :var :ns])
               (assoc :anchor nil :items []))
     :sides (keep val sides)}))

;; ---------------------------------------------------------------------------
;; The merge

(defn- unify
  "Theirs with the ids of what both sides added under one name, namespaces and
  library vars, replaced by ours': they are the same thing. (Project vars
  added on both sides under one name are a clash, not unified.)"
  [base ours theirs]
  (let [added (fn [g k] (remove #(get-in base [k (key %)]) (get g k)))
        added-in (fn [g] (assoc g :namespaces (into {} (added g :namespaces))))
        [our-homes their-homes] (map twins/homes [ours theirs])
        ;; those of one name in two files are two
        same? (fn [[id o]] (let [[a b] [(our-homes o) (their-homes id)]] (or (nil? a) (nil? b) (= a b))))
        ns-remap (into {} (filter (fn [[id o :as pair]] (and (not= o id) (same? pair)))) (twins/matching (added-in ours) (added-in theirs)))
        ns-of #(get ns-remap % %)
        ours-ext (into {} (for [[id v] (added ours :vars) :when (:external? v)] [[(:ns v) (:name v)] id]))
        var-remap (into {} (for [[id v] (added theirs :vars) :when (:external? v)
                                 :let [o (ours-ext [(ns-of (:ns v)) (:name v)])]
                                 :when (and o (not= o id))]
                             [id o]))
        remap (merge ns-remap var-remap)]
    (if (empty? remap)
      theirs
      (walk/postwalk #(if (uuid? %) (get remap % %) %) theirs))))

(defn merge3
  "Merges graph `theirs` into `ours`, from their merge base `base`. Options:
  :labels {:ours :theirs} (branch names), :id-fn for new ids. Answers
  {:graph :report}; the report lists conflicts, repairs, and the units to
  re-resolve because they were resolved against what the other side changed."
  [base ours theirs {:keys [labels id-fn] :or {id-fn random-uuid}}]
  (let [theirs (unify base ours theirs)
        gs [base ours theirs]
        side-units (fn [g] (set (keep identity (mapcat (comp vals :sides) (vals (:conflicts g))))))
        all-sides (apply set/union (map side-units gs))
        ;; conflicts already recorded go on, unless a side resolved them
        carried (into {} (for [cid (set (mapcat (comp keys :conflicts) gs))
                               :let [v (chosen (get-in base [:conflicts cid]) (get-in ours [:conflicts cid])
                                               (get-in theirs [:conflicts cid]))]
                               :when v]
                           [cid v]))
        unit-ids (set/difference (set (mapcat (comp keys :units) gs)) all-sides)
        decided (decide-units base ours theirs unit-ids)
        ;; a deleted unit whose vars are still used is a conflict too
        decided (loop [ds (vec decided)]
                  (let [live (filter #(or (:unit %) (= :conflict (:how %))) ds)
                        used (apply set/union (map #(referenced-by (or (:unit %) (:o %) (:t %))) live))
                        revive (set (for [d ds
                                          :when (and (nil? (:unit d)) (not= :conflict (:how d)) (:b d)
                                                     (seq (set/intersection (defined-by (:b d)) used)))]
                                      (:id d)))]
                    (if (empty? revive)
                      ds
                      (recur (mapv #(if (revive (:id %)) (assoc % :how :conflict) %) ds)))))
        made (into {} (for [d decided :when (= :conflict (:how d))]
                        [(:id d) (unit-conflict id-fn labels d)]))
        units (merge
               (into {} (for [d decided, :let [u (if-let [m (made (:id d))] (:main m) (:unit d))] :when u]
                          [(:id d) u]))
               (into {} (for [m (vals made), s (:sides m)] [(:id s) s]))
               (into {} (for [c (vals carried), uid (vals (:sides c)) :when uid]
                          [uid (some #(get-in % [:units uid]) [ours theirs base])])))
        side-of (merge (into {} (for [m (vals made), [_ uid] (:sides (:conflict m)) :when uid] [uid (:unit (:conflict m))]))
                       (into {} (for [c (vals carried), [_ uid] (:sides c) :when uid] [uid (:unit c)])))
        ;; files
        file-ids (set (mapcat (comp keys :files) [ours theirs]))
        unit-file (fn [fid] (set (for [[uid u] units :when (and (= fid (:file u)) (not (side-of uid)))] uid)))
        files (into {} (for [fid file-ids
                             :let [present (remove nil? [(get-in ours [:files fid]) (get-in theirs [:files fid])])
                                   attr (fn [k] (if (= 2 (count present))
                                                  (apply chosen (map #(get-in % [:files fid k]) gs))
                                                  (get (first present) k)))
                                   mine (unit-file fid)
                                   present? (apply chosen (map #(some? (get-in % [:files fid])) gs))]
                             :when (or (seq mine) present?)]
                         [fid {:id fid :path (attr :path) :dialect (attr :dialect) :ns (attr :ns)
                               :units (merge-order (get-in base [:files fid :units]) (get-in ours [:files fid :units])
                                                   (get-in theirs [:files fid :units]) mine)}]))
        orders (for [[fid f] (sort-by (comp :path val) files)
                     c (apply order-conflicts id-fn labels f
                              (conj (mapv #(get-in % [:files fid :units]) gs) #(#{:def :method :extend} (:kind (units %)))))]
                 c)
        ;; what each namespace requires counts while it has a file
        with-file (into #{} (keep :ns) (vals files))
        requiring (filter with-file (set (mapcat (comp keys :requires) [ours theirs])))
        needed-vars (into (apply set/union (map referenced-by (vals units)))
                          (for [g [ours theirs], ns-id requiring, {:keys [edge]} (get-in g [:requires ns-id])
                                r (:refers edge) :when (not (string? r))]
                            r))
        ;; vars: attributes three-way; kept while something needs them
        var-ids (set (mapcat (comp keys :vars) gs))
        vattr (fn [g vid k] (get-in g [:vars vid k]))
        renames (for [vid var-ids
                      :let [[b o t] (map #(vattr % vid :name) gs)]
                      :when (and o t (= :conflict (first (pick b o t))))]
                  {:id (id-fn) :kind :rename :var vid :labels labels :detail {:base b :ours o :theirs t}})
        vars (into {} (for [vid var-ids
                            :let [present (remove nil? [(get-in ours [:vars vid]) (get-in theirs [:vars vid])])
                                  v (or (first present) (get-in base [:vars vid]))
                                  attr (fn [k] (if (= 2 (count present))
                                                 (chosen (vattr base vid k) (vattr ours vid k) (vattr theirs vid k))
                                                 (get v k)))]
                            :when (needed-vars vid)]
                        [vid (-> (select-keys v [:id :external?])
                                 (assoc :ns (attr :ns) :name (attr :name) :macro? (attr :macro?)))]))
        ;; a var's unit: the unit that defines it (a side counts for its unit)
        def-unit (into {} (for [[uid u] (sort-by (comp str key) units), vid (defined-by u)]
                            [vid (get side-of uid uid)]))
        vars (into {} (for [[vid v] vars]
                        [vid (if-let [u (or (def-unit vid)
                                            (some #(let [u (vattr % vid :unit)] (when (units u) u)) [ours theirs]))]
                               (assoc v :unit u)
                               v)]))
        ;; the same name added on both sides: a clash; theirs is renamed
        clashes (for [[[_ nm] vs] (group-by (juxt :ns :name) (remove :external? (vals vars)))
                      :when (< 1 (count vs))
                      v (rest (sort-by #(if (get-in ours [:vars (:id %)]) 0 1) vs))]
                  {:id (id-fn) :kind :name-clash :var (:id v) :labels labels :detail {:name nm}})
        vars (reduce (fn [vs {:keys [var detail]}]
                       (assoc-in vs [var :name] (str (:name detail) "__" (sanitize (:theirs labels)))))
                     vars clashes)
        ;; requires: per entry three-way; one dropped while its alias is used comes back
        repairs (atom [])
        uses-through (fn [ns-id]
                       (set (for [f (vals files) :when (= ns-id (:ns f))
                                  uid (:units f), u (cons (units uid) (keep #(when (= uid (side-of (key %))) (val %)) units))
                                  n (nodes-of u)
                                  :when (and (= :reference (:role n)) (#{:alias :refer} (:spelling n)))
                                  target (or (seq (map (comp :ns vars) (graph/named n))) [(:target-ns n)])]
                              target)))
        req-key (fn [{:keys [edge literal]}] (if edge (requires/edge-key edge) (pr-str literal)))
        requires (into {}
                       (for [ns-id requiring
                             :let [plain (fn [item] (if (:edge item) (update item :edge dissoc :origin) item))
                                   by-key (fn [g] (into {} (map (juxt req-key plain)) (get-in g [:requires ns-id])))
                                   [bk ok tk] (map by-key gs)
                                   used (uses-through ns-id)
                                   picked (for [k (distinct (concat (keys ok) (keys tk)))] [k (pick (bk k) (ok k) (tk k))])
                                   ;; what is required some way still: another for it need not come back
                                   there (into #{} (keep (fn [[_ [how v]]] (when (and v (not= :conflict how)) (:target (:edge v))))) picked)
                                   items (for [[k [how v]] picked
                                               :let [target (:target (:edge (or (ok k) (tk k))))
                                                     v (case how
                                                         :conflict (do (swap! repairs conj (str "require " k " kept as on " (:ours labels)))
                                                                       (ok k))
                                                         v)
                                                     v (or v (when (and (used target) (not (there target)))
                                                               (swap! repairs conj (str "require of " k " kept: still used through its alias"))
                                                               (or (ok k) (tk k))))]
                                               :when v]
                                           [k (cond-> v
                                                (get-in v [:edge :refers])
                                                (update-in [:edge :refers] #(vec (filter (fn [r] (or (string? r) (vars r))) %))))])
                                   kept (into {} items)]
                             :when (seq kept)]
                         [ns-id (mapv kept (merge-order (map req-key (get-in base [:requires ns-id]))
                                                        (map req-key (get-in ours [:requires ns-id]))
                                                        (map req-key (get-in theirs [:requires ns-id]))
                                                        (set (keys kept))))]))
        ;; namespaces: those something needs
        needed-ns (set (concat (map :ns (vals vars)) (keep :ns (vals files)) (keys requires)
                               (for [items (vals requires), {:keys [edge]} items :when edge] (:target edge))
                               (for [u (vals units), n (nodes-of u) :when (:target-ns n)] (:target-ns n))
                               (keep :ns (vals units))))
        namespaces (into {} (for [nid needed-ns
                                  :let [present (remove nil? [(get-in ours [:namespaces nid]) (get-in theirs [:namespaces nid])])
                                        n (or (first present) (get-in base [:namespaces nid]))]]
                              [nid (assoc n :name (if (= 2 (count present))
                                                    (apply chosen (map #(get-in % [:namespaces nid :name]) gs))
                                                    (:name n)))]))
        ;; assets
        asset-conflicts (atom [])
        assets (into {}
                     (for [path (set (mapcat (comp keys :assets) [ours theirs]))
                           :let [[b o t] (map #(get-in % [:assets path]) gs)
                                 view (fn [a] (some-> a (update :content vec)))
                                 [how v] (pick (view b) (view o) (view t))
                                 v (case how
                                     :conflict
                                     (let [[bt ot tt] (map #(text-of (:content %)) [b o t])]
                                       (if (and (or ot (nil? o)) (or tt (nil? t)) (or bt (nil? b)))
                                         (let [cid (id-fn)
                                               text (str "<<<<<<< conflict " (short-id cid) ": " (:ours labels) "\n"
                                                         (line-block ot) "||||||| base\n" (line-block bt)
                                                         "======= " (:theirs labels) "\n" (line-block tt)
                                                         ">>>>>>> conflict " (short-id cid) "\n")]
                                           (swap! asset-conflicts conj {:id cid :kind :asset :path path :labels labels})
                                           (assoc (or o t) :content (.getBytes text StandardCharsets/UTF_8)))
                                         (do (swap! repairs conj (str path ": binary, changed on both sides; kept as on " (:ours labels)))
                                             o)))
                                     (some-> v (update :content byte-array)))]
                           :when v]
                       [path v]))
        {:keys [decisions] decision-conflicts :conflicts} (decisions/merged base ours theirs labels id-fn)
        declared (platforms/merged base ours theirs)
        {:keys [kinds entities] kind-conflicts :conflicts} (kinds/merged base ours theirs labels id-fn)
        conflicts (merge carried
                         (into {} (for [m (vals made)] [(:id (:conflict m)) (:conflict m)]))
                         (into {} (map (juxt :id identity)) (concat renames clashes @asset-conflicts decision-conflicts kind-conflicts orders)))
        result (graph/with-origins
                 (kinds/pruned
                 (graph/orders-pruned
                 (decisions/pruned
                 (cond-> {:namespaces namespaces :vars vars :requires requires :files files :units units
                          :assets assets}
                   (seq decisions) (assoc :decisions decisions)
                   (seq declared) (assoc :platforms declared)
                   true (kinds/with-kinds kinds entities)
                   (seq conflicts) (assoc :conflicts conflicts))))
                 ours theirs base))
        ;; units resolved against what the other side changed
        from (into {} (for [d decided :when (#{:same :ours :theirs} (:how d)) :when (:unit d)]
                        [(:id d) (if (= :theirs (:how d)) theirs ours)]))
        changed-macro? (fn [g vid]
                         (let [mine (get-in g [:units (get-in g [:vars vid :unit]) :items])
                               now (get-in units [(get-in vars [vid :unit]) :items])]
                           (not= mine now)))
        re-resolve (set (for [[uid g] from
                              :let [u (units uid)]
                              :when (or (some #(and (vars %) (not= (boolean (get-in vars [% :macro?]))
                                                                   (boolean (get-in g [:vars % :macro?]))))
                                              (referenced-by u))
                                        (some #(changed-macro? g %) (:macros u)))]
                          uid))]
    {:graph result
     :report {:conflicts (vec (for [c (vals (:conflicts result))]
                                {:id (:id c) :kind (:kind c)
                                 :subject (case (:kind c)
                                            :unit (let [u (units (:unit c))]
                                                    (str (get-in files [(:file u) :path]) " "
                                                         (or (some-> (:var u) vars :name) (name (:kind u)))))
                                            :order (view/called result (first (:units c)))
                                            (:rename :name-clash) (let [v (or (vars (:var c)) {})]
                                                                    (str (get-in namespaces [(:ns v) :name]) "/"
                                                                         (or (get-in c [:detail :name]) (get-in c [:detail :base]))))
                                            :decision (get-in decisions [(:decision c) :name])
                                            :asset (:path c)
                                            (:entity :kind) (kinds/subject c))}))
              :repairs @repairs
              :re-resolve re-resolve
              :units (frequencies (map :how decided))}}))
