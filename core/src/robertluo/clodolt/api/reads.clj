(ns robertluo.clodolt.api.reads
  "What each collection of a project answers (docs/api.md): pure, but for the
  functions of `r`, what a project is read by:

    :state       what `robertluo.clodolt.changes` works on
    :immutable   #{branch}
    :graph-at    (fn [commit])
    :conflicted? (fn [commit]), whether its code holds open conflicts
    :packed      (fn [commit-map]), it as another machine takes it
    :stale-uses, :violations  (fn [a b]), (fn [bases commit]), and
    :ask-checks! (fn [bases commit ms]), has it worked out what checks find, and
    :stale-uses-in, :violations-in  (fn [commit]), as `findings` has them
    :may-touch?  (fn [parent commit query]), whether what the query names may be
                 other in the commit: true when that is not known
    :remembered  (fn [what key f]), what `(f)` answers, asked once perhaps: it
                 is the same whenever `key` is

  `collections` says how each is listed and looked up. What is a list is lazy: who
  asks for the first of it has no more worked out."
  (:require [clojure.string :as str]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.mentions :as mentions]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.writes :as writes]))

;; ---------------------------------------------------------------------------
;; History

(defn- history-state
  "What the changes of `r` are told from."
  [{:keys [state immutable]}]
  (let [dag (changes/commits state), heads (changes/heads state)]
    {:dag dag
     :several (into #{} (keep (fn [[c n]] (when (< 1 n) c))) (frequencies (map :change (vals dag))))
     :frozen (changes/immutable heads dag immutable)
     :branches (reduce (fn [m [b h]] (if (changes/hidden? b) m (update m h (fnil conj []) b))) {} heads)}))

(defn- author-of [commit] {:author/name (str (:author commit)) :author/email (str (:email commit))})

(defn- change-entity [{:keys [conflicted?]} {:keys [dag several frozen branches]} c]
  (let [x (dag c), parents (mapv #(:change (dag %)) (:parents x))]
    (cond-> {:change/id (:change x)
             :change/parents parents
             :change/description (:description x)
             :change/author (author-of x)
             :change/date (:date x)
             :change/commit c
             :change/immutable? (contains? frozen c)
             :change/branches (vec (sort (branches c)))
             :change/conflicted? (conflicted? c)}
      ;; which one it is on, of a change that is there twice
      (some several parents) (assoc :change/parent-commits (vec (:parents x))))))

(defn- change-commit
  "The commit of the change whose id starts with `prefix`, or nil."
  [dag prefix]
  (let [cs (filter #(str/starts-with? (:change %) prefix) (vals dag))]
    (when (and (seq cs) (= 1 (count (distinct (map :change cs)))) (= 1 (count cs)))
      (:commit (first cs)))))

(defn- list-changes [{:keys [state immutable] :as r}]
  (let [st (history-state r)]
    (map #(change-entity r st (:commit %)) (changes/log state immutable))))

(defn- find-change [{:keys [state] :as r} {:change/keys [id commit] :branch/keys [name]}]
  (let [{:keys [dag] :as st} (history-state r)
        c (cond commit (:commit (dag commit))
                id (change-commit dag id)
                (and name (not (changes/hidden? name))) ((changes/heads state) name))]
    (when c (change-entity r st c))))

(defn- commits-found
  "The commits of `find-changes`."
  [{:keys [state immutable] :as r} {:change/keys [matching] :as q}]
  (let [of (not-empty (dissoc q :change/matching))
        from (when of (:change/commit (find-change r of)))]
    (when (or from (nil? of))
      (let [under (when from (changes/ancestors-of (changes/commits state) [from]))]
        (for [c (changes/log state immutable)
              :when (and (or (nil? under) (under (:commit c))) (or (nil? matching) (changes/says? c matching)))]
          (:commit c))))))

(defn- find-changes
  "The changes as `list-changes` has them: of one, by its id or a branch on
  it, that and what it sits on; of `:change/matching`, those it asks for."
  [r q]
  (when-let [cs (commits-found r q)]
    (let [st (history-state r)] (map (partial change-entity r st) cs))))

(defn- list-branches [{:keys [state immutable]}]
  (for [[b h] (changes/heads state)
        :when (not (changes/hidden? b))]
    {:branch/name b
     :branch/change (:change (changes/commit state h))
     :branch/commit h
     ;; a remote's branch is no one's to move here
     :branch/protected? (or (contains? immutable b) (changes/remote-branch? b))}))

(defn- list-remotes [{:keys [state remotes]}] (exchange/standings state (force remotes)))

(defn- find-commits
  "Commits as another CloDolt takes them: one, packed; or those a branch
  reaches and none of `:commit/since` do, parents first, without packs."
  [{:keys [state packed]} {:commit/keys [id since] :branch/keys [name]}]
  (if id
    (some-> ((changes/commits state) id) packed)
    (when-let [tip (when-not (changes/hidden? name) ((changes/heads state) name))]
      (map exchange/commit-entity (exchange/missing state tip since)))))

(defn list-operations
  "The operation log, newest first."
  [{:keys [state]}]
  (for [{:keys [id kind description user time heads undoes restores change]} (force (:ops state))]
    (cond-> {:op/id id :op/kind kind :op/description description :op/user user :op/time (some-> ^java.time.Instant time java.util.Date/from)
             :op/branches (into {} (for [[b h] heads :when (not (changes/hidden? b))]
                                     [b (:change (changes/commit state h))]))}
      change (assoc :op/change change)
      undoes (assoc :op/undoes undoes)
      restores (assoc :op/restores restores))))

;; ---------------------------------------------------------------------------
;; Code

(defn- unit-key [u]
  (case (:kind u)
    :method {:method/id (:id u)}
    :extend {:extension/id (:id u)}
    :ns {:ns/id (:ns u)}
    {:definition/id (:id u)}))

(defn- references [g {var-id :var/id}]
  (let [placed (set (mapcat :units (vals (:files g))))]
    (for [u (vals (:units g))
          :when (placed (:id u))
          :let [n (count (for [i (:items u), x (tree-seq :children :children i)
                               :when (and (= :reference (:role x)) (some #{var-id} (clj/named x)))]
                           x))]
          :when (pos? n)]
      {:reference/in (if (= :head (:kind u))
                       {:file/path (get-in g [:files (:file u) :path])}
                       (unit-key u))
       :reference/count n})))

(def ^:private code-keys
  "Per collection: the attributes of its entities a lookup may name."
  {:namespaces [:ns/id :ns/name]
   :vars [:var/id :var/ns :var/name]
   :definitions [:definition/id]
   :methods [:method/id]
   :extensions [:extension/id]
   :files [:file/path]
   :assets [:asset/path]
   :decisions [:decision/id :decision/name]
   :platforms [:platform/name]
   :kinds [:kind/name]
   :conflicts [:conflict/id]})

(defn- entities-at [{:keys [state graph-at remembered]} c k]
  (remembered :entities [c k] #(shape/collection k (:change (changes/commit state c)) (graph-at c))))

(defn- at-change
  "Calls `(f commit)` for the commit of the change a lookup names, or answers
  nil."
  [{:keys [state]} q f]
  (when-let [c (some->> (:change/id q) (change-commit (changes/commits state)))]
    (f c)))

(defn- of-graph
  "A lookup answering what `f` does of a change's graph and the lookup."
  [f]
  (fn [{:keys [graph-at] :as r} q] (at-change r q #(f (graph-at %) q))))

(defn- text-key
  "What the text of unit `u` depends on: the unit, its namespace's name and
  requires, the names of what it refers to."
  [g u]
  (let [ns (get-in g [:files (:file u) :ns])
        names (for [i (:items u), n (tree-seq :children :children i)
                    name (or (seq (for [v (clj/named n)] [(get-in g [:vars v :name]) (get-in g [:namespaces (get-in g [:vars v :ns]) :name])]))
                             (when-let [t (:target-ns n)] [(get-in g [:namespaces t :name])]))]
                name)]
    [(:items u) (get-in g [:requires ns]) (get-in g [:namespaces ns :name]) (vec names)]))

(def ^:private unit-ids {:definitions :definition/id :methods :method/id :extensions :extension/id})

(defn- with-code
  "Entities `es` of collection `k` (one, or a vector) with their code."
  [{:keys [remembered]} k g es]
  (if-let [id-key (unit-ids k)]
    (let [code-key (keyword (namespace id-key) "code")
          add (fn [e] (if-let [u (get-in g [:units (get e id-key)])]
                        (assoc e code-key (remembered :texts (text-key g u) #(clj/unit-text g u)))
                        e))]
      (if (sequential? es) (map add es) (some-> es add)))
    es))

(defn- find-code [k]
  (fn [{:keys [graph-at] :as r} q]
    (at-change r q
               (fn [c]
                 (let [es (entities-at r c k)
                       ns-names (when (:var/ns q) (into {} (map (juxt :ns/id :ns/name)) (entities-at r c :namespaces)))
                       wanted (select-keys q (code-keys k))
                       fits? (fn [e] (every? (fn [[a v]] (= v (if (= :var/ns a) (get ns-names (:var/ns e)) (get e a)))) wanted))]
                   (with-code r k (graph-at c)
                     (if (empty? wanted) es (some #(when (fits? %) %) es))))))))

(defn- find-own
  "A lookup of the entities of kind `k`, which the project declares: the one
  of an id, or all that have what the lookup says, among several values too;
  of each what `:entity/only` says, all when it is not there.
  Nil where the change has no such kind."
  [k]
  (fn [{:keys [graph-at] :as r} q]
    (at-change r q
               (fn [c]
                 (when (get-in (graph-at c) [:kinds k])
                   (let [wanted (dissoc q :change/id :entity/only)
                         ;; data is one value, a vector too
                         data? (set (kinds/data-in (get-in (graph-at c) [:kinds k])))
                         has? (fn [e [a v]] (let [w (get e a)] (or (= v w) (and (vector? w) (not (data? a)) (some #{v} w)))))
                         told (if-let [[_ only] (find q :entity/only)] (kinds/only (get-in (graph-at c) [:kinds k]) only) identity)
                         es (map told (filter (fn [e] (every? (partial has? e) wanted)) (entities-at r c k)))]
                     (if (kinds/id-in q) (first es) es)))))))

(defn- mentions
  "What of the project's own kinds refers to what lookup `q` names."
  [{:keys [graph-at state] :as r} q]
  (at-change r q
             (fn [c]
               (let [link (dissoc q :change/id), {:keys [change]} (changes/commit state c)]
                 (when (= 1 (count link))
                   (some->> (kinds/mentions (graph-at c) link)
                            (map (fn [[kind attributes e]]
                                    {:mention/kind kind :mention/attributes attributes :mention/entity (shape/own-entity change (kinds/teller (graph-at c)) kind e)}))))))))

(defn code-entities
  "The entities of code collection `k` of the change whose full id is `change`;
  nil when there is no such change."
  [r change k]
  (at-change r {:change/id change} #(entities-at r % k)))

;; ---------------------------------------------------------------------------
;; What a change did

(def ^:private diffed
  "The collections a diff compares, in the order it lists them."
  [:namespaces :files :vars :definitions :methods :extensions :assets :decisions :platforms :kinds])

(defn- same-entity?
  "Whether entities `a` and `b` (of two changes) are the same, their change
  aside; bytes compare by value."
  [a b]
  (let [plain (fn [e] (cond-> (dissoc e :change/id)
                        (bytes? (:asset/content e)) (update :asset/content vec)))]
    (= (plain a) (plain b))))

(defn- diff-of
  "What commit `c` did to its first parent: per collection, the entities added,
  removed and changed, both sides in their full shape."
  [{:keys [state graph-at] :as r} c]
  (let [{:keys [change] [p] :parents} (changes/commit state c)]
    {:diff/change change
     :diff/base (:change (some->> p (changes/commit state)))
     :diff/entries
     (for [k (concat diffed (apply kinds/names (map graph-at (remove nil? [c p]))))
           :let [by-key #(into {} (map (juxt (or (writes/code-key k) (fn [e] (get e (kinds/id-in e)))) identity)) %)
                 now (by-key (entities-at r c k))
                 was (if p (by-key (entities-at r p k)) {})]
           id (distinct (concat (keys was) (keys now)))
           :let [o (was id), n (now id)]
           :when (not (and o n (same-entity? o n)))]
       (cond-> {:diff/collection k
                :diff/status (cond (nil? o) :added (nil? n) :removed :else :changed)}
         o (assoc :diff/old o)
         n (assoc :diff/new n)))}))

(defn- diff-at
  "The diff of commit `c`, and where its namespaces' files are: {:diff :paths}."
  [{:keys [remembered] :as r} c]
  (remembered :diffs c
              (fn []
                {:diff (diff-of r c)
                 :paths (reduce (fn [m {:file/keys [ns path]}] (cond-> m ns (update ns (fnil conj #{}) path)))
                                {} (entities-at r c :files))})))

(defn- of-units
  "Those of diff `entries` that are of units, or, with `units?` false, that are not; with
  nil all of them."
  {:examples '{[true [{:diff/collection :vars} {:diff/collection :methods}]] [{:diff/collection :methods}]
               [false [{:diff/collection :vars} {:diff/collection :methods}]] [{:diff/collection :vars}]
               [nil [{:diff/collection :vars}]] [{:diff/collection :vars}]}}
  [units? entries]
  (if (nil? units?)
    entries
    (filter #(= units? (contains? #{:definitions :methods :extensions} (:diff/collection %))) entries)))

(defn- before
  "Commit `c` and every commit before it, newest first."
  [state c]
  (let [commit #(changes/commit state %)]
    (sort-by (juxt (comp :date commit) identity) #(compare %2 %1) (changes/ancestors-of commit [c]))))

(defn- about?
  "Whether diff entry `e` is about the item `q` names: a var (`:var/id`),
  a namespace (`:ns/id`, its files at `paths`) or another file
  (`:asset/path`), or one of a kind the project declares (`:entity/id`)."
  [q paths {:diff/keys [collection old new]}]
  (let [sides (remove nil? [old new])
        any? (fn [f] (boolean (some f sides)))]
    (cond
      (:var/id q) (let [v (:var/id q)]
                    (case collection
                      :vars (any? #(= v (:var/id %)))
                      :definitions (any? #(some #{v} (:definition/vars %)))
                      :methods (any? #(= v (:method/multi %)))
                      :extensions (any? #(= v (:extension/protocol %)))
                      false))
      (:ns/id q) (let [n (:ns/id q)]
                   (case collection
                     :namespaces (any? #(= n (:ns/id %)))
                     :files (any? #(= n (:file/ns %)))
                     :vars (any? #(= n (:var/ns %)))
                     (:definitions :methods :extensions)
                     (let [file (keyword (namespace (writes/code-key collection)) "file")]
                       (any? #(contains? paths (get % file))))
                     false))
      (:asset/path q) (and (= :assets collection) (any? #(= (:asset/path q) (:asset/path %))))
      (:entity/id q) (and (kinds/own? collection) (any? #(= (:entity/id q) (get % (kinds/id-in %)))))
      :else false)))

(defn- find-history
  "The history of the item `q` names, as seen from its change: every change
  before it, itself included, that changed the item, newest first, with the
  entries of its diff about the item."
  [{:keys [state may-touch?] :as r} q]
  (at-change r q
             (fn [c]
               (for [a (before state c)
                     :let [{:keys [change description] [p] :parents :as x} (changes/commit state a)]
                     :when (or (nil? p) (may-touch? p a q))
                     :let [{:keys [diff paths]} (diff-at r a)
                           n (:ns/id q)
                           paths (into (get paths n #{}) (when (and p n) (get-in (diff-at r p) [:paths n])))
                           es (filter #(about? q paths %) (:diff/entries diff))]
                     :when (seq es)]
                 {:history/change change :history/base (:diff/base diff) :history/entries es
                  :history/description (str description) :history/author (author-of x) :history/date (:date x)}))))

(defn- utf8 [^bytes bs]
  (when-not (some zero? bs)
    (try (str (.decode (.newDecoder java.nio.charset.StandardCharsets/UTF_8) (java.nio.ByteBuffer/wrap bs)))
         (catch java.nio.charset.CharacterCodingException _ nil))))

(defn- printed-names
  "The vars and namespaces unit `u` prints by name."
  [u]
  (set (for [i (:items u), n (tree-seq :children :children i)
             x (cons (:target-ns n) (clj/named n)) :when x]
         x)))

(defn text-diffs
  "The files whose text differs from graph `a` (before) to graph `b`, by
  path: {:file/path :diff/status}, with :text/old and :text/new where there
  is text, :file/binary? true for other files' bytes. Only a file whose
  file, units or requires changed, or that prints a var or namespace that
  was renamed, is printed to be compared."
  [a b]
  (let [by-path (fn [g] (into {} (for [f (vals (:files g))] [(:path f) f])))
        fa (by-path a) fb (by-path b)
        renamed (set (concat (for [[id v] (:vars b) :let [o (get-in a [:vars id])]
                                   :when (and o (not= (:name o) (:name v)))] id)
                             (for [[id n] (:namespaces b) :let [o (get-in a [:namespaces id])]
                                   :when (and o (not= (:name o) (:name n)))] id)))
        conflicts? (not= (:conflicts a) (:conflicts b))
        maybe? (fn [x y]
                 (or conflicts?
                     (not= (:units x) (:units y))
                     (not= (:ns x) (:ns y))
                     (not= (get-in a [:requires (:ns x)]) (get-in b [:requires (:ns y)]))
                     (some (fn [uid]
                             (let [u (get-in b [:units uid])]
                               (or (not= (:items u) (get-in a [:units uid :items]))
                                   (some renamed (printed-names u)))))
                           (:units y))))
        files (for [path (sort (distinct (concat (keys fa) (keys fb))))
                    :let [x (fa path) y (fb path)]
                    :when (or (nil? x) (nil? y) (maybe? x y))
                    :let [old (some->> x :id (clj/text a))
                          new (some->> y :id (clj/text b))]
                    :when (not= old new)]
                (cond-> {:file/path path :diff/status (cond (nil? x) :added (nil? y) :removed :else :changed)}
                  old (assoc :text/old old)
                  new (assoc :text/new new)))
        assets (for [path (sort (distinct (concat (keys (:assets a)) (keys (:assets b)))))
                     :let [x (get-in a [:assets path :content]) y (get-in b [:assets path :content])]
                     :when (not (and x y (java.util.Arrays/equals ^bytes x ^bytes y)))
                     :let [tx (some-> x utf8) ty (some-> y utf8)]]
                 (cond-> {:file/path path :diff/status (cond (nil? x) :added (nil? y) :removed :else :changed)}
                   (and (or tx (nil? x)) (or ty (nil? y)))
                   (cond-> tx (assoc :text/old tx) ty (assoc :text/new ty))
                   (not (and (or tx (nil? x)) (or ty (nil? y)))) (assoc :file/binary? true)))
        [ta tb] (map layout/texts-beside [a b])
        beside (for [path (distinct (mapcat keys [ta tb]))
                     :let [x (ta path) y (tb path)]
                     :when (not= x y)]
                 (cond-> {:file/path path :diff/status (cond (nil? x) :added (nil? y) :removed :else :changed)}
                   x (assoc :text/old x)
                   y (assoc :text/new y)))]
    (sort-by :file/path (concat files assets beside))))

(defn- since-base
  "Calls `(f commit base)` for the change `q` names and what it is compared
  with: change `:diff/base`, or its first parent, nil for none. Answers nil
  when there is no such change."
  [{:keys [state] :as r} {b :diff/base :as q} f]
  (at-change r q
             (fn [c]
               (let [base (if b (change-commit (changes/commits state) b) (first (:parents (changes/commit state c))))]
                 (when (or base (nil? b)) (f c base))))))

(defn- find-file-diffs [{:keys [graph-at remembered] :as r} {path :file/path :as q}]
  (since-base r q
              (fn [c base]
                (cond->> (remembered :text-diffs [c base] #(text-diffs (if base (graph-at base) {}) (graph-at c)))
                  path (filter #(= path (:file/path %)))))))

;; ---------------------------------------------------------------------------
;; What it means

(defn- affected-entity [{:keys [in name file how uses]}]
  (cond-> {:affected/in in :affected/name name}
    file (assoc :affected/file file)
    how (assoc :affected/how (vec (sort how)))
    uses (assoc :affected/uses uses)))

(defn- find-affected [{:keys [graph-at remembered] :as r} q]
  (since-base r q
              (fn [c base]
                (remembered :affected [c base]
                            (fn []
                              (let [{:keys [changed direct reached tests decisions entities]} (affected/affected (if base (graph-at base) {}) (graph-at c))]
                                {:affected/changed (map affected-entity changed) :affected/direct (map affected-entity direct)
                                 :affected/reached (map affected-entity reached) :affected/tests tests
                                 :affected/decisions (for [{:keys [in name why about]} decisions]
                                                       {:affected/in in :affected/name name :affected/why why :affected/about about})
                                 :affected/entities (for [{:keys [in kind name about]} entities]
                                                      {:affected/in in :affected/kind kind :affected/name name :affected/about about})}))))))

(defn- find-dead-names [{:keys [graph-at remembered] :as r} q]
  (at-change r q
             (fn [c]
               (remembered :dead-names [c]
                           (fn []
                             (for [{:keys [in kind name attribute names]} (mentions/dead-names (graph-at c))]
                               {:dead/in in :dead/kind kind :dead/name name :dead/attribute attribute :dead/names names}))))))

(defn- find-untested
  "What no pure test reaches, new since what the change sits on or `:diff/base`;
  with that nil, all."
  [{:keys [graph-at remembered] :as r} {b :diff/base :as q}]
  (since-base r q
              (fn [c base]
                (let [base (when-not (and (contains? q :diff/base) (nil? b)) base)]
                  (remembered :untested [c base]
                              (fn []
                                (for [{:keys [in name file impure? connected?]} (if base (clj/untested (graph-at base) (graph-at c)) (clj/untested (graph-at c)))]
                                  (cond-> {:untested/in in :untested/name name :untested/file file}
                                    impure? (assoc :untested/impure? true)
                                    connected? (assoc :untested/connected? true)))))))))

(defn- find-unused
  "What nothing uses, and something did in what the change sits on or
  `:diff/base`; with that nil, all."
  [{:keys [graph-at remembered] :as r} {b :diff/base :as q}]
  (since-base r q
              (fn [c base]
                (let [base (when-not (and (contains? q :diff/base) (nil? b)) base)]
                  (remembered :unused [c base]
                              (fn []
                                (for [{:keys [in name file private? tested? by]} (if base (clj/unused mentions/called (graph-at base) (graph-at c)) (clj/unused mentions/called (graph-at c)))]
                                  (cond-> {:unused/in in :unused/name name :unused/file file}
                                    private? (assoc :unused/private? true)
                                    tested? (assoc :unused/tested? true)
                                    by (assoc :unused/by by)))))))))

(defn- find-stale-uses
  "Those in change `:change/id`, or of merging it with change `:change/with`."
  [{:keys [state stale-uses stale-uses-in] :as r} {w :change/with :as q}]
  (at-change r q
             (fn [c]
               (let [other (some->> w (change-commit (changes/commits state)))]
                 (when (or other (nil? w))
                   (for [{:keys [in name file side uses]} (if other (stale-uses c other) (stale-uses-in c))]
                     {:stale/in in :stale/name name :stale/file file :stale/side side
                      :stale/uses (mapv affected-entity uses)}))))))

(defn- find-violations
  "What in the change its decisions are against, and was not in what it sits
  on, or in change `:diff/base`; with that nil, all there is. With
  `:check/run?` what checks find is worked out first, where it is not known,
  `:check/wait-ms` at most being waited."
  [{:keys [state violations violations-in ask-checks!] :as r} {b :diff/base :check/keys [run? wait-ms] :as q}]
  (at-change r q
             (fn [c]
               (let [base (some->> b (change-commit (changes/commits state)))]
                 (when (or base (nil? b))
                   (when run? (ask-checks! (if (contains? q :diff/base) (when base [base]) :parents) c (or wait-ms 0)))
                   (for [{:keys [decision name why enforced? check state found error]}
                         (if (contains? q :diff/base) (violations (when base [base]) c) (violations-in c))]
                     (cond-> {:violation/decision {:decision/id decision} :violation/name name :violation/why why
                              :violation/enforced? enforced?
                              :violation/found (for [{:keys [in name file with] says :why} found]
                                                 (cond-> {:violation/in in :violation/item name}
                                                   says (assoc :violation/says says)
                                                   file (assoc :violation/file file)
                                                   with (assoc :violation/with with)))}
                       check (assoc :violation/check check)
                       state (assoc :violation/state state)
                       error (assoc :violation/error error))))))))

;; ---------------------------------------------------------------------------
;; How many

(defn- find-total
  "How many the list `:total/of` names has, looked up as the rest of `q`
  says."
  [{:keys [state] :as r} {:total/keys [of] :as q}]
  (let [q (dissoc q :total/of)]
    (case of
      :changes (count (changes/commits state))
      :changes/found (some-> (commits-found r q) count)
      :operations (count (force (:ops state)))
      :diffs (at-change r q #(count (of-units (:diff/units? q) (:diff/entries (:diff (diff-at r %)))))))))

;; ---------------------------------------------------------------------------
;; Collections

(defn- by
  "A lookup of the one `list` answers whose `k` is the lookup's."
  [k list]
  (fn [r q] (some #(when (= (get q k) (get % k)) %) (list r))))

(def collections
  "How each collection of a project is read: {collection {:all (fn [r]) :one (fn
  [r query])}}, without `:all` one that is only looked up."
  (merge {:changes {:all list-changes :one find-change}
          :changes/found {:one find-changes}
          :branches {:all list-branches :one (by :branch/name list-branches)}
          :remotes {:all list-remotes :one (by :remote/name list-remotes)}
          :operations {:all list-operations :one (by :op/id list-operations)}
          :commits {:one find-commits}
          :totals {:one find-total}
          :references {:one (of-graph references)}
          :mentions {:one mentions}
          :entities {:one (fn [r q] (at-change r q #(entities-at r % :entities)))}
          :files/text {:one (of-graph (fn [g {:file/keys [path]}] (some (fn [[id f]] (when (= path (:path f)) (clj/text g id))) (:files g))))}
          :files/diffs {:one find-file-diffs}
          :diffs {:one (fn [r q] (at-change r q #(update (:diff (diff-at r %)) :diff/entries (partial of-units (:diff/units? q)))))}
          :history {:one find-history}
          :affected {:one find-affected}
          :dead-names {:one find-dead-names}
          :untested {:one find-untested}
          :unused {:one find-unused}
          :stale-uses {:one find-stale-uses}
          :violations {:one find-violations}
          :assets/index {:one (of-graph (fn [g _] (for [{:keys [path content executable?]} (sort-by :path (vals (:assets g)))]
                                                   {:asset/path path :asset/size (alength ^bytes content) :asset/executable? (boolean executable?)})))}}
         (into {} (for [k (keys code-keys)] [k {:one (find-code k)}]))))

(defn kinds-in
  "The kinds declared in any commit of state `s`, those CloDolt has a
  collection of the name of aside."
  [s]
  (into (sorted-set) (comp (mapcat :kinds) (remove #(contains? collections %))) (vals (changes/commits s))))

(defn collections-with
  "`collections`, and those of `kinds`, which a project declares."
  [kinds]
  (into collections (for [k kinds] [k {:one (find-own k)}])))

(defn written
  "What is answered to write `[k q v]`, whose result is that of `writes/write`:
  the entity as it is now, in `r`, and what the write left out of it."
  [r [k _ v] {:keys [id change branch left-out]}]
  (let [now (fn [q] ((or (get-in collections [k :one]) (find-own k)) r q))]
    (cond
      (or (nil? v) (= :conflicts k)) true
      (= :changes k) (now {:change/id id})
      (= :branches k) (now {:branch/name branch})
      (= :operations k) (first (list-operations r))
      (kinds/own? k) (some (fn [e] (when (= id (get e (kinds/id-in e))) e)) (now {:change/id change}))
      :else (cond-> (now {:change/id change (writes/code-key k) (get v :file/path id)})
              left-out (assoc (keyword (namespace (writes/code-key k)) "left-out") left-out)))))

;; ---------------------------------------------------------------------------
;; Where data changed

(def ^:private code-collections
  "Those whose answers follow a change's code."
  (remove #{:changes :changes/found :branches :remotes :operations :commits :totals} (keys collections)))

(defn changed-paths
  "Where operation `op` (an entry of `ops/log`) of project `project`
  changed the API's data, as lasagna-sync's `notify` takes them. History is
  told as a whole collection; code per change, as lookups of
  `{:change/id c}`, which cover every lookup into that change by its full
  id. Empty when the operation moved no branch. `change-of` answers the
  change id of a commit: with it, the code of a change a named branch
  moved to is told too (a rewrite of a change on main moves main);
  without it, only that of changes on hidden branches. `more` names the
  collections, besides the project's own, whose answers follow its code."
  ([project op] (changed-paths project op (constantly nil)))
  ([project op change-of] (changed-paths project op change-of nil))
  ([project {:keys [changes]} change-of more]
   (if (empty? changes)
     []
     (let [at [:projects (keyword project)]
           moved (distinct (for [[b _ to] changes
                                 :let [c (if (changes/hidden? b)
                                           (subs b (count "clodolt/change/") (min (count b) (+ 32 (count "clodolt/change/"))))
                                           (some-> to change-of))]
                                 :when c]
                             c))]
       (into [(conj at :changes) (conj at :changes/found) (conj at :branches) (conj at :remotes) (conj at :operations) (conj at :totals)]
             (for [c moved, k (concat code-collections more)] (conj at k {:change/id c})))))))
