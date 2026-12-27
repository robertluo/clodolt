(ns robertluo.clodolt.api
  "The API (docs/api.md): a lasagna-pattern data tree over the projects of
  a registry, read and written with pull patterns. Each caller has its
  own tree and schema: the projects it holds a role in, each as that role
  has it.

    (def api (api/api-fn reg))
    (remote/execute api '{:projects {:alpha {:changes ?cs}}}
                    {:context {:user {:user/name \"ann\" :user/email \"ann@example.com\"}}})

  or `pull`, which does that. `handler` serves it over HTTP, the user then
  coming from the request. `watch` tells where a project's data changed,
  from its operation log, as lasagna-sync's `notify` takes it."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.api.code :as qcode]
            [robertluo.clodolt.api.edit :as edit]
            [robertluo.clodolt.api.move :as move]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.runtime :as runtime]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.test-run :as test-run]
            [robertluo.clodolt.view :as view]
            [sg.flybot.lasagna.collection :as coll]
            [sg.flybot.lasagna.pattern.malli]
            [sg.flybot.lasagna.remote :as remote]
            [sg.flybot.lasagna.remote.format :as format]))

;; ---------------------------------------------------------------------------
;; Collections

(defn- lookup
  "A collection that is looked up, never listed: `(f query)`."
  [f]
  (reify
    clojure.lang.ILookup
    (valAt [this q] (.valAt this q nil))
    (valAt [_ q nf] (if (map? q) (or (f q) nf) nf))
    coll/Wireable
    (->wire [_] nil)))

(defn- listed
  "A collection that is listed, `(all)`, and looked up, `(f query)`."
  [all f]
  (reify
    clojure.lang.ILookup
    (valAt [this q] (.valAt this q nil))
    (valAt [_ q nf] (if (map? q) (or (f q) nf) nf))
    clojure.lang.Seqable
    (seq [_] (seq (all)))
    coll/Wireable
    (->wire [_] (vec (all)))))

;; ---------------------------------------------------------------------------
;; History

(defn- conflicted? [repo commit]
  (store/conflicts? (:conn repo) (history/snapshot-of repo commit)))

(defn- history-state
  "What the history collections are read from, now."
  [repo]
  (let [dag (history/commits (:conn repo))
        heads (ops/heads (:conn repo))]
    {:dag dag
     :frozen (history/immutable repo dag)
     :branches (reduce (fn [m [b h]] (if (history/hidden? b) m (update m h (fnil conj []) b))) {} heads)
     :heads heads}))

(defn- change-entity [repo {:keys [dag frozen branches]} c]
  (let [x (dag c)]
    {:change/id (:change x)
     :change/parents (mapv #(:change (dag %)) (:parents x))
     :change/description (:description x)
     :change/author {:author/name (str (:author x)) :author/email (str (:email x))}
     :change/date (:date x)
     :change/commit c
     :change/immutable? (contains? frozen c)
     :change/branches (vec (sort (branches c)))
     :change/conflicted? (conflicted? repo c)}))

(defn- change-commit
  "The commit of the change whose id starts with `prefix`, or nil."
  [dag prefix]
  (let [cs (filter #(str/starts-with? (:change %) prefix) (vals dag))]
    (when (and (seq cs) (= 1 (count (distinct (map :change cs)))) (= 1 (count cs)))
      (:commit (first cs)))))

(defn- changes [repo]
  (listed (fn []
            (let [st (history-state repo)]
              (for [{:keys [commit]} (history/log repo)] (change-entity repo st commit))))
          (fn [{:change/keys [id] :branch/keys [name]}]
            (let [{:keys [dag heads] :as st} (history-state repo)
                  c (cond id (change-commit dag id)
                          (and name (not (history/hidden? name))) (heads name))]
              (when c (change-entity repo st c))))))

(defn- branches [repo pred]
  (let [all (fn []
              (let [dag (history/commits (:conn repo))]
                (for [[b h] (ops/heads (:conn repo))
                      :when (not (history/hidden? b))
                      :let [e {:branch/name b
                               :branch/change (:change (dag h))
                               :branch/commit h
                               ;; a remote's branch is no one's to move here
                               :branch/protected? (or (contains? (:immutable repo) b) (history/remote-branch? b))}]
                      :when (pred e)]
                  e)))]
    (listed all (fn [{:branch/keys [name]}] (some #(when (= name (:branch/name %)) %) (all))))))

(defn- commits
  "Commits as another CloDolt takes them: one, packed; or those a branch
  reaches and none of `:commit/since` do, parents first, without packs."
  [repo]
  (lookup (fn [{:commit/keys [id since] :branch/keys [name]}]
            (if id
              (some->> ((history/commits (:conn repo)) id) (exchange/packed repo))
              (when-let [tip (when-not (history/hidden? name) ((ops/heads (:conn repo)) name))]
                (mapv exchange/commit-entity (exchange/missing repo tip since)))))))

(defn- commit-change
  "The change id of commit `c`, visible or not."
  [repo dag c]
  (:change (or (dag c) (ops/commit (:conn repo) c))))

(defn project-operations
  "The operation log, newest first."
  [repo]
  (let [dag (history/commits (:conn repo))]
    (for [{:keys [id kind description user time heads undoes restores change]} (ops/log (:conn repo) 1000)]
      (cond-> {:op/id id :op/kind kind :op/description description :op/user user :op/time (some-> ^java.time.Instant time java.util.Date/from)
               :op/branches (into {} (for [[b h] heads :when (not (history/hidden? b))]
                                       [b (commit-change repo dag h)]))}
        change (assoc :op/change change)
        undoes (assoc :op/undoes undoes)
        restores (assoc :op/restores restores)))))

(defn- operations [repo]
  (listed #(project-operations repo)
          (fn [{:op/keys [id]}] (some #(when (= id (:op/id %)) %) (project-operations repo)))))

;; ---------------------------------------------------------------------------
;; Code

(defn- unit-key [u]
  (case (:kind u)
    :method {:method/id (:id u)}
    :extend {:extension/id (:id u)}
    :ns {:ns/id (:ns u)}
    {:definition/id (:id u)}))

(defn- references [g var-id]
  (let [placed (set (mapcat :units (vals (:files g))))]
    (vec (for [u (vals (:units g))
               :when (placed (:id u))
               :let [n (count (for [i (:items u), x (tree-seq :children :children i)
                                    :when (and (= :reference (:role x)) (= var-id (:target-var x)))]
                                x))]
               :when (pos? n)]
           {:reference/in (if (= :head (:kind u))
                            {:file/path (get-in g [:files (:file u) :path])}
                            (unit-key u))
            :reference/count n}))))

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
   :conflicts [:conflict/id]})

(defn- collection-of [k change g]
  (let [placed (set (mapcat :units (vals (:files g))))
        units (fn [kind] (filter #(and (placed (:id %)) (= kind (:kind %))) (vals (:units g))))]
    (case k
      :namespaces (mapv #(shape/namespace-entity change g %) (vals (:namespaces g)))
      :vars (let [by-var (shape/definitions-by-var g)] (mapv #(shape/var-entity change g % by-var) (vals (:vars g))))
      :definitions (mapv #(shape/definition change g %) (units :def))
      :methods (mapv #(shape/method change g %) (units :method))
      :extensions (mapv #(shape/extension change g %) (units :extend))
      :files (mapv #(shape/file-entity change g %) (vals (:files g)))
      :assets (mapv #(shape/asset-entity change %) (vals (:assets g)))
      :decisions (mapv #(shape/decision-entity change %) (vals (:decisions g)))
      :conflicts (mapv #(shape/conflict-entity change g %) (vals (:conflicts g))))))

(def ^:private cache
  "Entities by [database commit collection]: a commit never changes."
  (atom {}))

(defn- entities-at [repo commit k change g]
  (let [key [(:db repo) commit k]]
    (or (@cache key)
        (let [es (collection-of k change g)]
          (swap! cache #(assoc (if (> (count %) 32) {} %) key es))
          es))))

(defn- at-change
  "Calls `(f change-id graph)` for the change a lookup names, or answers nil."
  [repo q f]
  (when-let [prefix (:change/id q)]
    (let [dag (history/commits (:conn repo))]
      (when-let [c (change-commit dag prefix)]
        (f (:change (dag c)) c (delay (history/graph-at repo c)))))))

(defn- evaluation
  "What evaluating what lookup `q` holds in a change answers."
  [repo role {:eval/keys [ns code fresh? timeout-ms] :as q}]
  (if (= :reader role)
    (coll/error :forbidden "Running code is for members and admins of a project")
    (at-change repo q
               (fn [change c g]
                 (try
                   (let [named (fn [m] (update-keys m #(if (= :id %) :eval/unit (keyword "eval" (name %)))))
                         r (runtime/evaluate @g (:directory (ops/settings (:conn repo))) (runtime/key-of (:conn repo) change)
                                             (cond-> {:ns ns :code code :fresh fresh?} timeout-ms (assoc :timeout-ms timeout-ms)))]
                     (cond-> (assoc (named r) :eval/change change :eval/commit c)
                       (:failed r) (assoc :eval/failed (mapv #(select-keys (named %) [:eval/name :eval/unit :eval/line :eval/message :eval/type]) (:failed r)))
                       (:thrown r) (assoc :eval/thrown (named (update (:thrown r) :at (partial mapv named))))))
                   (catch clojure.lang.ExceptionInfo e
                     (coll/error (or (:type (ex-data e)) :invalid-mutation) (ex-message e))))))))

(def ^:private texts
  "Units as qualified code, by what their text depends on: the unit, its
  namespace's name and requires, the names of what it refers to."
  (atom {}))

(defn- unit-code [g u]
  (let [ns (get-in g [:files (:file u) :ns])
        names (for [i (:items u), n (tree-seq :children :children i)
                    :let [v (:target-var n) t (:target-ns n)] :when (or v t)]
                (if v
                  [(get-in g [:vars v :name]) (get-in g [:namespaces (get-in g [:vars v :ns]) :name])]
                  (get-in g [:namespaces t :name])))
        k [(:items u) (get-in g [:requires ns]) (get-in g [:namespaces ns :name]) (vec names)]]
    (or (@texts k)
        (let [t (qcode/unit-text g u)]
          (swap! texts #(assoc (if (> (count %) 8192) {} %) k t))
          t))))

(def ^:private unit-ids {:definitions :definition/id :methods :method/id :extensions :extension/id})

(defn- with-code
  "Entities `es` of collection `k` (one, or a vector) with their code."
  [k g es]
  (if-let [id-key (unit-ids k)]
    (let [code-key (keyword (namespace id-key) "code")
          add (fn [e] (if-let [u (get-in g [:units (get e id-key)])] (assoc e code-key (unit-code g u)) e))]
      (cond (map? es) (add es) (sequential? es) (mapv add es) :else es))
    es))

(defn- code [repo k]
  (lookup (fn [q]
            (at-change repo q
                       (fn [change c g]
                         (with-code k @g
                         (let [es (entities-at repo c k change @g)
                               ns-names (when (:var/ns q)
                                          (into {} (map (juxt :ns/id :ns/name)) (entities-at repo c :namespaces change @g)))
                               ns-name (fn [id] (get ns-names id))
                               wanted (select-keys q (code-keys k))]
                           (if (empty? wanted)
                             es
                             (some (fn [e]
                                     (when (every? (fn [[a v]]
                                                     (if (= :var/ns a) (= v (ns-name (:var/ns e))) (= v (get e a))))
                                                   wanted)
                                       e))
                                   es)))))))))

(def code-key
  "The id key of each collection of a change's code."
  {:vars :var/id :namespaces :ns/id :definitions :definition/id :methods :method/id
   :extensions :extension/id :files :file/path :assets :asset/path :decisions :decision/id :conflicts :conflict/id})

(def ^:private diffed
  "The collections a diff compares, in the order it lists them."
  [:namespaces :files :vars :definitions :methods :extensions :assets :decisions])

(defn- same-entity?
  "Whether entities `a` and `b` (of two changes) are the same, their change
  aside; bytes compare by value."
  [a b]
  (let [plain (fn [e] (cond-> (dissoc e :change/id)
                        (bytes? (:asset/content e)) (update :asset/content vec)))]
    (= (plain a) (plain b))))

(defn- diff-of
  "What change `change` (commit `c`, graph `g`) did to its first parent:
  per collection, the entities added, removed and changed, both sides in
  their full shape."
  [repo change c g]
  (let [dag (history/commits (:conn repo))
        p (first (:parents (dag c)))
        base (some-> p dag :change)
        pg (when base (try (history/graph-at repo p) (catch Exception _ nil)))]
    {:diff/change change
     :diff/base (when pg base)
     :diff/entries
     (vec (for [k diffed
                :let [key (code-key k)
                      by-key #(into {} (map (juxt key identity)) %)
                      now (by-key (entities-at repo c k change g))
                      was (if pg (by-key (entities-at repo p k base pg)) {})]
                id (distinct (concat (keys was) (keys now)))
                :let [o (was id), n (now id)]
                :when (not (and o n (same-entity? o n)))]
            (cond-> {:diff/collection k
                     :diff/status (cond (nil? o) :added (nil? n) :removed :else :changed)}
              o (assoc :diff/old o)
              n (assoc :diff/new n))))}))

(def ^:private diffs
  "What each commit did, by [database commit]: `{:diff d :paths {ns-id
  #{path}}}`, the diff and where each namespace's files were. A commit's
  diff never changes."
  (atom {}))

(defn- diff-at
  "The diff of change `change` at commit `c` (graph `g`, a delay), and where
  its namespaces' files are, cached."
  [repo change c g]
  (let [k [(:db repo) c]]
    (or (@diffs k)
        (let [r {:diff (diff-of repo change c @g)
                 :paths (reduce (fn [m {:file/keys [ns path]}] (cond-> m ns (update ns (fnil conj #{}) path)))
                                {} (entities-at repo c :files change @g))}]
          (swap! diffs #(assoc (if (> (count %) 128) {} %) k r))
          r))))

(defn- ancestors-of
  "Commit `c` and every commit before it in `dag`, newest first."
  [dag c]
  (loop [todo [c] seen #{}]
    (if-let [[x & more] (seq todo)]
      (if (or (seen x) (not (dag x)))
        (recur (vec more) seen)
        (recur (into (vec more) (:parents (dag x))) (conj seen x)))
      (sort-by (juxt #(:date (dag %)) identity) #(compare %2 %1) seen))))

(defn- about?
  "Whether diff entry `e` is about the item `q` names: a var (`:var/id`),
  a namespace (`:ns/id`, its files at `paths`) or another file
  (`:asset/path`)."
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
                     (let [file (keyword (namespace (code-key collection)) "file")]
                       (any? #(contains? paths (get % file))))
                     false))
      (:asset/path q) (and (= :assets collection) (any? #(= (:asset/path q) (:asset/path %))))
      :else false)))

(defn- history-of
  "The history of the item `q` names, as seen from change `change` (commit
  `c`): every change before it, itself included, that changed the item,
  newest first, with the entries of its diff about the item."
  [repo q]
  (at-change repo q
             (fn [_ c _]
               (let [dag (history/commits (:conn repo))]
                 (vec (for [a (ancestors-of dag c)
                            :let [change (:change (dag a))
                                  {:keys [diff paths]} (diff-at repo change a (delay (history/graph-at repo a)))
                                  p (first (:parents (dag a)))
                                  paths (into (get paths (:ns/id q) #{})
                                              (when (and p (:ns/id q) (dag p))
                                                (get-in (diff-at repo (:change (dag p)) p (delay (history/graph-at repo p)))
                                                        [:paths (:ns/id q)])))
                                  es (filterv #(about? q paths %) (:diff/entries diff))]
                            :when (seq es)]
                        {:history/change change :history/base (:diff/base diff) :history/entries es}))))))

(defn- utf8 [^bytes bs]
  (when-not (some zero? bs)
    (try (str (.decode (.newDecoder java.nio.charset.StandardCharsets/UTF_8) (java.nio.ByteBuffer/wrap bs)))
         (catch java.nio.charset.CharacterCodingException _ nil))))

(defn- printed-names
  "The vars and namespaces unit `u` prints by name."
  [u]
  (set (for [i (:items u), n (tree-seq :children :children i)
             x (concat [(:target-var n) (:target-ns n)] (:derived n)) :when x]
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
                    :let [old (some->> x :id (view/render a))
                          new (some->> y :id (view/render b))]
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
        [da db] (map #(decisions/text % view/conflict-tag) [a b])
        decided (when (not= da db)
                  [(cond-> {:file/path decisions/path :diff/status (cond (nil? da) :added (nil? db) :removed :else :changed)}
                     da (assoc :text/old da)
                     db (assoc :text/new db))])]
    (vec (sort-by :file/path (concat files assets decided)))))

(def ^:private file-diffs
  "Text diffs by [database commit base-commit]: commits never change."
  (atom {}))

(defn- files-diffs
  "What lookup `q` of `:files/diffs` names: the files whose text change
  `:change/id` changed from its first parent, or from change `:diff/base`;
  one file with `:file/path`."
  [repo q]
  (at-change repo q
             (fn [_ c g]
               (let [dag (history/commits (:conn repo))
                     b (:diff/base q)
                     base (if b (change-commit dag b) (first (:parents (dag c))))]
                 (when (or base (nil? b))
                   (let [k [(:db repo) c base]
                         all (or (@file-diffs k)
                                 (let [r (text-diffs (if base (history/graph-at repo base) {}) @g)]
                                   (swap! file-diffs #(assoc (if (> (count %) 64) {} %) k r))
                                   r))]
                     (if-let [p (:file/path q)] (filterv #(= p (:file/path %)) all) all)))))))

(def ^:private affected-by
  "What lookups of `:affected` answered, by [database commit base-commit]:
  commits never change."
  (atom {}))

(defn- affected-of
  "What lookup `q` of `:affected` names: what the change changed from its
  first parent, or from change `:diff/base`, and what depends on it."
  [repo q]
  (at-change repo q
             (fn [_ c g]
               (let [dag (history/commits (:conn repo))
                     b (:diff/base q)
                     base (if b (change-commit dag b) (first (:parents (dag c))))
                     k [(:db repo) c base]
                     entry (fn [{:keys [in name file how uses]}]
                             (cond-> {:affected/in in :affected/name name :affected/file file}
                               how (assoc :affected/how (vec (sort how)))
                               uses (assoc :affected/uses uses)))]
                 (when (or base (nil? b))
                   (or (@affected-by k)
                       (let [{:keys [changed direct reached tests decisions]}
                             (affected/affected (if base (history/graph-at repo base) {}) @g)
                             r {:affected/changed (mapv entry changed) :affected/direct (mapv entry direct)
                                :affected/reached (mapv entry reached) :affected/tests tests
                                :affected/decisions (vec (for [{:keys [in name why about]} decisions]
                                                           {:affected/in in :affected/name name :affected/why why :affected/about about}))}]
                         (swap! affected-by #(assoc (if (> (count %) 64) {} %) k r))
                         r)))))))

(defn- stale-uses-of
  "What lookup `q` of `:stale-uses` names: those in change `:change/id`, or of
  merging it with change `:change/with`."
  [repo q]
  (at-change repo q
             (fn [_ c _]
               (let [dag (history/commits (:conn repo))
                     other (some->> (:change/with q) (change-commit dag))]
                 (when (or other (nil? (:change/with q)))
                   (vec (for [{:keys [in name file side uses]} (if other
                                                                 (history/stale-uses repo dag c other nil)
                                                                 (history/stale-uses-in repo dag c))]
                          {:stale/in in :stale/name name :stale/file file :stale/side side
                           :stale/uses (vec (for [{:keys [in name how]} uses]
                                              {:affected/in in :affected/name name :affected/how (vec (sort how))}))})))))))

(defn- violations-of
  "What lookup `q` of `:violations` names: what in the change its decisions are
  against, and was not in what it sits on, or in change `:diff/base`; with that
  nil, all there is."
  [repo q]
  (at-change repo q
             (fn [_ c _]
               (let [dag (history/commits (:conn repo))
                     b (:diff/base q)
                     base (some->> b (change-commit dag))]
                 (when (or base (nil? b))
                   (vec (for [{:keys [decision name why enforced? found error]}
                              (if (contains? q :diff/base)
                                (history/violations repo (when base [base]) c)
                                (history/violations-in repo dag c))]
                          (cond-> {:violation/decision {:decision/id decision} :violation/name name :violation/why why
                                   :violation/enforced? enforced?
                                   :violation/found (vec (for [{:keys [in name file with]} found]
                                                           (cond-> {:violation/in in :violation/item name}
                                                             file (assoc :violation/file file)
                                                             with (assoc :violation/with with))))}
                            error (assoc :violation/error error)))))))))

(defn- tree
  "A project's collections as `role` holds them."
  [repo role]
  (merge {:changes (changes repo)
          :branches (branches repo (constantly true))
          :commits (commits repo)
          :operations (operations repo)
          :references (lookup (fn [q] (at-change repo q (fn [_ _ g] (references @g (:var/id q))))))
          :files/text (lookup (fn [q] (at-change repo q
                                                 (fn [_ _ g]
                                                   (some (fn [[id f]] (when (= (:file/path q) (:path f)) (view/render @g id)))
                                                         (:files @g))))))
          :diffs (lookup (fn [q] (at-change repo q (fn [change c g] (:diff (diff-at repo change c g))))))
          :files/diffs (lookup (fn [q] (files-diffs repo q)))
          :affected (lookup (fn [q] (affected-of repo q)))
          :stale-uses (lookup (fn [q] (stale-uses-of repo q)))
          :violations (lookup (fn [q] (violations-of repo q)))
          :history (lookup (fn [q] (history-of repo q)))
          :test-runs (lookup (fn [q] (at-change repo q
                                                (fn [change c g]
                                                  (if (and (:test/run? q) (value/state-of (:conn repo)))
                                                    (coll/error :forbidden "Reading a database value starts no tests")
                                                    (test-run/lookup repo change c g q (not= :reader role)))))))
          :evals (lookup (fn [q] (evaluation repo role q)))
          :assets/index (lookup (fn [q] (at-change repo q
                                                   (fn [_ _ g]
                                                     (vec (for [{:keys [path content executable?]} (sort-by :path (vals (:assets @g)))]
                                                            {:asset/path path
                                                             :asset/size (alength ^bytes content)
                                                             :asset/executable? (boolean executable?)}))))))}
         (into {} (for [k (keys code-keys)] [k (code repo k)]))))

;; ---------------------------------------------------------------------------
;; Writes on history

(defn error-type
  "The type of error `e`, an ex-info."
  [e]
  (or (:type (ex-data e))
      (if (re-find #"^No (branch|operation|change)" (str (ex-message e))) :not-found :invalid-mutation)))

(defn- guarded
  "Calls `f`; a refusal (ex-info) is answered as an error value, as lasagna
  expects."
  [f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (coll/error (error-type e) (ex-message e)))))

(defn- change-now [repo id]
  (let [{:keys [dag] :as st} (history-state repo)]
    (some->> (change-commit dag id) (change-entity repo st))))

(defn- write-changes
  "Create a change, describe or rebase one, abandon one."
  [repo]
  (fn [_ q v]
    (guarded
     #(cond
        (nil? q) (change-now repo (:change (history/new! repo (:change/parents v)
                                                         {:description (:change/description v)})))
        (some? v) (let [id (:change/id q)]
                    (ops/op! (:conn repo) (fn [_] {:kind :change :change id
                                                             :description (str (cond (not (:change/parents v)) "Describe"
                                                                                     (contains? v :change/description) "Describe and rebase"
                                                                                     :else "Rebase")
                                                                               " change " (history/short-id id))})
                             (fn []
                               (when (contains? v :change/description)
                                 (history/describe! repo id (:change/description v)))
                               (when-let [[p] (:change/parents v)]
                                 (history/rebase! repo id p)))
                             (get-in repo [:author :user/name]))
                    (or (change-now repo id) (coll/error :not-found (str "No change " id))))
        :else (do (history/abandon! repo (:change/id q)) true)))))

(defn- write-commits
  "Receive a commit made elsewhere."
  [repo]
  (fn [_ q v]
    (if (some? q)
      (coll/error :invalid-mutation "Commits do not change")
      (guarded #(do (exchange/receive! repo v) (dissoc v :commit/pack))))))

(defn- write-branches
  "Create, point and delete branches; with `protected?` false, only those
  that are not protected."
  [repo protected?]
  (fn [_ q v]
    (guarded
     #(let [heads (ops/heads (:conn repo))
            nm (or (:branch/name q) (:branch/name v))
            shown? (and (contains? heads nm) (not (history/hidden? nm))
                        (or protected? (not (contains? (:immutable repo) nm))))]
        (cond
          (and (not protected?) (contains? (:immutable repo) nm))
          (coll/error :forbidden (str "Branch " nm " is protected"))

          (nil? q) (if (contains? heads nm)
                     (coll/error :invalid-mutation (str "Branch " nm " exists"))
                     (do (history/set-branch! repo nm (:branch/change v))
                         (get (branches repo (constantly true)) {:branch/name nm})))

          (not shown?) (coll/error :not-found (str "No branch " nm))

          (some? v) (do (history/set-branch! repo nm (:branch/change v))
                        (get (branches repo (constantly true)) {:branch/name nm}))

          :else (do (history/delete-branch! repo nm) true))))))

(defn- write-operations
  "Operations that are verbs, created as records of what they do. With
  `protected?` false, a push moves only branches that are not protected."
  [repo protected?]
  (fn [_ q v]
    (if (some? q)
      (coll/error :invalid-mutation "Operations are records: they are only created")
      (guarded
       #(do (case (:op/kind v)
              :squash (history/squash! repo (:op/change v))
              :push (exchange/move! repo (:op/moves v) protected?)
              :fetch (exchange/note! repo (:op/remote v) (:op/seen v) (:op/moves v))
              :sync (views/sync-view! repo (get-in repo [:author :user/name])
                                      {:change (:op/change v) :base (:op/base v) :branch (:op/branch v)
                                       :entities (:op/entities v) :removed (:op/removed v)})
              :undo (ops/undo! (:conn repo) (get-in repo [:author :user/name]))
              :restore (ops/restore! (:conn repo) (:op/restores v) (get-in repo [:author :user/name])))
            (first (project-operations repo)))))))

;; ---------------------------------------------------------------------------
;; Writes on code

(def ^:private unit-prefix {:definitions "definition" :methods "method" :extensions "extension"})

(defn- moved
  "Definition `id` in the file `v` names, and what else `v` says written there."
  [g id {:definition/keys [file follows] :as v}]
  (let [here? (= file (get-in g [:files (get-in g [:units id :file]) :path]))
        g (if here? g (move/definition g id file follows))
        v (cond-> (dissoc v :definition/file) (not here?) (dissoc :definition/follows))]
    (if (seq (dissoc v ::edit/id)) (edit/put-unit g "definition" id v) g)))

(defn- edit-graph
  "Graph `g` with the write `q` `v` to collection `k` done; `id` names the
  entity (made up for a new one)."
  [k g q v id]
  (let [create? (nil? q), delete? (nil? v)
        v (when v (assoc v ::edit/id id))]
    (case k
      :vars (edit/rename-var g id (:var/name v))
      :namespaces (cond create? (edit/put-namespace g nil v)
                        delete? (edit/delete-namespace g id)
                        :else (edit/put-namespace g id v))
      (:definitions :methods :extensions) (let [p (unit-prefix k)]
                                            (cond create? (edit/put-unit g p nil v)
                                                  delete? (edit/delete-unit g p id)
                                                  (:definition/file v) (moved g id v)
                                                  :else (edit/put-unit g p id v)))
      :files (cond create? (edit/put-file g nil v)
                   delete? (edit/delete-file g id)
                   :else (edit/put-file g id v))
      :assets (cond create? (edit/create-asset g id v)
                    delete? (edit/delete-asset g id)
                    :else (edit/put-asset g id v))
      :decisions (if delete? (decisions/delete g id) (decisions/put g id v))
      :conflicts (if delete? (edit/resolve-as-is g id) (edit/take-side g id (:conflict/take v))))))

(defn write-code!
  "Writes `edits` on the code of change `change` as one amend, described as
  `description`, or as what they do. An edit is [collection query value id],
  as a write on the collection: query nil creates (`id` then names the new
  entity), value nil deletes. Throws as the writes do, `:edit` being which."
  [repo change edits description]
  (let [what (fn [[k q v]] (str (cond (nil? q) "Create " (nil? v) "Delete " :else "Write ")
                                (subs (name k) 0 (dec (count (name k))))))
        whats (distinct (map what edits))]
    (history/amend! repo change
                    (fn [g]
                      (reduce-kv (fn [g i [k q v id]]
                                   (try (edit-graph k g q v id)
                                        (catch clojure.lang.ExceptionInfo e
                                          (throw (ex-info (ex-message e) (assoc (ex-data e) :edit i) e)))))
                                 g (vec edits)))
                    {:description (or description
                                      (if (next edits)
                                        (str (count edits) " writes (" (str/join ", " (take 3 whats)) (when (next (drop 2 whats)) ", …") ")")
                                        (first whats)))})))

(defn- write-code
  "Writes on collection `k` of a change's code: each amends the change."
  [repo k]
  (fn [_ q v]
    (guarded
     #(let [key (code-key k)
            change (:change/id (or q v))
            id (cond q (get q key)
                     (#{:files :assets} k) (get v key)
                     :else (random-uuid))
            r (write-code! repo change [[k q v id]] nil)]
        (cond
          (nil? v) true
          (= :conflicts k) true
          :else (get (code repo k) {:change/id (:change r)
                                    key (if (= :files k) (get v :file/path id) id)}))))))

;; ---------------------------------------------------------------------------
;; Projects

(defn- project-entity [reg name]
  (let [{:keys [description created]} (registry/project reg name)
        {:keys [directory test-command remotes]} (ops/settings (:conn (registry/repo reg name)))]
    (cond-> {:project/name name :project/description description :project/created created}
      directory (assoc :project/directory directory)
      test-command (assoc :project/test-command test-command)
      remotes (assoc :project/remotes remotes))))

(defn- project-collection
  "The project itself, a collection like any other: listed, it is its one
  entity; looked up by `{:project/name n}`."
  [reg name]
  (let [one #(project-entity reg name)]
    (listed #(vector (one)) (fn [q] (when (= name (:project/name q)) (one))))))

(def settings
  "Project attributes kept as settings, outside its history, by setting."
  {:project/directory :directory :project/test-command :test-command :project/remotes :remotes})

(defn set-setting!
  "Sets project attribute `k`, one of `settings`, of the project at `conn`."
  [conn k v]
  (ops/set-setting! conn (settings k) (if (= :project/remotes k) (exchange/checked-remotes v) v)))

(defn- write-project
  "Describe the project, set where it lives and how its tests run (a server
  admin: they run commands on the server's machine), or delete it."
  [reg name user]
  (fn [_ q v]
    (guarded
     #(cond
        (nil? q) (coll/error :invalid-mutation "Projects are created in the registry")
        (not= name (:project/name q)) (coll/error :not-found (str "No project " (:project/name q)))
        (nil? v) (registry/delete! reg name user)
        (and (some (set (keys settings)) (keys v)) (not (registry/server-admin? reg user)))
        (coll/error :forbidden "A project's directory, test command and remotes are a server admin's to set")
        :else (let [repo (registry/repo reg name)]
                (when (contains? v :project/description)
                  (registry/describe! reg name (:project/description v) user))
                (doseq [k (keys settings) :when (contains? v k)]
                  (set-setting! (:conn repo) k (get v k)))
                (project-entity reg name))))))

(defn- grant-entity [{:keys [user role]}] {:grant/user user :grant/role role})

(defn- project-grants [reg name]
  (let [all #(map grant-entity (registry/grants reg name))]
    (listed all (fn [{:grant/keys [user]}] (some #(when (= user (:grant/user %)) %) (all))))))

(defn- write-grants
  "Grant a role, change it, revoke it."
  [reg name user]
  (fn [_ q v]
    (guarded
     #(let [who (or (:grant/user q) (:grant/user v))
            held (registry/role-of reg who name)]
        (cond
          (nil? q) (if held
                     (coll/error :invalid-mutation (str who " holds a role in " name))
                     (grant-entity (registry/grant! reg name who (:grant/role v) user)))
          (not (some (fn [g] (= who (:user g))) (registry/grants reg name)))
          (coll/error :not-found (str who " holds no role in " name))
          (some? v) (grant-entity (registry/grant! reg name who (:grant/role v) user))
          :else (registry/revoke! reg name who user))))))

(defn- repo-tree
  "A repo's tree as `role` holds it: `t` (its collections, `tree` and what
  else the project holds), each taking the writes the role's schema says,
  written by `fs` (by collection) or as code."
  [repo role t fs]
  (let [fs (merge {:changes (write-changes repo)
                   :branches (write-branches repo (= :admin role))
                   :commits (write-commits repo)
                   :operations (write-operations repo (= :admin role))}
                  fs)]
    (reduce-kv (fn [t k c]
                 (if-let [f (when (schema/writes role k)
                              (get fs k (when (code-key k) (write-code repo k))))]
                   (assoc t k (coll/wrap-mutable c f))
                   t))
               t t)))

(defn- project-tree
  "Project `name`'s tree as `role` holds it, for `who` (an identity): its
  collections, each taking the writes the role's schema says, done on its
  behalf."
  [reg name role who]
  (let [user (:user/name who)
        repo (assoc (registry/repo reg name) :author who)]
    (repo-tree repo role
               (cond-> (assoc (tree repo role) :project (project-collection reg name))
                 (= :admin role) (assoc :grants (project-grants reg name)))
               {:project (write-project reg name user)
                :grants (write-grants reg name user)})))

(defn- registered-entity [{:keys [name db description created deleted?]}]
  (let [{:keys [directory]} (ops/settings (db/connect db))]
    (cond-> {:project/name name :project/description description :project/created created
             :project/database db :project/deleted? deleted?}
      directory (assoc :project/directory directory))))

(defn- write-registry
  "Create a project, describe or restore one, purge a deleted one."
  [reg user]
  (fn [_ q v]
    (guarded
     #(let [name (:project/name q)]
        (cond
          (nil? q) (registered-entity
                    (registry/create! reg {:name (:project/name v) :database (:project/database v)
                                           :description (:project/description v) :admin (:project/admin v)}
                                      user))
          (nil? (registry/project reg name)) (coll/error :not-found (str "No project " name))
          (nil? v) (registry/purge! reg name user)
          :else (do (when (contains? v :project/description)
                      (registry/describe! reg name (:project/description v) user))
                    (when (false? (:project/deleted? v))
                      (registry/restore! reg name user))
                    (registered-entity (registry/project reg name))))))))

(defn- the-registry [reg user]
  (let [all #(map registered-entity (registry/projects reg))
        c (listed all (fn [{:project/keys [name]}] (some-> (registry/project reg name) registered-entity)))]
    (coll/wrap-mutable c (write-registry reg user))))

;; ---------------------------------------------------------------------------
;; The API

(def ^:private valid-identity? (m/validator schema/identity))

(defn- checked-identity [who]
  (when (and (some? who) (not (valid-identity? who)))
    (throw (ex-info "An identity is {:user/name :user/email}" {:identity who})))
  who)

(defn api-fn
  "The API of the projects in registry `reg`, as `remote` takes it:
  context -> {:data :schema}. The context's :user is who asks, an
  identity, {:user/name :user/email} (`schema/identity`): the data and the
  schema hold the projects the user holds a role in, each as the role has
  it, and the registry for a server admin; what it writes is done on its
  behalf. Nothing for no user."
  [reg]
  (fn [{:keys [user]}]
    (let [who (checked-identity user)
          user (:user/name who)
          visible (registry/visible reg user)
          admin? (registry/server-admin? reg user)]
      {:data (cond-> {:projects (into {} (for [[name role] visible]
                                            [(keyword name) (project-tree reg name role who)]))}
               admin? (assoc :registry (the-registry reg user)))
       :schema (schema/root visible admin?)})))

(defn- executed
  "`pattern` run against `api`: its bindings, with the :errors of the paths
  that failed beside them, as over HTTP."
  [api pattern opts]
  (let [r (remote/execute api pattern opts)
        es (::remote/errors (meta r))]
    (cond-> r es (assoc :errors es))))

(defn pull
  "Runs `pattern` against the API of registry `reg` as `who`, an identity
  ({:user/name :user/email}): the bindings, or {:errors [...]}."
  [reg who pattern]
  (executed (api-fn reg) pattern {:context {:user who}}))

(defn local
  "The API of `repo` alone, in this process and without a registry, as a
  pull function, pattern -> bindings or {:errors [...]}: its one project,
  named after its database, held as an admin by `who` (an identity; the
  process's user by default), without `:project` and `:grants`."
  ([repo] (local repo nil))
  ([repo who]
   (let [who (or who (let [u (System/getProperty "user.name")] {:user/name u :user/email (str u "@localhost")}))
         repo (assoc repo :author (checked-identity who))
         p (:db repo)
         api (fn [_] {:data {:projects {(keyword p) (repo-tree repo :admin (tree repo :admin) {})}}
                      :schema (schema/root {p :admin} false)})]
     (fn [pattern] (executed api pattern {})))))

(defn project-tree-of
  "`repo`'s collections as `role` holds them, history and code: each taking
  the writes the role may make, or none of them any, with `read-only?`."
  [repo role read-only?]
  (if read-only? (tree repo role) (repo-tree repo role (tree repo role) {})))

(defn pull-project
  "Runs `pattern` on `repo`'s own collections as `role` holds them, reading
  only: the bindings, or {:errors [...]}."
  [repo role pattern]
  (executed (fn [_] {:data (project-tree-of repo role true) :schema (schema/trees role)}) pattern {}))

(defn code-entities
  "The entities of code collection `k` (as in `code-keys`) of the change
  whose full id is `change`, as of now; nil when there is no such change."
  [repo change k]
  (at-change repo {:change/id change} (fn [c commit g] (entities-at repo commit k c @g))))

;; ---------------------------------------------------------------------------
;; Serving

(defn handler
  "A Ring handler serving the API of registry `reg` at `path` (\"/api\" by
  default; the caller's schema at `path`/_schema), lasagna-remote's
  protocol in transit+json or EDN. `identity-of` takes a request and answers who it is from,
  {:user/name :user/email}, or nil: authentication is the application's."
  [reg {:keys [identity-of path] :or {path "/api"}}]
  (when-not (fn? identity-of) (throw (ex-info "handler needs :identity-of, request -> {:user/name :user/email}" {})))
  (let [api (api-fn reg)]
    (remote/make-handler (fn [request] (api {:user (identity-of request)}))
                         {:path path :formats [(format/transit-json {:strict? false}) (format/edn {:strict? false})]})))

;; ---------------------------------------------------------------------------
;; Where data changed

(def ^:private code-collections
  (into [:references :files/text :files/diffs :affected :stale-uses :violations :diffs :assets/index :history :test-runs] (keys code-keys)))

(defn changed-paths
  "Where operation `op` (an entry of `ops/log`) of project `project`
  changed the API's data, as lasagna-sync's `notify` takes them. History is
  told as a whole collection; code per change, as lookups of
  `{:change/id c}`, which cover every lookup into that change by its full
  id. Empty when the operation moved no branch. `change-of` answers the
  change id of a commit: with it, the code of a change a named branch
  moved to is told too (a rewrite of a change on main moves main);
  without it, only that of changes on hidden branches."
  ([project op] (changed-paths project op (constantly nil)))
  ([project {:keys [changes]} change-of]
   (if (empty? changes)
     []
     (let [at [:projects (keyword project)]
           moved (distinct (for [[b _ to] changes
                                 :let [c (if (history/hidden? b)
                                           (subs b (count "clodolt/change/") (min (count b) (+ 32 (count "clodolt/change/"))))
                                           (some-> to change-of))]
                                 :when c]
                             c))]
       (into [(conj at :changes) (conj at :branches) (conj at :operations)]
             (for [c moved, k code-collections] (conj at k {:change/id c})))))))

(defn watch
  "Watches the operation log of project `project` of registry `reg`, every
  `interval` ms (1000 by default), and calls `(f {:op op :changes paths})`
  for each operation done since, oldest first, in this process or any
  other, `paths` as `changed-paths` answers. Answers a function that stops watching. An exception
  from `f` or the database is passed to `on-error` (printed by default)
  and watching goes on; an operation whose `f` threw is told again."
  ([reg project f] (watch reg project f {}))
  ([reg project f {:keys [interval on-error] :or {interval 1000 on-error #(.printStackTrace ^Throwable %)}}]
   (let [repo (or (registry/repo reg project) (throw (ex-info (str "No project " project) {:project project})))
         running (atom true)
         seen (atom (:id (first (ops/since (:conn repo) nil))))
         t (Thread.
            (fn []
              (while @running
                (try
                  (doseq [op (ops/since (:conn repo) @seen)
                          :let [dag (delay (history/commits (:conn repo)))]]
                    (f {:op op :changes (changed-paths project op #(:change (@dag %)))})
                    (reset! seen (:id op)))
                  (catch Throwable e (on-error e)))
                (try (Thread/sleep (long interval)) (catch InterruptedException _))))
            (str "clodolt-watch-" project))]
     (.setDaemon t true)
     (.start t)
     (fn [] (reset! running false) (.interrupt t)))))
