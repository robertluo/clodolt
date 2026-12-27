(ns robertluo.clodolt.history
  "Changes and their commits, as in jj (see docs/data-model.md, Changes and
  rewriting). A change keeps its id while its commit is rewritten;
  rewriting a commit rebases every commit some branch reaches that descends
  from it, and moves the branches along. A change no named branch reaches is
  kept by a hidden branch, `clodolt/change/<id>`. Commits a protected branch
  (`main` by default) or a remote's reaches cannot be rewritten."
  (:require [clojure.string :as str]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.rules :as rules]
            [robertluo.clodolt.store :as store]))

;; ---------------------------------------------------------------------------
;; Change ids

(def ^:private digits
  "As jj: hex digits written z..k, so a change id never reads as a commit hash."
  "zyxwvutsrqponmlk")

(defn new-change-id []
  (let [bs (byte-array 16)]
    (.nextBytes (java.security.SecureRandom.) bs)
    (apply str (mapcat (fn [b] [(nth digits (bit-and (bit-shift-right b 4) 15)) (nth digits (bit-and b 15))]) bs))))

(defn short-id [id] (subs (str id) 0 (min 12 (count (str id)))))

;; ---------------------------------------------------------------------------
;; Branches and commits

(def ^:private hidden-prefix "clodolt/change/")
(defn hidden? [branch] (str/starts-with? branch hidden-prefix))
(defn remote-branch?
  "Whether `branch` is where a remote's was when last seen: `main@origin`."
  [branch]
  (str/includes? branch "@"))

(defn check-branch-name!
  "Throws unless `branch` is one a person may make and move."
  [branch]
  (when-let [why (cond (str/blank? branch) "A branch needs a name"
                       (hidden? branch) "Hidden branches are CloDolt's own"
                       (remote-branch? branch) (str "Branch " branch " follows a remote: only fetch and push move it"))]
    (throw (ex-info why {:type :forbidden}))))

(defn- hidden-name [change] (str hidden-prefix change))

(defn commits
  "Every commit some branch of the database at `conn` reaches: {id {:commit
  :snapshot :parents :change :description :author :email :date}}."
  [conn]
  (loop [todo (vec (vals (ops/heads conn))), dag {}]
    (if-let [c (peek todo)]
      (if (dag c)
        (recur (pop todo) dag)
        (let [x (ops/commit conn c)] (recur (into (pop todo) (:parents x)) (assoc dag c x))))
      dag)))

(defn ancestors-of
  "The commits of `dag` reachable from `hs`, `hs` included."
  [dag hs]
  (loop [todo (vec hs), seen #{}]
    (if-let [[c & more] (seq todo)]
      (if (seen c)
        (recur (vec more) seen)
        (recur (into (vec more) (:parents (dag c))) (conj seen c)))
      seen)))

(defn- children [dag]
  (reduce (fn [m {:keys [commit parents]}] (reduce #(update %1 %2 (fnil conj #{}) commit) m parents))
          {} (vals dag)))

(defn- descendants-of
  "The commits of `dag` descending from `c`, `c` included."
  [kids c]
  (loop [todo [c], seen #{}]
    (if-let [[x & more] (seq todo)]
      (recur (into (vec more) (remove seen (kids x))) (conj seen x))
      seen)))

(defn topo
  "Commits `cs` of `dag`, parents before children."
  [dag cs]
  (let [cs (set cs), out (volatile! []), seen (volatile! #{})]
    (letfn [(visit [c]
              (when (and (cs c) (not (@seen c)))
                (vswap! seen conj c)
                (run! visit (:parents (dag c)))
                (vswap! out conj c)))]
      (run! visit (sort cs)))
    @out))

(defn immutable
  "The commits that cannot be rewritten: those a protected branch reaches,
  or a remote's, since others have them, and root commits."
  [repo dag]
  (into (set (keep (fn [[h c]] (when (empty? (:parents c)) h)) dag))
        (ancestors-of dag (for [[b h] (ops/heads (:conn repo))
                                :when (or (contains? (:immutable repo) b) (remote-branch? b))]
                            h))))

(defn resolve-rev
  "The commit `rev` names: a branch, a change id (or a prefix of one) or a
  commit hash (or a prefix of one)."
  [repo dag rev]
  (let [hs (ops/heads (:conn repo))
        by-change (when (re-matches #"[k-z]+" rev)
                    (group-by :change (filter #(str/starts-with? (:change %) rev) (vals dag))))
        by-hash (filter #(str/starts-with? % rev) (keys dag))]
    (cond
      (hs rev) (hs rev)
      (= 1 (count by-change)) (let [[[change cs]] (seq by-change)]
                                (if (= 1 (count cs))
                                  (:commit (first cs))
                                  (throw (ex-info (str "Change " change " is divergent: " (count cs) " commits")
                                                  {:commits (mapv :commit cs)}))))
      (> (count by-change) 1) (throw (ex-info (str "Change id " rev " is ambiguous") {}))
      (= 1 (count by-hash)) (first by-hash)
      (> (count by-hash) 1) (throw (ex-info (str "Commit " rev " is ambiguous") {}))
      :else (throw (ex-info (str "No branch, change or commit " rev) {:rev rev})))))

;; ---------------------------------------------------------------------------
;; Content

(defn snapshot-of
  "The snapshot holding the code of commit `c` of `repo`."
  [repo c]
  (:snapshot (or (ops/commit (:conn repo) c) (throw (ex-info (str "No commit " c) {:commit c})))))

(defn graph-at
  "The graph at commit `c` of `repo`."
  [repo c]
  (store/graph-of (:conn repo) (snapshot-of repo c)))

(defn- seeded-ids
  "A source of ids that is the same for the same `seed`: merging the same
  commits twice makes the same conflict ids."
  [seed]
  (let [r (java.util.Random. (hash seed))]
    #(java.util.UUID. (.nextLong r) (.nextLong r))))

(defn merge-graphs
  "Three-way merge of graphs, with units re-resolved where the merge needs it:
  merge3's answer."
  [base ours theirs opts]
  (let [{:keys [graph report] :as r} (merge/merge3 base ours theirs opts)]
    (if (seq (:re-resolve report))
      (assoc r :graph (project/re-resolve graph (:re-resolve report)))
      r)))

(defn- merge-base
  "The nearest commit both `a` and `b` descend from, or nil: of several, none
  descending from another, the latest."
  [repo a b]
  (let [commit #(ops/commit (:conn repo) %)
        [from-a from-b] (map #(ancestors-of commit [%]) [a b])
        common (set (filter from-a from-b))
        above (ancestors-of commit (mapcat (comp :parents commit) common))]
    (last (sort-by (comp (juxt :date :commit) commit) (remove above common)))))

(defn- label [dag c]
  (if-let [x (dag c)] (str "change " (subs (:change x) 0 8)) (str "commit " (subs c 0 8))))

(defn merged
  "The content of a change with parents `ps` (one or two commits): merge3's
  answer, conflicts included."
  [repo dag ps]
  (case (count ps)
    1 {:graph (graph-at repo (first ps)) :report {:conflicts [] :repairs []}}
    2 (let [[a b] ps
            base (merge-base repo a b)]
        (merge-graphs (if base (graph-at repo base) {}) (graph-at repo a) (graph-at repo b)
                      {:labels {:ours (label dag a) :theirs (label dag b)}
                       :id-fn (seeded-ids [base a b])}))
    (throw (ex-info "A change has one or two parents" {:parents ps}))))

(defn stale-uses
  "`affected/stale-uses` of merging commits `a` and `b`, `:side` being the change
  at the one that added the uses; with `merged`, a commit made of their
  merge, those still in it."
  [repo dag a b merged]
  (let [base (merge-base repo a b)]
    (mapv #(update % :side (fn [s] (:change (dag (case s :ours a :theirs b)))))
          (affected/stale-uses (if base (graph-at repo base) {}) (graph-at repo a) (graph-at repo b)
                               (some->> merged (graph-at repo))))))

(defn- grounds
  "The versions change `x` (a commit) had here up to it, the last of each
  stretch in which it sat on the same code: a rebase begins another."
  [repo x]
  (let [conn (:conn repo)]
    (->> (ops/versions conn (:change x))
         (filter #(and (<= (:at %) (:at x)) (seq (:parents %))))
         (partition-by (fn [v] (mapv #(:code (ops/commit conn %)) (:parents v))))
         (mapv last))))

(defn- rebased-stale-uses
  "The stale uses the rebases of the change at commit `c` made, `:side` :theirs
  for its own. What it did was written for what it sat on when it first did
  that: its versions, which are kept, tell. Of those only the units that
  matter are read."
  [repo dag c]
  (let [x (dag c)
        vs (grounds repo x)]
    (when (next vs)
      (let [conn (:conn repo)
            units-at (fn [commit ids] (store/units-of conn (snapshot-of repo commit) ids))
            g (graph-at repo c)
            under (:graph (merged repo dag (:parents x)))
            ;; {version units}, what it did by the version that has it first
            written (loop [[v & more] vs, left (affected/done-in under g), written []]
                      (if (or (nil? v) (empty? left))
                        written
                        (let [there (units-at (:commit v) left)
                              ids (set (filter #(affected/same? g (there %) (get-in g [:units %])) left))]
                          (recur more (reduce disj left ids) (cond-> written (seq ids) (conj [v ids]))))))]
        (for [[v ids] written
              :when (not= v (peek vs))
              :let [around (affected/around under g ids)
                    then (if-let [[p] (when-not (next (:parents v)) (:parents v))]
                           (units-at p around)
                           (select-keys (:units (:graph (merged repo dag (:parents v)))) around))]
              stale (affected/stale-since under g ids around then)]
          stale)))))

(def ^:private stale-in
  "The stale uses in a change, by [database commit]: a commit never changes,
  nor do the versions before it."
  (atom {}))

(defn stale-uses-in
  "The stale uses in the change at commit `c`: what is left of those its merge
  made, and its rebases. A rebase merges what the change did with what it
  sits on now."
  [repo dag c]
  (let [k [(:db repo) c]
        {[a b] :parents :keys [change]} (dag c)
        side {:ours (:change (dag a)) :theirs change}]
    (or (@stale-in k)
        (let [r (vec (distinct (concat (when b (stale-uses repo dag a b c))
                                       (map #(update % :side side) (rebased-stale-uses repo dag c)))))]
          (swap! stale-in #(assoc (if (> (count %) 512) {} %) k r))
          r))))

(defn open-stale-uses
  "The stale uses in every change that can be rewritten, `:change` being the one
  they are in."
  [repo]
  (let [dag (commits (:conn repo))
        frozen (immutable repo dag)]
    (vec (for [c (topo dag (remove frozen (keys dag))), s (stale-uses-in repo dag c)]
           (assoc s :change (:change (dag c)))))))

;; ---------------------------------------------------------------------------
;; Decisions, and what is against them

(defn- found-at
  "What `where` finds in commit `c`, as `rules/found` answers it."
  [repo c where]
  (if (= store/no-code (:code (ops/commit (:conn repo) c)))
    #{}
    (rules/found (store/snapshot-db (:conn repo) (snapshot-of repo c)) (graph-at repo c) where)))

(defn- against-decisions
  "What in graph `g` its decisions are against, `find` answering what a rule
  finds: [{:decision :name :why :enforced? :found [{:in :name :file :with}]}],
  those of which something was found, or whose rule does not run, `:error`
  saying why."
  [g find]
  (let [named (fn [[kind id]]
                (case kind
                  :unit (affected/entry g (get-in g [:units id]))
                  :var (let [v (get-in g [:vars id])]
                         {:in {:var/id id} :name (str (get-in g [:namespaces (:ns v) :name]) "/" (:name v))
                          :file (get-in g [:files (get-in g [:units (:unit v) :file]) :path])})
                  :ns {:in {:ns/id id} :name (get-in g [:namespaces id :name])
                       :file (some #(when (= id (:ns %)) (:path %)) (vals (:files g)))}))
        kinds [[:unit :unit/id] [:var :var/id] [:ns :ns/id]]
        entry (fn [x]
                (let [[one & more] (for [[kind k] kinds :when (x k)] (named [kind (x k)]))]
                  (cond-> one (seq more) (assoc :with (mapv :name more)))))]
    (vec (for [{:keys [id name why where enforced?]} (sort-by :name (vals (:decisions g)))
               :when where
               :let [r (try {:found (find where)}
                            (catch Exception e {:found [] :error (or (ex-message e) (str (class e)))}))]
               :when (or (:error r) (seq (:found r)))]
           (assoc r :decision id :name name :why why :enforced? (boolean enforced?)
                  :found (vec (sort-by (juxt (comp str :file) :name (comp str :with)) (map entry (:found r)))))))))

(defn violations
  "What in commit `c` the decisions there are against (`against-decisions`), and
  is in none of the commits `bases` by the same rules."
  [repo bases c]
  (against-decisions (graph-at repo c)
                     (fn [where]
                       (reduce (fn [left b] (if (seq left) (reduce disj left (found-at repo b where)) left))
                               (found-at repo c where) bases))))

(defn graph-violations
  "All that is in graph `g`, which need be in no project, that its decisions are
  against."
  [g]
  (if (some :where (vals (:decisions g)))
    (let [db (store/memory-db g)] (against-decisions g #(rules/found db g %)))
    []))

(def ^:private against
  "What a change has against its decisions, by [database commit]."
  (atom {}))

(defn violations-in
  "The `violations` the change at commit `c` adds to what it sits on."
  [repo dag c]
  (let [k [(:db repo) c]]
    (or (@against k)
        (let [r (violations repo (:parents (dag c)) c)]
          (swap! against #(assoc (if (> (count %) 512) {} %) k r))
          r))))

(defn keep-decisions!
  "Throws when protected branch `branch` moving from commit `from` to `to` would
  bring it something an enforced decision there is against. One that held no
  code has nothing to keep to yet."
  [repo branch from to]
  (when (and from (not= from to) (not= store/no-code (:code (ops/commit (:conn repo) from))))
    (when-let [broken (seq (filter :enforced? (violations repo [from] to)))]
      (throw (ex-info (str "Branch " branch " keeps to what is decided: "
                           (str/join "; " (for [{:keys [name found error]} broken]
                                            (if error
                                              (str "the rule of \"" name "\" does not run (" error ")")
                                              (str "\"" name "\" is against " (str/join ", " (map :name (take 5 found)))
                                                   (when (< 5 (count found)) (str " and " (- (count found) 5) " more")))))))
                      {:type :invalid-mutation :violations (vec broken)})))))

;; ---------------------------------------------------------------------------
;; Making commits

(defn- write-commit!
  "Within an operation: makes a commit with `parents` (one or two) holding
  graph `graph`, or the code of commit `same-as`, for `change`, with
  `description`, and the author and date given (kept when a commit is
  rewritten); without, the repo's `:author` ({:user/name :user/email}), or
  the process's user, now. Answers its id."
  [repo {:keys [parents graph same-as change description author email date]}]
  (let [{who :user/name who-email :user/email} (:author repo)
        user (System/getProperty "user.name")]
    (ops/add-commit! (:conn repo)
                     {:parents (vec parents)
                      :snapshot (if graph
                                  (store/snapshot! (:conn repo) (snapshot-of repo (first parents)) graph)
                                  (snapshot-of repo same-as))
                      :change change
                      :description (str/trimr (str description))
                      :author (or author who user)
                      :email (or (if author email who-email) (str user "@localhost"))
                      :date (or date (java.util.Date.))})))

;; ---------------------------------------------------------------------------
;; Hidden branches

(defn normalize-hidden!
  "Keeps a hidden branch on each commit that no other branch reaches and that
  a hidden branch reached, named after its change; drops the others."
  [conn]
  (let [hs (ops/heads conn)
        dag (commits conn)
        named (keep (fn [[b h]] (when-not (hidden? b) h)) hs)
        hidden (into {} (filter (comp hidden? key)) hs)
        tips (set (vals hidden))
        covered (into (ancestors-of dag named)
                      (ancestors-of dag (mapcat (comp :parents dag) tips)))
        keep-tips (remove covered tips)
        names (frequencies (map #(:change (dag %)) keep-tips))
        want (into {} (for [h keep-tips
                            :let [change (:change (dag h))]]
                        [(hidden-name (if (> (names change) 1) (str change "-" (subs h 0 8)) change)) h]))]
    (doseq [[b h] hidden :when (not= h (want b))]
      (ops/move-branch! conn b nil))
    (doseq [[b h] want :when (not= h (hidden b))]
      (ops/move-branch! conn b h))))

;; ---------------------------------------------------------------------------
;; Rewriting

(defn- rewrite!
  "Rewrites commits by `edits` and rebases every commit some branch reaches
  that descends from them, moving branches along. `edits` is {commit edit};
  an edit is :abandon or {:parents :graph :same-as :description}: new
  parents, new content (a graph, or another commit's content), a new
  description. Answers {old-commit new-commit}."
  [repo edits]
  (let [conn (:conn repo)
        dag (commits conn)
        frozen (immutable repo dag)
        _ (doseq [c (keys edits) :when (frozen c)]
            (throw (ex-info (str "Change " (short-id (:change (dag c))) " is immutable") {:commit c})))
        kids (children dag)
        todo (topo dag (mapcat #(descendants-of kids %) (keys edits)))
        new-of (volatile! {})
        subst (fn subst [p]
                (cond (= :abandon (edits p)) (mapcat subst (:parents (dag p)))
                      (@new-of p) [(@new-of p)]
                      :else [p]))]
    (doseq [c todo
            :let [old (dag c)
                  e (edits c)]
            :when (not= :abandon e)]
      (let [parents (vec (distinct (mapcat subst (or (:parents e) (:parents old)))))
            ;; the same code below it, whatever commits hold it
            same-base? (= (map (comp :code #(ops/commit conn %)) parents) (map (comp :code #(ops/commit conn %)) (:parents old)))
            content (cond
                      (:graph e) {:graph (:graph e)}
                      (:same-as e) {:same-as (:same-as e)}
                      same-base? {:same-as c}
                      :else
                      ;; rebase: what changed from the old parents to the new ones,
                      ;; merged into the commit
                      (let [base (:graph (merged repo dag (:parents old)))
                            ours (:graph (merged repo (commits conn) parents))]
                        {:graph (:graph (merge-graphs base ours (graph-at repo c)
                                                      {:labels {:ours "rebased onto" :theirs (label dag c)}
                                                       :id-fn (seeded-ids [c parents])}))}))
            new (write-commit! repo (merge content
                                           {:parents parents
                                            :description (or (:description e) (:description old))
                                            :change (:change old)
                                            :author (:author old) :email (:email old) :date (:date old)}))]
        (vswap! new-of assoc c new)))
    (doseq [[b h] (ops/heads conn)
            :let [to (or (@new-of h) (when (= :abandon (edits h)) (first (subst h))))]
            :when to]
      (ops/move-branch! conn b to))
    ;; a merge abandoned: what reached it is at its first parent now, the
    ;; others are kept too (the name is put right, or dropped, just below)
    (doseq [[c e] edits :when (= :abandon e), p (rest (subst c))]
      (ops/move-branch! conn (hidden-name (str (:change (ops/commit conn p)) "-" (subs p 0 8))) p))
    (normalize-hidden! conn)
    @new-of))

(defn put!
  "Within an operation: makes graph `g` the content of the change whose commit
  is `c`; when `c` is immutable, of a new change on top of it instead, and
  then moves `branch` along if it pointed at `c` and is not protected.
  Answers {:change :commit}."
  [repo c g branch]
  (let [conn (:conn repo)
        dag (commits conn)]
    (if ((immutable repo dag) c)
      (let [change (new-change-id)
            nc (write-commit! repo {:parents [c] :graph g :change change})]
        (ops/move-branch! conn (hidden-name change) nc)
        (when (and branch (= c ((ops/heads conn) branch)) (not (contains? (:immutable repo) branch))
                   (not (remote-branch? branch)))
          (ops/move-branch! conn branch nc))
        (normalize-hidden! conn)
        {:change change :commit nc})
      {:change (:change (dag c)) :commit ((rewrite! repo {c {:graph g}}) c)})))

;; ---------------------------------------------------------------------------
;; Operations on changes

(defn- op [repo kind describe f]
  (ops/op! (:conn repo) (fn [r] {:kind kind :description (describe r) :change (:change r)}) f
           (get-in repo [:author :user/name])))

(defn- the [repo rev]
  (let [dag (commits (:conn repo))
        c (resolve-rev repo dag rev)]
    [dag c (dag c)]))

(defn new!
  "A new change on top of `revs` (one, or two for a merge), with
  `description`. Answers {:change :commit :conflicts :repairs}."
  [repo revs {:keys [description]}]
  (op repo :new #(str "New change " (short-id (:change %)))
      (fn []
        (let [conn (:conn repo)
              dag (commits conn)
              ps (mapv #(resolve-rev repo dag %) revs)
              change (new-change-id)
              {:keys [graph report]} (when (= 2 (count ps)) (merged repo dag ps))
              c (write-commit! repo (merge {:parents ps :change change :description description}
                                           (if graph {:graph graph} {:same-as (first ps)})))]
          (ops/move-branch! conn (hidden-name change) c)
          (normalize-hidden! conn)
          {:change change :commit c
           :conflicts (vec (:conflicts report)) :repairs (vec (:repairs report))
           :re-resolved (count (:re-resolve report))}))))

(defn amend!
  "Changes the content of the change at `rev` to `(f graph)`, rebasing its
  descendants. Answers {:change :commit :rebased}. `:description` describes
  the operation in the log."
  ([repo rev f] (amend! repo rev f {}))
  ([repo rev f {:keys [description]}]
  (op repo :amend #(str (or description "Amend") " in change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              g (graph-at repo c)
              g2 (f g)]
          (if (= g g2)
            {:change change :commit c :rebased 0}
            (let [m (rewrite! repo {c {:graph g2}})]
              {:change change :commit (m c) :rebased (dec (count m))})))))))

(defn describe!
  "Sets the description of the change at `rev`."
  [repo rev description]
  (op repo :describe #(str "Describe change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              m (rewrite! repo {c {:description description}})]
          {:change change :commit (m c) :rebased (dec (count m))}))))

(defn abandon!
  "Drops the change at `rev`: its children are rebased onto its parents, its
  branches move to its first parent."
  [repo rev]
  (op repo :abandon #(str "Abandon change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              m (rewrite! repo {c :abandon})]
          {:change change :rebased (count m)}))))

(defn squash!
  "Folds the change at `rev` into its parent, which takes both descriptions."
  [repo rev]
  (op repo :squash #(str "Squash change " (short-id (:change %)) " into " (short-id (:into %)))
      (fn []
        (let [[dag c {:keys [change parents description]}] (the repo rev)
              _ (when-not (= 1 (count parents))
                  (throw (ex-info "Only a change with one parent can be squashed" {})))
              p (dag (first parents))
              m (rewrite! repo {c :abandon
                                (:commit p) {:same-as c
                                             :description (str/join "\n\n" (remove str/blank? [(:description p) description]))}})]
          {:change change :into (:change p) :commit (m (:commit p)) :rebased (dec (count m))}))))

(defn rebase!
  "Moves the change at `rev`, and its descendants, onto `dest`."
  [repo rev dest]
  (op repo :rebase #(str "Rebase change " (short-id (:change %)))
      (fn []
        (let [[dag c {:keys [change]}] (the repo rev)
              d (resolve-rev repo dag dest)]
          (when ((descendants-of (children dag) c) d)
            (throw (ex-info "Cannot rebase a change onto its own descendant" {})))
          (let [m (rewrite! repo {c {:parents [d]}})]
            {:change change :commit (m c) :rebased (dec (count m))})))))

(defn set-branch!
  "Points branch `branch` at `rev`, making it when missing. A protected branch
  only moves forward."
  [repo branch rev]
  (op repo :branch #(str "Point " (:branch %) " at change " (short-id (:change %)))
      (fn []
        (let [conn (:conn repo)
              [dag c {:keys [change]}] (the repo rev)
              now ((ops/heads conn) branch)]
          (check-branch-name! branch)
          (when (and now (contains? (:immutable repo) branch)
                     (not ((ancestors-of dag [c]) now)))
            (throw (ex-info (str "Branch " branch " is protected: it only moves forward") {})))
          (when (contains? (:immutable repo) branch) (keep-decisions! repo branch now c))
          (ops/move-branch! conn branch c)
          (normalize-hidden! conn)
          {:branch branch :change change :commit c}))))

(defn delete-branch!
  "Deletes branch `branch`; its changes stay (on a hidden branch if need be)."
  [repo branch]
  (op repo :branch #(str "Delete branch " (:branch %))
      (fn []
        (let [conn (:conn repo)
              dag (commits conn)
              _ (check-branch-name! branch)
              h (or ((ops/heads conn) branch) (throw (ex-info (str "No branch " branch) {})))]
          (when (contains? (:immutable repo) branch)
            (throw (ex-info (str "Branch " branch " is protected") {})))
          (ops/move-branch! conn (hidden-name (:change (dag h))) h)
          (ops/move-branch! conn branch nil)
          (normalize-hidden! conn)
          {:branch branch}))))

(defn log
  "The changes some branch reaches, newest first: [{:change :commit :parents
  :description :author :date :branches :immutable?}]."
  [repo]
  (let [conn (:conn repo)
        dag (commits conn)
        frozen (immutable repo dag)
        branches (reduce (fn [m [b h]] (if (hidden? b) m (update m h (fnil conj []) b))) {} (ops/heads conn))]
    (vec (for [c (reverse (topo dag (keys dag)))
               :let [x (dag c)]]
           (assoc (select-keys x [:change :commit :parents :description :author :date])
                  :branches (vec (sort (branches c)))
                  :immutable? (boolean (frozen c)))))))
