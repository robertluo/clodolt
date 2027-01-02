(ns robertluo.clodolt.changes
  "Changes, commits, branches and operations, as in jj (docs/data-model.md):
  all of their logic, pure. A change keeps its id while its commit is
  rewritten; rewriting a commit rebases every commit some branch reaches that
  descends from it, and moves the branches along. A change no named branch
  reaches is kept by a hidden branch, `clodolt/change/<id>`. Commits a
  protected branch or a remote's reaches cannot be rewritten.

  A project is a state:
    {:heads {branch commit}, :commits {id commit}, :ops [operation], newest
     first; :made {id commit}, those not stored yet; :entries [entry], what was
     done to it since it was read}
  :heads, :commits and :ops may be delays. A commit is {:commit :code :snapshot
  :parents :change :description :author :email :date :at}.

  An operation takes a state and answers {:state :entry :result}, or throws
  and nothing happened. What it needs of the world is `env`, functions mostly:
    :graph-at      (fn [state commit]) the code of a commit
    :hold          (fn [state commit code]) [state {:snapshot :code :kinds}], the
                   state with `code` in it, made from that of `commit`
    :merge         (fn [base ours theirs opts]) {:graph :report}
    :violations    (fn [state bases commit]) what is against decisions
    :new-change-id (fn []) an id
    :no-code       the :code of a commit that holds none
    :author {:name :email}, :now a Date, :immutable #{branch}
  What code is, only those know."
  (:require [clojure.string :as str])
  (:import (java.security MessageDigest)
           (java.util Date HexFormat)))

(defn short-id [id] (subs (str id) 0 (min 12 (count (str id)))))

(defn- refuse
  ([message] (throw (ex-info message {})))
  ([type message] (throw (ex-info message {:type type}))))

;; ---------------------------------------------------------------------------
;; Reading a state

(defn heads [s] (force (:heads s)))

(defn commit
  "Commit `id`, whether a branch reaches it or not, or nil."
  [s id]
  (or (get (:made s) id) (get (force (:commits s)) id)))

(defn versions
  "The commits change `change` has had, in the order they got here."
  [s change]
  (sort-by :at (filter #(= change (:change %)) (vals (merge (force (:commits s)) (:made s))))))

(defn ancestors-of
  "The commits of `dag` reachable from `hs`, `hs` included."
  [dag hs]
  (loop [todo (vec hs), seen #{}]
    (if-let [c (peek todo)]
      (if (seen c)
        (recur (pop todo) seen)
        (recur (into (pop todo) (:parents (dag c))) (conj seen c)))
      seen)))

(defn commits
  "Every commit some branch reaches: {id commit}."
  [s]
  (into {} (map (juxt identity #(commit s %))) (ancestors-of #(commit s %) (vals (heads s)))))

(defn- children [dag]
  (reduce (fn [m [c p]] (update m p (fnil conj #{}) c)) {}
          (for [{:keys [commit parents]} (vals dag), p parents] [commit p])))

(defn- descendants-of
  "The commits descending from `c`, `c` included, `kids` being {commit children}."
  [kids c]
  (ancestors-of (fn [x] {:parents (kids x)}) [c]))

(defn topo
  "Commits `cs` of `dag`, parents before children."
  [dag cs]
  (let [cs (set cs)]
    (letfn [(visit [[out seen] c]
              (if (or (not (cs c)) (seen c))
                [out seen]
                (let [[out seen] (reduce visit [out (conj seen c)] (:parents (dag c)))]
                  [(conj out c) seen])))]
      (first (reduce visit [[] #{}] (sort cs))))))

;; ---------------------------------------------------------------------------
;; Branches

(def ^:private hidden-prefix "clodolt/change/")
(defn hidden? [branch] (str/starts-with? branch hidden-prefix))
(defn- hidden-name [change] (str hidden-prefix change))

(defn remote-branch?
  "Whether `branch` is where a remote's was when last seen: `main@origin`."
  [branch]
  (str/includes? branch "@"))

(defn named
  "The branch here that says where `branch` of `remote` was when last seen."
  [branch remote]
  (str branch "@" remote))

(defn seen
  "Where the branches of `remote` were when last seen: {branch commit}."
  [s remote]
  (let [end (str "@" remote)]
    (into {} (for [[b h] (heads s) :when (str/ends-with? b end)] [(subs b 0 (- (count b) (count end))) h]))))

(defn check-branch-name
  "Throws unless `branch` is one a person may make and move."
  [branch]
  (when-let [why (cond (str/blank? branch) "A branch needs a name"
                       (hidden? branch) "Hidden branches are CloDolt's own"
                       (remote-branch? branch) (str "Branch " branch " follows a remote: only fetch and push move it"))]
    (refuse :forbidden why)))

(defn immutable
  "The commits that cannot be rewritten: those a branch in `protected` reaches,
  or a remote's, since others have them, and root commits."
  [heads dag protected]
  (into (set (for [[h c] dag :when (empty? (:parents c))] h))
        (ancestors-of dag (for [[b h] heads :when (or (contains? protected b) (remote-branch? b))] h))))

(defn resolve-rev
  "The commit `rev` names: a branch, a change id (or a prefix of one) or a
  commit hash (or a prefix of one)."
  [heads dag rev]
  (let [by-change (when (re-matches #"[k-z]+" rev)
                    (group-by :change (filter #(str/starts-with? (:change %) rev) (vals dag))))
        by-hash (filter #(str/starts-with? % rev) (keys dag))
        [[change cs]] (seq by-change)]
    (cond
      (heads rev) (heads rev)
      (next by-change) (refuse (str "Change id " rev " is ambiguous"))
      (next cs) (throw (ex-info (str "Change " change " is divergent: " (count cs) " commits, say which: " (str/join ", " (sort (map #(subs (:commit %) 0 (min 8 (count (:commit %)))) cs)))) {:commits (mapv :commit cs)}))
      cs (:commit (first cs))
      (next by-hash) (refuse (str "Commit " rev " is ambiguous"))
      (seq by-hash) (first by-hash)
      :else (throw (ex-info (str "No branch, change or commit " rev) {:rev rev})))))

(defn- the
  "What `rev` names: [dag commit-id commit]."
  [s rev]
  (let [dag (commits s), c (resolve-rev (heads s) dag rev)]
    [dag c (dag c)]))

(defn log
  "The changes some branch reaches, newest first: [{:change :commit :parents
  :description :author :date :branches :immutable?}]."
  [s protected]
  (let [dag (commits s)
        frozen (immutable (heads s) dag protected)
        branches (update-vals (group-by val (remove (comp hidden? key) (heads s))) #(vec (sort (map key %))))]
    (vec (for [c (rseq (vec (topo dag (keys dag))))]
           (assoc (select-keys (dag c) [:change :commit :parents :description :author :date])
                  :branches (branches c [])
                  :immutable? (contains? frozen c))))))

(defn says?
  "Whether change `c`, as `log` has it, is what `text` asks for: each word of it is in
  the change's description or a branch's name, or starts its id, whatever the case."
  {:examples {[{:change "kmoq" :description "Fix the Cut" :branches ["main"]} "cut fix"] true
              [{:change "kmoq" :description "Fix" :branches ["main"]} "MAI fix"] true
              [{:change "kmoq" :description "Fix" :branches []} "kmo"] true, [{:change "kmoq" :description "Fix" :branches []} "moq"] false
              [{:change "kmoq" :description "Fix" :branches []} "fix cut"] false, [{:change "kmoq" :description nil :branches []} " "] true}}
  [{:keys [change description branches]} text]
  (let [said (map str/lower-case (cons (or description "") branches))]
    (every? (fn [w] (or (str/starts-with? change w) (boolean (some #(str/includes? % w) said))))
            (remove str/blank? (str/split (str/lower-case text) #"\s+")))))

(defn moves
  "How branches go from `a` to `b`: [[branch from to]], nil for a branch
  missing on that side."
  [a b]
  (for [br (sort (distinct (concat (keys a) (keys b))))
        :when (not= (get a br) (get b br))]
    [br (get a br) (get b br)]))

(defn before-moves
  "Where branches were before `changes` took them to `heads`."
  [heads changes]
  (reduce (fn [m [b from _]] (if from (assoc m b from) (dissoc m b))) heads changes))

(defn reached
  "The commits of `made` ({id commit}) reached from commits `ids` through
  commits of `made` alone."
  [made ids]
  (select-keys made (ancestors-of made (filter made ids))))

(defn- point
  "State `s` with `branch` at commit `c`, made when missing; nil deletes it."
  [s branch c]
  (when (and c (nil? (commit s c))) (throw (ex-info (str "No commit " c) {:commit c})))
  (assoc s :heads (if c (assoc (heads s) branch c) (dissoc (heads s) branch))))

(defn- points [s m] (reduce-kv point s m))

(defn- normalized
  "State `s` with a hidden branch on each commit that no other branch reaches
  and that a hidden branch reached, named after its change; and no others."
  [s]
  (let [dag (commits s)
        {hidden true, shown false} (group-by (comp hidden? key) (heads s))
        tips (set (vals hidden))
        covered (into (ancestors-of dag (vals shown)) (ancestors-of dag (mapcat (comp :parents dag) tips)))
        kept (remove covered tips)
        times (frequencies (map (comp :change dag) kept))
        name-of (fn [h] (let [change (:change (dag h))]
                          (hidden-name (if (< 1 (times change)) (str change "-" (subs h 0 8)) change))))]
    (assoc s :heads (into (into {} shown) (map (juxt name-of identity)) kept))))

;; ---------------------------------------------------------------------------
;; Content

(defn- seeded-ids
  "A source of ids that is the same for the same `seed`: merging the same
  commits twice makes the same conflict ids."
  [seed]
  (let [r (java.util.Random. (hash seed))]
    #(java.util.UUID. (.nextLong r) (.nextLong r))))

(defn merge-base
  "The nearest commit both `a` and `b` descend from, or nil: of several, none
  descending from another, the latest. `commit` answers one by its id."
  [commit a b]
  (let [from-b (ancestors-of commit [b])
        common (set (filter from-b (ancestors-of commit [a])))
        above (ancestors-of commit (mapcat (comp :parents commit) common))]
    (last (sort-by (comp (juxt :date :commit) commit) (remove above common)))))

(defn- label [s c]
  (if-let [x (commit s c)] (str "change " (subs (:change x) 0 8)) (str "commit " (subs c 0 8))))

(defn merged
  "The content of a change with parents `ps` (one or two commits): the merge's
  answer, conflicts included."
  [{:keys [graph-at merge]} s ps]
  (case (count ps)
    1 {:graph (graph-at s (first ps)) :report {:conflicts [] :repairs []}}
    2 (let [[a b] ps
            base (merge-base #(commit s %) a b)]
        (merge (if base (graph-at s base) {}) (graph-at s a) (graph-at s b)
               {:labels {:ours (label s a) :theirs (label s b)}
                :id-fn (seeded-ids [base a b])}))
    (throw (ex-info "A change has one or two parents" {:parents ps}))))

;; ---------------------------------------------------------------------------
;; Making commits

(defn commit-id
  "A hash of what commit `c` says, its code and its parents included, and
  nothing of how it is stored: the same on every machine."
  [{:keys [code parents change description author email ^Date date]}]
  (let [text (binding [*print-length* nil, *print-level* nil]
               (pr-str [code (vec parents) change description author email (.getTime date)]))]
    (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-1") (.getBytes ^String text "UTF-8")))))

(def ^:private not-stored "Where `:at` starts for commits not stored yet: after any that is." (bit-shift-left 1 60))

(defn with-commit
  "State `s` holding commit `c`, and its id. One there already is the same."
  [s c]
  (let [id (or (:commit c) (commit-id c))]
    [(if (commit s id) s (assoc-in s [:made id] (assoc c :commit id :at (+ not-stored (count (:made s)))))) id]))

(defn- committed
  "State `s` with a commit on `parents` holding `:graph`, or the code of commit
  `:same-as`; and its id. Who made it and when are kept when it is rewritten."
  [{:keys [hold now] me :author} s {:keys [parents graph same-as change description author email date]}]
  (let [[s code] (if graph (hold s (first parents) graph) [s (select-keys (commit s same-as) [:snapshot :code :kinds])])]
    (with-commit s (merge code {:parents (vec parents) :change change :description (str/trimr (str description))
                                :author (or author (:name me))
                                :email (or (when author email) (:email me))
                                :date (or date now)}))))

(defn received?
  "Whether commit `c`, made on another machine, is new here. Throws unless its
  id is what it says and its parents are here."
  [s {:keys [parents] id :commit :as c}]
  (cond
    (commit s id) false
    (not= id (commit-id c)) (refuse :invalid-mutation (str "Commit " id " is not what it says it is"))
    (not (<= 1 (count parents) 2)) (refuse :invalid-mutation (str "Commit " id " needs one or two parents"))
    (not-every? #(commit s %) parents) (refuse :invalid-mutation (str "The parents of commit " id " are not here"))
    :else true))

;; ---------------------------------------------------------------------------
;; Rewriting

(defn- stand-ins
  "What stands for commit `p`: its rewritten one, or its parents' when it is
  abandoned."
  [dag edits new-of p]
  (cond (= :abandon (edits p)) (mapcat #(stand-ins dag edits new-of %) (:parents (dag p)))
        (new-of p) [(new-of p)]
        :else [p]))

(defn- rewritten
  "[state new-of] with commit `c` rewritten: as its edit says, on what stands
  for its parents, what it did merged into them when their code differs."
  [env dag edits [s new-of] c]
  (let [{was :parents :as old} (dag c)
        e (edits c)
        parents (vec (distinct (mapcat #(stand-ins dag edits new-of %) (or (:parents e) was))))
        codes (fn [ps] (map #(:code (commit s %)) ps))
        content (cond
                  (:graph e) {:graph (:graph e)}
                  (:same-as e) {:same-as (:same-as e)}
                  (= (codes parents) (codes was)) {:same-as c}
                  :else {:graph (:graph ((:merge env) (:graph (merged env s was)) (:graph (merged env s parents))
                                                      ((:graph-at env) s c)
                                                      {:labels {:ours "rebased onto" :theirs (label s c)}
                                                       :id-fn (seeded-ids [c parents])}))})
        [s id] (committed env s (merge (select-keys old [:change :author :email :date]) content
                                       {:parents parents :description (or (:description e) (:description old))}))]
    [s (assoc new-of c id)]))

(defn- rewrite
  "Rewrites commits by `edits` and rebases every commit some branch reaches
  that descends from them, moving branches along. `edits` is {commit edit};
  an edit is :abandon or {:parents :graph :same-as :description}: new
  parents, new content (code, or another commit's), a new description.
  Answers [state {old-commit new-commit}]."
  [env s edits]
  (let [dag (commits s)
        frozen (immutable (heads s) dag (:immutable env))
        _ (when-let [c (some frozen (keys edits))]
            (throw (ex-info (str "Change " (short-id (:change (dag c))) " is immutable") {:commit c})))
        abandoned? #(= :abandon (edits %))
        kids (children dag)
        [s new-of] (reduce (partial rewritten env dag edits) [s {}]
                           (remove abandoned? (topo dag (mapcat #(descendants-of kids %) (keys edits)))))
        instead #(stand-ins dag edits new-of %)
        ;; a merge abandoned: what reached it is at its first parent now, the
        ;; others are kept too
        others (for [c (filter abandoned? (keys edits)), p (rest (instead c))]
                 [(hidden-name (str (:change (commit s p)) "-" (subs p 0 8))) p])]
    [(-> s
         (points (update-vals (heads s) (comp first instead)))
         (points (into {} others))
         normalized)
     new-of]))

(defn- did [s kind description {:keys [change] :as result}]
  {:state s :result result :entry {:kind kind :change change :description description}})

(defn- rewriting
  "Operation `kind`, `verb` its change `:change`: `edits` done. Its result says
  where commit `c` went, and how many were rebased."
  [env s kind verb c {:keys [change]} edits]
  (let [[s new-of] (rewrite env s edits)]
    (did s kind (str verb " change " (short-id change))
         {:change change :commit (new-of c) :rebased (dec (count new-of))})))

(defn put
  "Makes `graph` the content of the change whose commit is `c`; when `c` is
  immutable, of a new change on top of it instead, and then moves `branch`
  along if it pointed at `c` and is not protected. Answers [state {:change
  :commit}]."
  [{:keys [new-change-id] protected :immutable :as env} s c graph branch]
  (let [dag (commits s)]
    (if-not ((immutable (heads s) dag protected) c)
      (let [[s new-of] (rewrite env s {c {:graph graph}})]
        [s {:change (:change (dag c)) :commit (new-of c)}])
      (let [change (new-change-id)
            [s id] (committed env s {:parents [c] :graph graph :change change})
            along? (and branch (= c ((heads s) branch)) (not (contains? protected branch)) (not (remote-branch? branch)))]
        [(normalized (cond-> (point s (hidden-name change) id) along? (point branch id)))
         {:change change :commit id}]))))

;; ---------------------------------------------------------------------------
;; Operations on changes

(defn new-change
  "A new change on top of `revs` (one, or two for a merge)."
  [{:keys [new-change-id] :as env} s revs description]
  (let [dag (commits s)
        ps (mapv #(resolve-rev (heads s) dag %) revs)
        change (new-change-id)
        {:keys [graph report]} (when (= 2 (count ps)) (merged env s ps))
        [s c] (committed env s (merge {:parents ps :change change :description description}
                                      (if graph {:graph graph} {:same-as (first ps)})))]
    (did (normalized (point s (hidden-name change) c)) :new (str "New change " (short-id change))
         {:change change :commit c
          :conflicts (vec (:conflicts report)) :repairs (vec (:repairs report))
          :re-resolved (count (:re-resolve report))})))

(defn amend
  "Changes the content of the change at `rev` to `(f code)`, rebasing its
  descendants. `description` says what that did."
  [env s rev f description]
  (let [[_ c {:keys [change] :as x}] (the s rev)
        g ((:graph-at env) s c)
        g2 (f g)
        what (str (or description "Amend") " in")]
    (if (= g g2)
      (did s :amend (str what " change " (short-id change)) {:change change :commit c :rebased 0})
      (rewriting env s :amend what c x {c {:graph g2}}))))

(defn describe
  "Sets the description of the change at `rev`."
  [env s rev description]
  (let [[_ c x] (the s rev)]
    (rewriting env s :describe "Describe" c x {c {:description description}})))

(defn abandon
  "Drops the change at `rev`: its children are rebased onto its parents, its
  branches move to its first parent."
  [env s rev]
  (let [[_ c {:keys [change]}] (the s rev)
        [s new-of] (rewrite env s {c :abandon})]
    (did s :abandon (str "Abandon change " (short-id change)) {:change change :rebased (count new-of)})))

(defn squash
  "Folds the change at `rev` into its parent, which takes both descriptions."
  [env s rev]
  (let [[dag c {:keys [change parents description]}] (the s rev)
        _ (when-not (= 1 (count parents)) (refuse "Only a change with one parent can be squashed"))
        [p] parents
        into-change (:change (dag p))
        [s new-of] (rewrite env s {c :abandon
                                   p {:same-as c
                                      :description (str/join "\n\n" (remove str/blank? [(:description (dag p)) description]))}})]
    (did s :squash (str "Squash change " (short-id change) " into " (short-id into-change))
         {:change change :into into-change :commit (new-of p) :rebased (dec (count new-of))})))

(defn stack
  "The changes after the one at `from` up to the one at `to`, newest first, each
  the only parent's child: {:base change-id :changes [change-id]}. Refused when
  they are no such line."
  [s from to]
  (let [[dag base {:keys [change]}] (the s from)
        [_ top] (the s to)]
    (loop [c top, line []]
      (let [{:keys [parents] :as x} (dag c)]
        (cond
          (and (= c base) (seq line)) {:base change :changes line}
          (= c base) (refuse :invalid-mutation (str from " and " to " are the same change"))
          (empty? parents) (refuse :invalid-mutation (str to " is not on top of " from))
          (next parents) (refuse :invalid-mutation (str "Change " (short-id (:change x)) ", between " from " and " to ", is a merge"))
          :else (recur (first parents) (conj line (:change x))))))))

(defn rebase
  "Moves the change at `rev`, and its descendants, onto `dest`."
  [env s rev dest]
  (let [[dag c x] (the s rev)
        d (resolve-rev (heads s) dag dest)]
    (when ((descendants-of (children dag) c) d)
      (refuse "Cannot rebase a change onto its own descendant"))
    (rewriting env s :rebase "Rebase" c x {c {:parents [d]}})))

(defn edit
  "Describes the change at `rev` as `description`, when not nil, and rebases it
  onto `dest`, when not nil: one operation."
  [env s rev description dest]
  (let [[_ c {:keys [change]}] (the s rev)
        steps (cond-> [] description (conj #(describe env %1 %2 description)) dest (conj #(rebase env %1 %2 dest)))
        ;; by its commit, which each step makes another: its id may name several
        [s] (reduce (fn [[s c] f] (let [{:keys [state result]} (f s c)] [state (:commit result)])) [s c] steps)]
    (did s :change
         (str (cond (not dest) "Describe" description "Describe and rebase" :else "Rebase") " change " (short-id change))
         {:change change})))

;; ---------------------------------------------------------------------------
;; Operations on branches

(defn- keep-decisions
  "Throws when protected `branch` moving from commit `from` to `to` would bring
  it something an enforced decision there is against. One that held no code has
  nothing to keep to yet."
  [{:keys [violations no-code]} s branch from to]
  (when-let [broken (when (and from (not= from to) (not= no-code (:code (commit s from)))) (seq (filter :enforced? (violations s [from] to))))]
    (let [told (fn [{:keys [name found error check state]}]
                 (cond
                   (= :unknown state) (str "what \"" name "\" finds is not worked out yet, for it or for where " branch " is")
                   (and error check) (str "\"" name "\" cannot be told (" error ")")
                   error (str "the rule of \"" name "\" is wrong (" error ")")
                   :else (str "\"" name "\" is against " (str/join ", " (map :name (take 5 found)))
                              (when (< 5 (count found)) (str " and " (- (count found) 5) " more")))))]
      (throw (ex-info (str "Branch " branch " keeps to what is decided: " (str/join "; " (map told broken)))
                      {:type :invalid-mutation :violations (vec broken)})))))

(defn- forward?
  "Whether commit `to` descends from `from`, or is it."
  [s from to]
  (contains? (ancestors-of #(commit s %) [to]) from))

(defn set-branch
  "Points branch `branch` at `rev`, making it when missing. A protected branch
  only moves forward."
  [{protected :immutable :as env} s branch rev]
  (let [[_ c {:keys [change]}] (the s rev)
        now ((heads s) branch)]
    (check-branch-name branch)
    (when (contains? protected branch)
      (when (and now (not (forward? s now c)))
        (refuse (str "Branch " branch " is protected: it only moves forward")))
      (keep-decisions env s branch now c))
    (did (normalized (point s branch c)) :branch (str "Point " branch " at change " (short-id change))
         {:branch branch :change change :commit c})))

(defn delete-branch
  "Deletes branch `branch`; its changes stay (on a hidden branch if need be)."
  [{protected :immutable} s branch]
  (check-branch-name branch)
  (let [h (or ((heads s) branch) (refuse (str "No branch " branch)))]
    (when (contains? protected branch) (refuse (str "Branch " branch " is protected")))
    (did (normalized (-> s (point (hidden-name (:change (commit s h))) h) (point branch nil)))
         :branch (str "Delete branch " branch) {:branch branch})))

(defn push
  "Moves branches to commits received: `moves` is {branch {:from :to}}, `:from`
  where the sender saw it (nil: it was not there). Refused whole when a
  branch is elsewhere by now, or would not move forward; and when it is
  protected, unless `protected?`."
  [{protected :immutable :as env} s moves protected?]
  (doseq [[b {:keys [from to]}] moves
          :let [now ((heads s) b)]]
    (check-branch-name b)
    (when (and (contains? protected b) (not protected?)) (refuse :forbidden (str "Branch " b " is protected")))
    (when (not= now from) (refuse :invalid-mutation (str "Branch " b " has moved: fetch first")))
    (when-not (commit s to) (refuse :invalid-mutation (str "No commit " to)))
    (when (and now (not (forward? s now to))) (refuse :invalid-mutation (str "Branch " b " only moves forward by a push")))
    (when (contains? protected b) (keep-decisions env s b now to)))
  {:state (normalized (points s (update-vals moves :to)))
   :result moves
   :entry {:kind :push :description (str "Push of " (str/join ", " (sort (keys moves))))}})

(defn reaching
  "State `s` with a branch that reaches commit `c`, which one received may not
  have yet."
  [s c]
  (if (contains? (commits s) c) s (point s (hidden-name (:change (commit s c))) c)))

(defn same-code?
  "Whether commits `a` and `b`, both of state `s`, hold the same, ids and
  all."
  [s a b]
  (let [[a b] (map #(:code (commit s %)) [a b])] (and (some? a) (= a b))))

(defn fetch
  "Notes that the branches of `remote` are where `there` says, {branch commit},
  all of them, their commits being here; and moves local branches along:
  `moves` is as `push` has it. A local branch only moves forward, unless it was
  where the remote's was and is not protected: then it was rewritten there; or
  holds the same as the remote's does now, which went on from where it was."
  [{protected :immutable} s remote there moves]
  (let [was (seen s remote)]
    (doseq [[b c] there]
      (check-branch-name b)
      (when-not (commit s c) (refuse :invalid-mutation (str "No commit " c))))
    (doseq [[b {:keys [from to]}] moves
            :let [now ((heads s) b)]
            :when (not= now to)]
      (check-branch-name b)
      (when (not= to (there b)) (refuse :invalid-mutation (str "Branch " b " of " remote " is not at " to)))
      (when (or (nil? now) (not= now from)) (refuse :conflict (str "Branch " b " has moved meanwhile")))
      (when-not (or (forward? s now to) (and (= now (was b)) (not (contains? protected b))) (and (was b) (forward? s (was b) to) (same-code? s now to)))
        (refuse :invalid-mutation (str "Branch " b " holds what " (named b remote) " does not: merge it"))))
    (let [follow (fn [m] (update-keys m #(named % remote)))]
      {:state (normalized (-> s
                              (points (follow (update-vals was (constantly nil))))
                              (points (follow there))
                              (points (update-vals moves :to))))
       :entry {:kind :fetch :description (str "Fetch from " remote)}})))

;; ---------------------------------------------------------------------------
;; Operations on the log

(defn- op-told [{:keys [id description]}] (str (subs id 0 8) ": " description))

(defn- undo-target
  "The operation an undo undoes: the newest not undone yet, so that undoing
  again walks further back, as in jj."
  [ops]
  (loop [[o & more] ops, undone #{}]
    (cond (nil? o) nil
          (undone (:id o)) (recur more undone)
          (= :undo (:kind o)) (recur more (conj undone (:undoes o)))
          (= :init (:kind o)) nil
          :else o)))

(defn undo
  "Every branch back to where it was before the last operation not undone yet."
  [s]
  (let [o (or (undo-target (force (:ops s))) (refuse "Nothing to undo"))
        target (before-moves (:heads o) (:changes o))]
    {:state (assoc s :heads target)
     :result {:undone (select-keys o [:id :description]) :changes (vec (moves (heads s) target))}
     :entry {:kind :undo :undoes (:id o) :description (str "Undo " (op-told o))}}))

(defn restore
  "Every branch where operation `prefix` (its id or a prefix of it) left it."
  [s prefix]
  (let [[o & more] (filter #(str/starts-with? (:id %) prefix) (force (:ops s)))]
    (when-not o (refuse (str "No operation " prefix)))
    (when more (refuse (str "Operation " prefix " is ambiguous")))
    {:state (assoc s :heads (:heads o))
     :result {:restored (select-keys o [:id :description]) :changes (vec (moves (heads s) (:heads o)))}
     :entry {:kind :restore :restores (:id o) :description (str "Restore to " (op-told o))}}))

;; ---------------------------------------------------------------------------
;; What was done, as one operation

(defn step
  "What operation `f` makes of state `s`, noted in its :entries when branches
  moved."
  [s f]
  (let [{:keys [state entry] :as r} (f s)]
    (cond-> r (not= (heads s) (heads state)) (update-in [:state :entries] (fnil conj []) entry))))

(defn- entry-of
  "The one entry of the log for `entries`."
  [entries description]
  (let [[e & more] entries
        about (distinct (map :change entries))]
    (cond-> (if more
              {:kind :transact
               :change (when-not (next about) (first about))
               :description (str (count entries) " effects: " (str/join "; " (map :description (take 3 entries)))
                                 (when (< 3 (count entries)) "; …"))}
              e)
      description (assoc :description description))))

(defn finished
  "State `s`, which was `before`, with what was done to it one operation of the
  log, and that operation: `:id`, `:time` and `:user` are given, `description`
  says why, if given. No operation when no branch moved; `before` itself when
  nothing changed at all."
  [before s {:keys [description] :as given}]
  (let [moved (vec (moves (heads before) (heads s)))
        done (dissoc s :entries :received?)]
    (cond
      (seq moved) (let [op (merge {:undoes nil :restores nil :change nil} (entry-of (:entries s) description)
                                  (select-keys given [:id :time :user]) {:heads (heads s) :changes moved})]
                    [(assoc done :ops (delay (into [op] (force (:ops s))))) op])
      (or (:received? s) (not= (:settings s) (:settings before))) [done nil]
      :else [before nil])))
