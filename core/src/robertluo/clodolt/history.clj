(ns robertluo.clodolt.history
  "The operations of `robertluo.clodolt.changes`, where their logic is, done to a
  project `repo` ({:conn :immutable :author}); and what is told of its
  changes: stale uses, and what is against its decisions."
  (:require [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.rules :as rules]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.value :as value]))

;; ---------------------------------------------------------------------------
;; Change ids

(def ^:private digits
  "As jj: hex digits written z..k, so a change id never reads as a commit hash."
  "zyxwvutsrqponmlk")

(defn new-change-id []
  (let [bs (byte-array 16)]
    (.nextBytes (java.security.SecureRandom.) bs)
    (apply str (mapcat (fn [b] [(nth digits (bit-and (bit-shift-right b 4) 15)) (nth digits (bit-and b 15))]) bs))))

;; ---------------------------------------------------------------------------
;; Branches and commits

(defn- state [repo] (ops/state (:conn repo)))

(defn commits
  "Every commit some branch of the database at `conn` reaches: {id commit}."
  [conn]
  (changes/commits (ops/state conn)))

(defn immutable
  "The commits of `repo` that cannot be rewritten."
  [repo dag]
  (changes/immutable (ops/heads (:conn repo)) dag (:immutable repo)))

(defn resolve-rev
  "The commit `rev` names in `repo` (`changes/resolve-rev`)."
  [repo dag rev]
  (changes/resolve-rev (ops/heads (:conn repo)) dag rev))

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

(defn merge-graphs
  "Three-way merge of graphs, with units re-resolved where the merge needs it:
  merge3's answer."
  [base ours theirs opts]
  (let [{:keys [graph report] :as r} (merge/merge3 base ours theirs opts)]
    (if (seq (:re-resolve report))
      (assoc r :graph (project/re-resolve graph (:re-resolve report)))
      r)))

(declare violations)

(defn- env
  "What `changes` needs of the world, for `repo`, whose database is `db`."
  [repo db]
  (let [user (System/getProperty "user.name")
        {:user/keys [name email]} (:author repo)
        at (fn [s] (assoc repo :conn (value/->Value db s)))]
    {:graph-at (fn [s c] (graph-at (at s) c))
     :hold (fn [s c g]
             (let [[s id] (store/hold (value/->Value db s) (snapshot-of (at s) c) g)]
               [s {:snapshot id :code (store/code-id (value/->Value db s) id)}]))
     :merge merge-graphs
     :violations (fn [s bases c] (violations (at s) bases c))
     :no-code store/no-code
     :new-change-id new-change-id
     :author {:name (or name user) :email (or email (str user "@localhost"))}
     :now (java.util.Date.)
     :immutable (set (:immutable repo))}))

(defn- merge-base [repo a b]
  (changes/merge-base #(ops/commit (:conn repo) %) a b))

(defn- merged [repo ps]
  (changes/merged (env repo @(:conn repo)) (state repo) ps))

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
            under (:graph (merged repo (:parents x)))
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
                           (select-keys (:units (:graph (merged repo (:parents v)))) around))]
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
    (vec (for [c (changes/topo dag (remove frozen (keys dag))), s (stale-uses-in repo dag c)]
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

;; ---------------------------------------------------------------------------
;; Operations

(defn op!
  "Does operation `f` of `changes`, `(f env state)`, to `repo`, on behalf of its
  author. Answers its result."
  [{:keys [conn author] :as repo} f]
  (ops/op! conn (:user/name author) (fn [db s] (f (env repo db) s))))

(defn new! [repo revs {:keys [description]}] (op! repo #(changes/new-change %1 %2 revs description)))
(defn amend!
  ([repo rev f] (amend! repo rev f {}))
  ([repo rev f {:keys [description]}] (op! repo #(changes/amend %1 %2 rev f description))))
(defn describe! [repo rev description] (op! repo #(changes/describe %1 %2 rev description)))
(defn rebase! [repo rev dest] (op! repo #(changes/rebase %1 %2 rev dest)))
(defn edit! [repo change description dest] (op! repo #(changes/edit %1 %2 change description dest)))
(defn abandon! [repo rev] (op! repo #(changes/abandon %1 %2 rev)))
(defn squash! [repo rev] (op! repo #(changes/squash %1 %2 rev)))
(defn set-branch! [repo branch rev] (op! repo #(changes/set-branch %1 %2 branch rev)))
(defn delete-branch! [repo branch] (op! repo #(changes/delete-branch %1 %2 branch)))
(defn push! [repo moves protected?] (op! repo #(changes/push %1 %2 moves protected?)))
(defn fetch! [repo remote there moves] (op! repo #(changes/fetch %1 %2 remote there moves)))

(defn log
  "The changes some branch reaches, newest first (`changes/log`)."
  [repo]
  (changes/log (state repo) (:immutable repo)))
