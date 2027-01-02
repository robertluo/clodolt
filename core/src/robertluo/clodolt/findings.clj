(ns robertluo.clodolt.findings
  "What is told of changes: uses gone stale by a merge or a rebase, and what is
  against decisions. Pure, on the state `robertluo.clodolt.changes` works on.

  `env` is that of `changes`, and
    :units-at (fn [state commit ids]) {id unit}, those of them that are there
    :found    (fn [state commit where]) what a rule finds in a commit's code, a
              set, as `robertluo.clodolt.rules/found` answers
    :found-in (fn [where example]) the names of what it finds in an example of it
    :checks   {name (fn [state commit])}, what a program tells of a commit: what is
              found in it, nil when that is not worked out yet (docs/checks.md)"
  (:require [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.decisions :as decisions]))

;; ---------------------------------------------------------------------------
;; Stale uses

(defn stale-uses
  "`clj/stale-uses` of merging commits `a` and `b`, `:side` being the change
  at the one that added the uses; with `merged`, a commit made of their
  merge, those still in it."
  [{:keys [graph-at]} s a b merged]
  (let [base (changes/merge-base #(changes/commit s %) a b)
        side {:ours (:change (changes/commit s a)) :theirs (:change (changes/commit s b))}]
    (mapv #(update % :side side)
          (clj/stale-uses (if base (graph-at s base) {}) (graph-at s a) (graph-at s b) (some->> merged (graph-at s))))))

(defn- grounds
  "The versions change `x` (a commit) had here up to it, the last of each
  stretch in which it sat on the same code: a rebase begins another."
  [s x]
  (->> (changes/versions s (:change x))
       (filter #(and (<= (:at %) (:at x)) (seq (:parents %))))
       (partition-by (fn [v] (mapv #(:code (changes/commit s %)) (:parents v))))
       (mapv last)))

(defn- rebased-stale-uses
  "`clj/stale-since` of the change at commit `c`: its versions are kept,
  and of them only the units that matter are read."
  [{:keys [graph-at units-at] :as env} s c]
  (let [x (changes/commit s c)
        vs (grounds s x)]
    (when (next vs)
      (clj/stale-since
       (:graph (changes/merged env s (:parents x))) (graph-at s c)
       (for [{:keys [commit parents]} vs]
         {:had #(units-at s commit %)
          :on #(if (next parents)
                 (select-keys (:units (:graph (changes/merged env s parents))) %)
                 (units-at s (first parents) %))})))))

(defn stale-uses-in
  "The stale uses in the change at commit `c`: what is left of those its merge
  made, and its rebases. A rebase merges what the change did with what it
  sits on now."
  [env s c]
  (let [{[a b] :parents :keys [change]} (changes/commit s c)
        side {:ours (:change (changes/commit s a)) :theirs change}]
    (vec (distinct (concat (when b (stale-uses env s a b c))
                           (map #(update % :side side) (rebased-stale-uses env s c)))))))

(defn open-changes
  "The commits that can be rewritten, parents first."
  [{:keys [immutable]} s]
  (let [dag (changes/commits s)]
    (changes/topo dag (remove (changes/immutable (changes/heads s) dag immutable) (keys dag)))))

;; ---------------------------------------------------------------------------
;; Decisions, and what is against them

(defn told-of
  "What a rule `found` in graph `g`: [{:in :name :file :with}]."
  [g found]
  (let [named (fn [[kind id]]
                (case kind
                  :unit (clj/entry g (get-in g [:units id]))
                  :var (let [v (get-in g [:vars id])]
                         {:in {:var/id id} :name (str (get-in g [:namespaces (:ns v) :name]) "/" (:name v))
                          :file (get-in g [:files (get-in g [:units (:unit v) :file]) :path])})
                  :ns {:in {:ns/id id} :name (get-in g [:namespaces id :name])
                       :file (some #(when (= id (:ns %)) (:path %)) (vals (:files g)))}))
        kinds [[:unit :unit/id] [:var :var/id] [:ns :ns/id]]
        entry (fn [x]
                (let [[one & more] (for [[kind k] kinds :when (x k)] (named [kind (x k)]))]
                  (cond-> one (seq more) (assoc :with (mapv :name more)))))]
    (vec (sort-by (juxt (comp str :file) :name (comp str :with)) (map entry found)))))

(defn against-decisions
  "What in graph `g` its decisions are against, `find` answering what a rule
  finds: [{:decision :name :why :enforced? :found [{:in :name :file :with}]}],
  those of which something was found, or whose rule is wrong, `:error` saying
  why: it does not run, or is not as its examples say, which `(unlike
  decision)` tells."
  [g find unlike]
  (vec (for [{:keys [id name why where enforced?] :as d} (sort-by :name (vals (:decisions g)))
             :when where
             :let [{:keys [found error]} (try {:found (find where) :error (unlike d)}
                                              (catch Exception e {:error (or (ex-message e) (str (class e)))}))]
             :when (or error (seq found))]
         (cond-> {:decision id :name name :why why :enforced? (boolean enforced?) :found (told-of g found)}
           error (assoc :error error)))))

(defn by-rules
  "What in commit `c` the decisions there are against (`against-decisions`), and
  is in none of the commits `bases` by the same rules; nor is it told of a rule
  that is not as its examples say, where one of those has it so."
  [{:keys [graph-at found found-in no-code]} s bases c]
  (let [found-at (fn [c where] (if (= no-code (:code (changes/commit s c))) #{} (found s c where)))]
    (against-decisions (graph-at s c)
                       (fn [where]
                         (reduce (fn [left b] (if (seq left) (reduce disj left (found-at b where)) left))
                                 (found-at c where) bases))
                       (fn [{:keys [id where] :as d}]
                         (when-not (some #(some-> (get-in (graph-at s %) [:decisions id]) (decisions/same-rule? d)) bases)
                           (decisions/disagreement (partial found-in where) d))))))

(defn known-by
  "`(fn [commit])`: what check `ask` is known to find there; nothing where
  there is no code."
  [{:keys [no-code]} s ask]
  (fn [c] (if (= no-code (:code (changes/commit s c))) [] (ask s c))))

(defn wanting
  "The commit to be worked out next, for it to be told what `c` adds to
  `bases`; nil when that can be told. `known` is as `added` has it."
  {:examples {[{} [:b] :c] :c, [{:c []} [:b] :c] nil, [{:c [{:in 1}]} [:a :b] :c] :a, [{:c [{:in 1}] :a []} [:a :b] :c] :b, [{:c [{:in 1}] :b []} [:b] :c] nil}}
  [known bases c]
  (let [found (known c)]
    (cond (nil? found) c
          (seq found) (first (filter (comp nil? known) bases)))))

(defn- added
  "What is found in `c` and in none of `bases`, `(known x)` answering what is
  in one; nil when that cannot be told yet. Where nothing is found the others
  are not asked."
  {:examples {[{:c [{:in 1 :name "f" :why "x"} {:in 2 :name "g"}] :b [{:in 1 :name "f" :why "y"}]} [:b] :c] [{:in 2 :name "g"}]
              [{:c []} [:b] :c] [], [{:c [{:in 1 :name "f"}]} [:b] :c] nil, [{:b []} [:b] :c] nil, [{:c [{:in 1 :name "f"}]} [] :c] [{:in 1 :name "f"}]}}
  [known bases c]
  (let [what (juxt :in :name), found (known c)]
    (if (empty? found)
      (some-> found vec)
      (let [before (map known bases)]
        (when (every? some? before) (vec (remove (comp (into #{} (mapcat (partial map what)) before) what) found)))))))

(defn unchecked
  "The decisions of graph `g` with a check, as violations of which nothing is
  known."
  [g]
  (vec (for [{:keys [id name why check enforced?]} (sort-by :name (vals (:decisions g))) :when check]
         {:decision id :name name :why why :enforced? (boolean enforced?) :check check :found [] :state :unknown})))

(defn by-checks
  "What in commit `c` the checks its decisions name find, and did in none of
  the commits `bases`: as `against-decisions` answers, with `:check`, and
  `:state :unknown` where it is not worked out yet. A check that is not here,
  or fails, is an `:error`."
  [{:keys [graph-at checks] :as env} s bases c]
  (vec (for [{:keys [check] :as v} (unchecked (graph-at s c))
             :let [ask (get checks check)
                   {:keys [found error]} (if ask
                                           (try {:found (added (known-by env s ask) bases c)} (catch Exception e {:error (or (ex-message e) (str (class e)))}))
                                           {:error (str "no check " check " is here")})]
             :when (or error (nil? found) (seq found))]
         (cond-> (assoc v :found (or found []))
           error (assoc :error error)
           (or error found) (dissoc :state)))))

(defn together "Violations by rules and by checks, as one list." [& vs] (vec (sort-by :name (apply concat vs))))

(defn violations
  "What in commit `c` its decisions are against and was in none of the commits
  `bases`, by rules and by checks."
  [env s bases c]
  (together (by-rules env s bases c) (by-checks env s bases c)))
