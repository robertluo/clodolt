(ns robertluo.clodolt.findings
  "What is told of changes: uses gone stale by a merge or a rebase, and what is
  against decisions. Pure, on the state `robertluo.clodolt.changes` works on.

  `env` is that of `changes`, and
    :units-at (fn [state commit ids]) {id unit}, those of them that are there
    :found    (fn [state commit where]) what a rule finds in a commit's code, a
              set, as `robertluo.clodolt.rules/found` answers
    :found-in (fn [where example]) the names of what it finds in an example of it"
  (:require [robertluo.clodolt.clojure.affected :as affected]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.decisions :as decisions]))

;; ---------------------------------------------------------------------------
;; Stale uses

(defn stale-uses
  "`affected/stale-uses` of merging commits `a` and `b`, `:side` being the change
  at the one that added the uses; with `merged`, a commit made of their
  merge, those still in it."
  [{:keys [graph-at]} s a b merged]
  (let [base (changes/merge-base #(changes/commit s %) a b)
        side {:ours (:change (changes/commit s a)) :theirs (:change (changes/commit s b))}]
    (mapv #(update % :side side)
          (affected/stale-uses (if base (graph-at s base) {}) (graph-at s a) (graph-at s b) (some->> merged (graph-at s))))))

(defn- grounds
  "The versions change `x` (a commit) had here up to it, the last of each
  stretch in which it sat on the same code: a rebase begins another."
  [s x]
  (->> (changes/versions s (:change x))
       (filter #(and (<= (:at %) (:at x)) (seq (:parents %))))
       (partition-by (fn [v] (mapv #(:code (changes/commit s %)) (:parents v))))
       (mapv last)))

(defn- rebased-stale-uses
  "The stale uses the rebases of the change at commit `c` made, `:side` :theirs
  for its own. What it did was written for what it sat on when it first did
  that: its versions, which are kept, tell. Of those only the units that
  matter are read."
  [{:keys [graph-at units-at] :as env} s c]
  (let [x (changes/commit s c)
        vs (grounds s x)]
    (when (next vs)
      (let [g (graph-at s c)
            under (:graph (changes/merged env s (:parents x)))
            ;; {version units}, what it did by the version that has it first
            written (loop [[v & more] vs, left (affected/done-in under g), written []]
                      (if (or (nil? v) (empty? left))
                        written
                        (let [there (units-at s (:commit v) left)
                              ids (set (filter #(affected/same? g (there %) (get-in g [:units %])) left))]
                          (recur more (reduce disj left ids) (cond-> written (seq ids) (conj [v ids]))))))]
        (for [[v ids] written
              :when (not= v (peek vs))
              :let [around (affected/around under g ids)
                    then (if-let [[p] (when-not (next (:parents v)) (:parents v))]
                           (units-at s p around)
                           (select-keys (:units (:graph (changes/merged env s (:parents v)))) around))]
              stale (affected/stale-since under g ids around then)]
          stale)))))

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

(defn violations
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
