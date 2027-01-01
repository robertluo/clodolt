(ns robertluo.clodolt.exchange
  "Commits between projects, as a server gives and takes them (docs/api.md,
  Commits), and the effects that bring one what another holds. A commit is the
  same on every machine, its id a hash of what it says; what goes over the wire
  is that and a pack, what its code changes from its first parent. Whoever
  receives one checks it against its id.

  Pure: an end of an exchange is told as {:branches {branch commit} :missing
  :packed :at}: `(missing branch since)` answers the commits it holds on `branch`
  that `since` do not reach, parents first; `(packed ids)` commits with their
  packs; `:at` where it is, {:url :project}, when that is elsewhere.
  `robertluo.clodolt.remote` makes them."
  (:require [clojure.set :as set]
            [robertluo.clodolt.changes :as changes]))

(defn- refuse
  ([msg] (refuse :invalid-mutation msg))
  ([type msg] (throw (ex-info msg {:type type}))))

(defn commit-entity
  "Commit `c` (as `ops/commit` answers it) as the API shows it."
  [{:keys [commit code parents change description author email date]}]
  {:commit/id commit :commit/code code :commit/parents parents :commit/change change
   :commit/description description :commit/author {:author/name author :author/email email} :commit/date date})

(defn missing
  "The commits of state `s` that commit `tip` descends from, itself included, and
  none of `since` do: parents first. Those of `since` that are not here are
  ignored."
  [s tip since]
  (let [commit #(changes/commit s %)
        theirs (changes/ancestors-of commit since)
        ours (remove theirs (changes/ancestors-of commit [tip]))]
    (mapv commit (changes/topo commit ours))))

(defn own
  "Those of `heads`, {branch commit}, that are a project's own to show."
  [heads]
  (into {} (remove (fn [[b _]] (or (changes/hidden? b) (changes/remote-branch? b)))) heads))

(def ^:private at-once "How many commits one request asks for." 16)

(defn asked
  "Commits `ids` as patterns asking for them with their packs, so many at once:
  [[pattern [[id symbol]]]], in their order, the symbol being what its answer is bound to."
  {:examples '{[["b" "a"]] [[{:commits {{:commit/id "b"} ?c0 {:commit/id "a"} ?c1}} [["b" c0] ["a" c1]]]]}}
  [ids]
  (for [part (partition-all at-once ids)
        :let [vars (vec (map-indexed (fn [i id] [id (symbol (str "c" i))]) part))]]
    [{:commits (into {} (for [[id v] vars] [{:commit/id id} (symbol (str "?" v))]))} vars]))

;; ---------------------------------------------------------------------------
;; What one is to bring the other

(defn- followed
  "What a fetch does to local branch `b`, at `here`, when the remote's went
  from `was` to `there`: :same, :moved (to be), :ahead, :diverged, or
  :untracked when there is none. `same?` is whether two commits hold the
  same."
  [immutable commit same? b here was there]
  (let [above? (fn [x y] ((changes/ancestors-of commit [y]) x))]
    (cond (nil? here) :untracked
          (= here there) :same
          (above? here there) :moved
          (above? there here) :ahead
          ;; rewritten there, and nothing of ours on it
          (and (= here was) (not (contains? immutable b))) :moved
          ;; what is ours was folded into one there, say: nothing is lost, and
          ;; nothing was rewritten there
          (and was (above? was there) (same? here there)) :moved
          :else :diverged)))

(defn- standing
  "How branch `b` is here, at `here`, and there, at `there`, each nil where it
  is not: {:state :ahead :behind}, the two counted in commits. `was` is where
  it was there before it was rewritten."
  [commit here there was]
  (let [above #(changes/ancestors-of commit [%])]
    (cond
      (= nil here there) {:state :none}
      (nil? there) {:state :here}
      (nil? here) {:state :there}
      (= here there) {:state :even :ahead 0 :behind 0}
      :else (let [ours (above here), theirs (above there)
                  ahead (count (remove theirs ours)), behind (count (remove ours theirs))]
              {:ahead ahead :behind behind
               :state (cond (zero? ahead) :behind
                            (zero? behind) :ahead
                            (and was (ours was)) :rewritten
                            :else :diverged)}))))

(defn standings
  "How each of `remotes`, as the project's settings have them, and the
  project, whose state is `s`, are to each other, as the API has it: what its
  branches were when it was last seen, and what is in the way."
  [s remotes]
  (let [commit #(changes/commit s %), heads (changes/heads s)]
    (for [[remote {:keys [url kind project branches failing away left rewritten out unsent]}] (sort-by key remotes)
          :let [seen (changes/seen s remote)]]
      (cond-> {:remote/name remote :remote/url url :remote/project project
               :remote/branches
               (vec (for [b (sort (-> (set (keys seen)) (into (keys failing)) (into out)))
                          :let [here (heads b), there (seen b)
                                {:keys [state ahead behind]} (standing commit here there (get-in rewritten [b :was]))]]
                      (cond-> {:branch/name b :branch/state state}
                        here (assoc :branch/here here)
                        there (assoc :branch/there there)
                        ahead (assoc :branch/ahead ahead :branch/behind behind)
                        (get failing b) (assoc :branch/failing (get failing b))
                        (get unsent b) (assoc :branch/unsent (get unsent b)))))}
        kind (assoc :remote/kind kind)
        branches (assoc :remote/only branches)
        (seq out) (assoc :remote/out (set out))
        away (assoc :remote/away away)
        (seq left) (assoc :remote/left left)))))

(defn incoming
  "The effects bringing a project here what the branches of `there`, an end, hold
  and it does not. It is told as {:project :state :remotes :immutable :admin?},
  the last whether its remotes may be set. One with nothing in it yet is made a
  clone: its code is from outside, not trusted until someone says so."
  [{:keys [project state remotes immutable admin?]} {:keys [branches missing packed at]} {:keys [remote] :or {remote "origin"}}]
  (let [known (get remotes remote)
        _ (when (and known at (not= known at))
            (refuse :conflict (str remote " is project " (:project known) " at " (:url known) ", not " (:project at) " at " (:url at)
                                   ": give this one another name, or set the project's remotes")))
        commit-here #(changes/commit state %)
        heads (changes/heads state)
        was (changes/seen state remote)
        clone? (and (seq branches) (every? #(empty? (:parents (commit-here %))) (vals heads)))
        settings (when (and at admin?)
                   (cond-> {} (not known) (assoc :project/remotes (assoc remotes remote at)) clone? (assoc :project/trusted? false)))
        have (distinct (for [[b h] heads :when (not (changes/hidden? b))] h))
        ;; what is new, parents first: {:ids [id] :by-id {id {:parents}}}
        {:keys [ids by-id]}
        (reduce (fn [{:keys [by-id] :as r} [b tip]]
                  (if (or (by-id tip) (commit-here tip))
                    r
                    (let [cs (missing b (concat have (filter by-id (vals branches))))
                          parents (into {} (map (juxt :commit/id #(select-keys (set/rename-keys % {:commit/parents :parents :commit/code :code}) [:parents :code]))) cs)
                          ;; the branch may have gone on since `there` was read
                          of-tip (changes/ancestors-of parents [tip])
                          new (for [{:commit/keys [id]} cs :when (and (of-tip id) (not (by-id id)) (not (commit-here id)))] id)]
                      (when-not (parents tip)
                        (throw (ex-info (str "Branch " b " of " remote " was rewritten meanwhile: read it again") {:type :conflict})))
                      (-> r (update :ids into new) (update :by-id merge (select-keys parents new))))))
                {:ids [] :by-id {}} (sort branches))
        commit #(or (by-id %) (commit-here %))
        same? #(let [[a b] (map (comp :code commit) [%1 %2])] (and a (= a b)))
        done (vec (for [[b h] (sort branches)]
                    (cond-> {:branch b :commit h :local (followed immutable commit same? b (heads b) (was b) h)}
                      (and (was b) (not ((changes/ancestors-of commit [h]) (was b)))) (assoc :rewritten? true :was (was b)))))
        moves (into {} (for [{:keys [branch commit local]} done :when (= :moved local)] [branch {:from (heads branch) :to commit}]))]
    {:tx-data (-> []
                  (cond-> (seq settings) (conj [:project {:project/name project} settings]))
                  (into (map (fn [c] [:commits nil c])) (packed ids))
                  (cond-> (or (seq moves) (not= was branches))
                    (conj [:operations nil (cond-> {:op/kind :fetch :op/remote remote :op/seen branches}
                                             (seq moves) (assoc :op/moves moves))])))
     :report {:commits (count ids) :branches done}}))

(defn unsent
  "The commits that branch `b` of state `s` reaches and none of `since` do,
  parents first, to be told to another version control: [{:commit :change
  :parents :description :author :date :conflict?}]; nil without such a branch.
  `conflicts?` is asked of a commit."
  [s conflicts? b since]
  (when-let [tip (when-not (changes/hidden? b) ((changes/heads s) b))]
    (vec (for [{:keys [author email] :as c} (missing s tip since)]
           (assoc (select-keys c [:commit :change :parents :description :date])
                  :author {:user/name author :user/email email} :conflict? (boolean (conflicts? c)))))))

(defn outgoing
  "The effects bringing `there`, an end, what the `:branches` of a project here
  hold and it does not. The project is told as {:state :conflicts? :packed},
  functions of a commit."
  [{:keys [state conflicts? packed]} {at :branches} {:keys [branches] :or {branches ["main"]}}]
  (let [heads (changes/heads state)
        commit #(changes/commit state %)
        moves (into {} (for [b (distinct branches)
                             :let [_ (changes/check-branch-name b)
                                   to (or (heads b) (refuse :not-found (str "No branch " b)))
                                   from (at b)]
                             :when (not= from to)]
                         (do (when-not (or (nil? from) (and (commit from) ((changes/ancestors-of commit [to]) from)))
                               (refuse :conflict (str "Branch " b " there holds what " b " here does not: bring it here first"
                                                      " (incoming), and merge it")))
                             [b {:from from :to to}])))
        cs (distinct (mapcat (fn [[_ {:keys [to]}]] (missing state to (vals at))) (sort moves)))]
    (when-let [bad (first (filter conflicts? cs))]
      (refuse :invalid-mutation (str "Change " (changes/short-id (:change bad)) " holds open conflicts: resolve them first")))
    {:tx-data (if (seq moves)
                (conj (mapv (fn [c] [:commits nil (packed c)]) cs)
                      [:operations nil {:op/kind :push :op/moves moves}])
                [])
     :report {:commits (count cs)
              :branches (vec (for [[b m] (sort moves)] (assoc m :branch b)))}}))

;; ---------------------------------------------------------------------------
;; What another machine takes

(defn taken
  "`effects` as a project elsewhere takes them: commits, then one more at most,
  since that is all there is to see of them, and happens or not."
  [effects]
  (let [effects (if (map? effects)
                  (if (:tx-meta effects) (refuse "What an operation elsewhere is called is its server's to say") (:tx-data effects))
                  effects)]
    (when-not (and (sequential? effects) (every? #(and (vector? %) (= 3 (count %)) (or (second %) (peek %))) effects))
      (refuse "Effects are a vector of [collection query value]"))
    (when (next (drop-while #(= :commits (first %)) effects))
      (refuse "A project elsewhere takes commits, then one effect at most, in a transaction"))
    (vec effects)))

(defn taken-by-server
  "The one effect in `effects`, on `:registry` or `:admins`, as a server elsewhere takes it."
  [effects]
  (let [effects (if (map? effects) (:tx-data effects) effects)
        [[k :as effect] & more] (when (sequential? effects) effects)]
    (when (or more (not (#{:registry :admins} k)) (not= 3 (count effect)))
      (refuse "A server takes one effect in a transaction, on :registry or :admins"))
    effect))
