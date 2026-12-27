(ns robertluo.clodolt.remote
  "Projects on other machines, as something to connect to, by the API another
  CloDolt serves (`robertluo.clodolt.exchange` is that end). `incoming` and
  `outgoing` are the effects between one and a project here.

  Where the branches of a remote (`origin` by convention) were when last seen
  is kept as branches here, `main@origin`, which only a `:fetch` moves. What
  they reach others have, so it is immutable."
  (:require [clojure.set :as set]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.writes :as writes]))

(defn- refuse [msg] (throw (ex-info msg {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; Remotes

(defn- branches-of
  "The remote's own branches now: {branch commit}."
  [ask]
  (into {} (for [{:branch/keys [name commit]} ('bs (ask '{:branches ?bs})) :when (not (changes/remote-branch? name))]
             [name commit])))

;; ---------------------------------------------------------------------------
;; Fetching

(def ^:private at-once "How many commits one request asks for." 16)

(defn- followed
  "What a fetch does to local branch `b`, at `here`, when the remote's went
  from `was` to `there`: :same, :moved (to be), :ahead, :diverged, or
  :untracked when there is none."
  [repo commit b here was there]
  (let [above? (fn [x y] ((changes/ancestors-of commit [y]) x))]
    (cond (nil? here) :untracked
          (= here there) :same
          (above? here there) :moved
          (above? there here) :ahead
          ;; rewritten there, and nothing of ours on it
          (and (= here was) (not (contains? (:immutable repo) b))) :moved
          :else :diverged)))


(defn connection-to
  "A connection to project `:project` at `:url`, or, with none, to what serves
  it: its projects and its registry. `:headers` are the credentials it takes;
  `:pull`, how its API is reached, may stand in for HTTP."
  [{:keys [url project headers pull]}]
  (let [url (when url (writes/api-url url))
        pull (or pull (working-copy/remote url {:headers headers}))]
    (if project
      {:remote {:url url :project project}
       :pull (fn [tree] (pull (working-copy/in-project project tree)))}
      {:server {:url url} :pull pull})))

(defn remote? [x] (contains? x :remote))

(defn value
  "The project at `conn` now: where its branches are. What they reach never
  changes, and is read when asked for."
  [{:keys [pull] :as conn}]
  (assoc conn :branches (branches-of #(working-copy/ask pull %))))

(defn change
  "The change `rev` names, a branch or a change id, there now, and what else is
  asked of it: [bindings branch-name-or-nil]; `more` answers patterns for a
  lookup of it, the change itself is `change`."
  ([conn rev] (change conn rev (constantly {})))
  ([{:keys [pull]} rev more]
   (let [ask (fn [q] (working-copy/ask pull (merge {:changes {q '?change}} (more q))))
         there? (fn [q] ('c (pull {:changes {q '?c}})))]
     (if-let [c (there? {:branch/name rev})]
       [(ask {:change/id (:change/id c)}) rev]
       (if-let [c (there? {:change/id rev})]
         [(ask {:change/id (:change/id c)}) nil]
         (throw (ex-info (str "No change " rev " there") {:type :not-found :rev rev})))))))

(defn- end-of
  "One side of an exchange, a value here or elsewhere: {:branches {branch
  commit} :missing :packed}: `(missing branch since)` answers the commits it
  holds on `branch` that `since` do not reach, parents first; `(packed ids)`
  answers commits with their packs."
  [{:keys [pull branches] :as x}]
  (if (remote? x)
    (let [ask #(working-copy/ask pull %)]
      {:branches branches
       :missing (fn [branch since] ('cs (ask {:commits {{:branch/name branch :commit/since (vec since)} '?cs}})))
       :packed (fn [ids]
                 (vec (for [part (partition-all at-once ids)
                            :let [vars (into {} (map-indexed (fn [i id] [id (symbol (str "c" i))])) part)
                                  got (ask {:commits (into {} (for [[id v] vars] [{:commit/id id} (symbol (str "?" v))]))})]
                            id part]
                        (or (got (vars id)) (throw (ex-info (str "Commit " id " is no longer there") {:type :conflict}))))))})
    (let [heads (into {} (remove (fn [[b _]] (or (changes/hidden? b) (changes/remote-branch? b)))) (ops/heads (:conn x)))]
      {:branches heads
       :missing (fn [branch since] (mapv exchange/commit-entity (exchange/missing x (heads branch) since)))
       :packed (fn [ids] (mapv #(exchange/packed x (ops/commit (:conn x) %)) ids))})))

(defn incoming
  "The effects bringing `db` what the branches of `there` hold and it does not."
  [db there {:keys [remote] :or {remote "origin"}}]
  (let [conn (:conn db)
        known (get (exchange/remotes db) remote)
        at (when (:url (:remote there)) (:remote there))
        _ (when (and known at (not= known at))
            (throw (ex-info (str remote " is project " (:project known) " at " (:url known) ", not " (:project at) " at " (:url at)
                                 ": give this one another name, or set the project's remotes")
                            {:type :conflict})))
        {:keys [branches missing packed]} (end-of there)
        heads (ops/heads conn)
        was (changes/seen (ops/state (:conn db)) remote)
        have (distinct (for [[b h] heads :when (not (changes/hidden? b))] h))
        ;; what is new, parents first: {:ids [id] :by-id {id {:parents}}}
        {:keys [ids by-id]}
        (reduce (fn [{:keys [by-id] :as r} [b tip]]
                  (if (or (by-id tip) (ops/commit conn tip))
                    r
                    (let [cs (missing b (concat have (filter by-id (vals branches))))
                          parents (into {} (map (juxt :commit/id #(select-keys (set/rename-keys % {:commit/parents :parents}) [:parents]))) cs)
                          ;; the branch may have gone on since `there` was read
                          of-tip (changes/ancestors-of parents [tip])
                          new (for [{:commit/keys [id]} cs :when (and (of-tip id) (not (by-id id)) (not (ops/commit conn id)))] id)]
                      (when-not (parents tip)
                        (throw (ex-info (str "Branch " b " of " remote " was rewritten meanwhile: read it again") {:type :conflict})))
                      (-> r (update :ids into new) (update :by-id merge (select-keys parents new))))))
                {:ids [] :by-id {}} (sort branches))
        commit #(or (by-id %) (ops/commit conn %))
        done (vec (for [[b h] (sort branches)] {:branch b :commit h :local (followed db commit b (heads b) (was b) h)}))
        moves (into {} (for [{:keys [branch commit local]} done :when (= :moved local)] [branch {:from (heads branch) :to commit}]))]
    {:tx-data (-> []
                  (cond-> (and at (not known) (when-let [admin? (:server-admin? db)] (admin?)))
                    (conj [:project {:project/name (:name db)} {:project/remotes (assoc (exchange/remotes db) remote at)}]))
                  (into (map (fn [c] [:commits nil c])) (packed ids))
                  (cond-> (or (seq moves) (not= was branches))
                    (conj [:operations nil (cond-> {:op/kind :fetch :op/remote remote :op/seen branches}
                                             (seq moves) (assoc :op/moves moves))])))
     :report {:commits (count ids) :branches done}}))

(defn outgoing
  "The effects bringing `there` what local `:branches` of `db` hold and it does
  not."
  [db there {:keys [branches] :or {branches ["main"]}}]
  (let [conn (:conn db)
        at (:branches (end-of there))
        commit #(ops/commit conn %)
        refuse (fn [type msg] (throw (ex-info msg {:type type})))
        moves (into {} (for [b (distinct branches)
                             :let [_ (changes/check-branch-name b)
                                   to (or ((ops/heads conn) b) (refuse :not-found (str "No branch " b)))
                                   from (at b)]
                             :when (not= from to)]
                         (do (when-not (or (nil? from) (and (commit from) ((changes/ancestors-of commit [to]) from)))
                               (refuse :conflict (str "Branch " b " there holds what " b " here does not: bring it here first"
                                                      " (incoming), and merge it")))
                             [b {:from from :to to}])))
        cs (distinct (mapcat (fn [[_ {:keys [to]}]] (exchange/missing db to (vals at))) (sort moves)))]
    (when-let [bad (first (filter #(store/conflicts? conn (:snapshot %)) cs))]
      (refuse :invalid-mutation (str "Change " (changes/short-id (:change bad)) " holds open conflicts: resolve them first")))
    {:tx-data (if (seq moves)
                (conj (mapv (fn [c] [:commits nil (exchange/packed db c)]) cs)
                      [:operations nil {:op/kind :push :op/moves moves}])
                [])
     :report {:commits (count cs)
              :branches (vec (for [[b m] (sort moves)] (assoc m :branch b)))}}))

(defn transact
  "Does `effects` to the project elsewhere at `conn`: commits, then at most one
  effect more. Commits show nowhere until a branch moves to them, so that one
  is all there is to see, and it happens or not."
  [{:keys [pull] :as conn} effects]
  (let [effects (if (map? effects)
                  (if (:tx-meta effects) (refuse "What an operation elsewhere is called is its server's to say") (:tx-data effects))
                  effects)
        _ (when-not (and (sequential? effects) (every? #(and (vector? %) (= 3 (count %)) (or (second %) (peek %))) effects))
            (refuse "Effects are a vector of [collection query value]"))
        [_ others] (split-with #(= :commits (first %)) effects)
        _ (when (next others) (refuse "A project elsewhere takes commits, then one effect at most, in a transaction"))
        before (value conn)
        r (reduce-kv (fn [_ i [k q v :as effect]]
                       (try (working-copy/ask pull (working-copy/write k q v))
                            (catch clojure.lang.ExceptionInfo e
                              (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e)))))
                     nil (vec effects))]
    {:db-before before
     :db-after (value conn)
     :operation (when (= :operations (first (peek (vec effects)))) (get r 'written))}))

(defn transact-server
  "Does the one effect in `effects`, on `:registry`, to the server at `conn`:
  a project made, described, restored or purged."
  [{:keys [pull]} effects]
  (let [effects (if (map? effects) (:tx-data effects) effects)
        [[k q v :as effect] & more] (when (sequential? effects) effects)]
    (when (or more (not= :registry k) (not= 3 (count effect)))
      (refuse "A server takes one effect in a transaction, on :registry"))
    {:registry (get (working-copy/ask pull (working-copy/write :registry q v)) 'written)}))
