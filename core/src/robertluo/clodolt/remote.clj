(ns robertluo.clodolt.remote
  "Projects on other machines: clone, fetch and push, against the API
  another CloDolt serves (`robertluo.clodolt.exchange` is that end).

  A remote has a name, `origin` by convention, and is a project at a URL.
  Where its branches were when last seen is kept as branches here, named
  `main@origin`, which only `fetch!` and `push!` move. What they reach
  others have, so it is immutable. A push only moves a remote's branches
  forward: when both sides went on, fetch and merge first.

  Each function takes `opts`: `:remote`, its name (origin); `:headers`, the
  credentials its server takes, which are never stored; or `:pull`, how its
  API is reached (as `working-copy` takes it), in place of its URL."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]))

(defn- refuse [msg] (throw (ex-info msg {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; Remotes

(def remotes exchange/remotes)
(def ^:private api-url exchange/api-url)
(def ^:private named exchange/named)
(def ^:private seen exchange/seen)

(defn set-remote!
  "Names project `:project` at `:url` (a server, or its API) `remote`."
  [repo remote {:keys [url project]}]
  (when-not (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]*" (str remote)) (refuse (str "Not a remote's name: " (pr-str remote))))
  (let [r {:url (api-url url) :project project}]
    (ops/set-setting! (:conn repo) :remotes (assoc (remotes repo) remote r))
    r))

(defn- connection
  "[ask remote-name]: `ask` answers a pattern inside the remote's project."
  [repo {:keys [remote pull headers] :or {remote "origin"}}]
  (let [{:keys [url project]} (get (remotes repo) remote)]
    (when-not project (refuse (str "No remote " remote)))
    (let [pull (or pull (working-copy/remote url {:headers headers}))]
      [(fn [tree] (working-copy/ask pull (working-copy/in-project project tree))) remote])))

(defn- branches-of
  "The remote's own branches now: {branch commit}."
  [ask]
  (into {} (for [{:branch/keys [name commit]} ('bs (ask '{:branches ?bs})) :when (not (history/remote-branch? name))]
             [name commit])))

;; ---------------------------------------------------------------------------
;; Fetching

(def ^:private at-once "How many commits one request asks for." 16)

(defn- get-commits!
  "Stores what commit `tip` of the remote, on its `branch`, needs and is not
  here. Answers how many commits that was."
  [repo ask branch tip]
  (let [conn (:conn repo)
        have (distinct (for [[b h] (ops/heads conn) :when (not (history/hidden? b))] h))]
    (if (ops/commit conn tip)
      0
      (let [ids (->> ('cs (ask {:commits {{:branch/name branch :commit/since (vec have)} '?cs}}))
                     (map :commit/id) (remove #(ops/commit conn %)))]
        (doseq [part (partition-all at-once ids)
                :let [vars (into {} (map-indexed (fn [i id] [id (str "c" i)])) part)
                      got (ask {:commits (into {} (for [[id v] vars] [{:commit/id id} (symbol (str "?" v))]))})]
                id part]
          (exchange/receive! repo (or (got (symbol (vars id))) (refuse (str "The remote no longer has commit " id ": fetch again")))))
        (when-not (ops/commit conn tip) (refuse (str "The remote's " branch " moved meanwhile: fetch again")))
        (count ids)))))

(defn- followed
  "What a fetch does to local branch `b`, at `here`, when the remote's went
  from `was` to `there`: :same, :moved (to be), :ahead, :diverged, or
  :untracked when there is none."
  [repo commit b here was there]
  (let [above? (fn [x y] ((history/ancestors-of commit [y]) x))]
    (cond (nil? here) :untracked
          (= here there) :same
          (above? here there) :moved
          (above? there here) :ahead
          ;; rewritten there, and nothing of ours on it
          (and (= here was) (not (contains? (:immutable repo) b))) :moved
          :else :diverged)))

(defn fetch!
  "Gets what the remote's branches hold that is not here, and notes where
  they are, as one operation. A local branch of the same name moves along
  when nothing was added to it here. Answers {:commits n :branches
  [{:branch :commit :local}]}, `:local` what became of the local branch:
  :same, :moved, :ahead (of the remote), :diverged (merge `b@origin` into
  it), or :untracked (there is none)."
  ([repo] (fetch! repo {}))
  ([repo opts]
   (let [conn (:conn repo)
         [ask remote] (connection repo opts)
         there (branches-of ask)
         ;; stored as they come: a fetch cut short goes on where it was
         n (reduce + (for [[b h] (sort there)] (get-commits! repo ask b h)))]
     (ops/op! conn
              (fn [_] {:kind :fetch :description (str "Fetch from " remote)})
              (fn []
                (let [was (seen repo remote)
                      done (vec (for [[b h] (sort there)
                                      :let [x (followed repo #(ops/commit conn %) b ((ops/heads conn) b) (was b) h)]]
                                  {:branch b :commit h :local x}))]
                  (doseq [b (keys was) :when (not (there b))] (ops/move-branch! conn (named b remote) nil))
                  (doseq [{:keys [branch commit local]} done]
                    (ops/move-branch! conn (named branch remote) commit)
                    (when (= :moved local) (ops/move-branch! conn branch commit)))
                  (history/normalize-hidden! conn)
                  {:commits n :branches done}))
              (get-in repo [:author :user/name])))))

;; ---------------------------------------------------------------------------
;; Pushing

(defn push!
  "Sends the remote what local `branches` ([\"main\"] by default) hold that
  it does not, then moves its branches of these names there, all or none. A
  branch it does not have is made. Refused when the remote's went on
  meanwhile (fetch, and merge, first), and for changes with open conflicts.
  Answers {:commits n :branches [{:branch :from :to}]}, those that moved."
  ([repo] (push! repo {}))
  ([repo {:keys [branches] :or {branches ["main"]} :as opts}]
   (let [conn (:conn repo)
         [ask remote] (connection repo opts)
         there (branches-of ask)
         commit #(ops/commit conn %)
         moves (into {} (for [b (distinct branches)
                              :let [_ (history/check-branch-name! b)
                                    to (or ((ops/heads conn) b) (refuse (str "No branch " b)))
                                    from (there b)]
                              :when (not= from to)]
                          (do (when (and from (not (commit from)))
                                (refuse (str "Branch " b " of " remote " has moved: fetch first")))
                              (when (and from (not ((history/ancestors-of commit [to]) from)))
                                (refuse (str "Branch " b " of " remote " holds what " b " here does not: fetch, and merge "
                                             (named b remote) " into it")))
                              [b {:from from :to to}])))
         cs (distinct (mapcat (fn [[_ {:keys [to]}]] (exchange/missing repo to (vals there))) moves))]
     (when-let [bad (first (filter #(store/conflicts? conn (:snapshot %)) cs))]
       (refuse (str "Change " (history/short-id (:change bad)) " holds open conflicts: resolve them before a push")))
     (when (seq moves)
       (doseq [c cs] (ask {:commits {nil (exchange/packed repo c)}}))
       (ask {:operations {nil {:op/kind :push :op/moves moves}}})
       (ops/op! conn
                (fn [_] {:kind :push :description (str "Push " (str/join ", " (sort (keys moves))) " to " remote)})
                (fn []
                  (doseq [[b {:keys [to]}] moves] (ops/move-branch! conn (named b remote) to))
                  (history/normalize-hidden! conn))
                (get-in repo [:author :user/name])))
     {:commits (count cs)
      :branches (vec (for [[b m] (sort moves)] (assoc m :branch b)))})))

;; ---------------------------------------------------------------------------
;; Cloning

(defn clone!
  "Makes `repo`, which must hold no change yet, a clone of project
  `:project` at `:url`: its remote `origin`, fetched. Answers `fetch!`'s
  answer."
  [repo {:keys [url project] :as opts}]
  (when (or (seq (remotes repo)) (some #(seq (:parents %)) (vals (history/commits (:conn repo)))))
    (refuse (str "Database " (:db repo) " is in use: a clone needs a new one")))
  (set-remote! repo "origin" {:url url :project project})
  (try (fetch! repo (assoc opts :remote "origin"))
       (catch Throwable t
         ;; as it was: it can be cloned into again
         (ops/set-setting! (:conn repo) :remotes nil)
         (throw t))))

(defn clone-to-database!
  "`clone!` into new database `dbname`, dropped again if it fails."
  [open dbname opts]
  (let [new? (not (db/exists? dbname))
        repo (open dbname)]
    (try (clone! repo opts)
         (catch Throwable t (when new? (db/drop! dbname)) (throw t)))))

;; ---------------------------------------------------------------------------
;; A project elsewhere, as something to connect to

(defn connection-to
  "A connection to project `:project` at `:url`, with `:headers` or `:pull` as
  above."
  [{:keys [url project headers pull]}]
  (let [url (when url (api-url url))
        pull (or pull (working-copy/remote url {:headers headers}))]
    {:remote {:url url :project project}
     :pull (fn [tree] (pull (working-copy/in-project project tree)))}))

(defn remote? [x] (contains? x :remote))

(defn value
  "The project at `conn` now: where its branches are. What they reach never
  changes, and is read when asked for."
  [{:keys [pull] :as conn}]
  (assoc conn :branches (branches-of #(working-copy/ask pull %))))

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
    (let [heads (into {} (remove (fn [[b _]] (or (history/hidden? b) (history/remote-branch? b)))) (ops/heads (:conn x)))]
      {:branches heads
       :missing (fn [branch since] (mapv exchange/commit-entity (exchange/missing x (heads branch) since)))
       :packed (fn [ids] (mapv #(exchange/packed x (ops/commit (:conn x) %)) ids))})))

(defn incoming
  "The effects bringing `db` what the branches of `there` hold and it does not."
  [db there {:keys [remote] :or {remote "origin"}}]
  (let [conn (:conn db)
        known (get (remotes db) remote)
        at (when (:url (:remote there)) (:remote there))
        _ (when (and known at (not= known at))
            (throw (ex-info (str remote " is project " (:project known) " at " (:url known) ", not " (:project at) " at " (:url at)
                                 ": give this one another name, or set the project's remotes")
                            {:type :conflict})))
        {:keys [branches missing packed]} (end-of there)
        heads (ops/heads conn)
        was (seen db remote)
        have (distinct (for [[b h] heads :when (not (history/hidden? b))] h))
        ;; what is new, parents first: {:ids [id] :by-id {id {:parents}}}
        {:keys [ids by-id]}
        (reduce (fn [{:keys [by-id] :as r} [b tip]]
                  (if (or (by-id tip) (ops/commit conn tip))
                    r
                    (let [cs (missing b (concat have (filter by-id (vals branches))))
                          parents (into {} (map (juxt :commit/id #(select-keys (set/rename-keys % {:commit/parents :parents}) [:parents]))) cs)
                          ;; the branch may have gone on since `there` was read
                          of-tip (history/ancestors-of parents [tip])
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
                    (conj [:project {:project/name (:name db)} {:project/remotes (assoc (remotes db) remote at)}]))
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
                             :let [_ (history/check-branch-name! b)
                                   to (or ((ops/heads conn) b) (refuse :not-found (str "No branch " b)))
                                   from (at b)]
                             :when (not= from to)]
                         (do (when-not (or (nil? from) (and (commit from) ((history/ancestors-of commit [to]) from)))
                               (refuse :conflict (str "Branch " b " there holds what " b " here does not: bring it here first"
                                                      " (incoming), and merge it")))
                             [b {:from from :to to}])))
        cs (distinct (mapcat (fn [[_ {:keys [to]}]] (exchange/missing db to (vals at))) (sort moves)))]
    (when-let [bad (first (filter #(store/conflicts? conn (:snapshot %)) cs))]
      (refuse :invalid-mutation (str "Change " (history/short-id (:change bad)) " holds open conflicts: resolve them first")))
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
                       (try (working-copy/ask pull {k {q v}})
                            (catch clojure.lang.ExceptionInfo e
                              (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e)))))
                     nil (vec effects))]
    {:db-before before
     :db-after (value conn)
     :operation (get r 'operations)}))
