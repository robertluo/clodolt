(ns robertluo.clodolt.remote
  "Projects on other machines, as something to connect to, by the API another
  CloDolt serves. `incoming` and `outgoing` are the effects between one and a
  project here; what they are is `robertluo.clodolt.exchange`'s.

  Where the branches of a remote (`origin` by convention) were when last seen
  is kept as branches here, `main@origin`, which only a `:fetch` moves. What
  they reach others have, so it is immutable."
  (:require [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.writes :as writes]))

(defn connection-to
  "A connection to project `:project` at `:url`, or, with none, to what
  serves it: its projects and its registry. `:headers` are the credentials it
  takes; it is reached by `:pull`, a function from a pattern to what its API
  answers, or by what `:reach` answers, of the url and {:headers}."
  [{:keys [url project headers pull reach]}]
  (let [url (when url (writes/api-url url))
        pull (cond pull pull
                   reach (reach url {:headers headers})
                   :else (throw (ex-info (str "No way to reach " url ": give :reach (robertluo.clodolt.http/pull of the server component, say) or :pull")
                                         {:type :not-found :url url})))]
    (if project
      {:remote {:url url :project project}
       :pull (fn [tree] (pull (working-copy/in-project project tree)))}
      {:server {:url url} :pull pull})))

(defn remote? [x] (contains? x :remote))

(defn value
  "The project at `conn` now: where its branches are. What they reach never
  changes, and is read when asked for."
  [{:keys [pull] :as conn}]
  (assoc conn :branches (exchange/own (into {} (map (juxt :branch/name :branch/commit)) ('bs (working-copy/ask pull '{:branches ?bs}))))))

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
  "`x`, a value here or elsewhere, as an end of an exchange."
  [{:keys [pull branches tips] :as x}]
  (cond
    tips {:branches tips :missing (constantly []) :packed (constantly [])}
    (remote? x)
    (let [ask #(working-copy/ask pull %)]
      {:at (when (:url (:remote x)) (:remote x))
       :branches branches
       :missing (fn [branch since] ('cs (ask {:commits {{:branch/name branch :commit/since (vec since)} '?cs}})))
       :packed (fn [ids]
                 (vec (for [[pattern vars] (exchange/asked ids), :let [got (ask pattern)], [id v] vars]
                        (or (got v) (throw (ex-info (str "Commit " id " is no longer there") {:type :conflict}))))))})
    :else
    (let [state (ops/state (:conn x)), heads (exchange/own (ops/heads (:conn x)))]
      {:branches heads
       :missing (fn [branch since] (mapv exchange/commit-entity (exchange/missing state (heads branch) since)))
       :packed (fn [ids] (mapv #(history/packed x (ops/commit (:conn x) %)) ids))})))

(defn incoming
  "The effects bringing `db` what the branches of `there` hold and it does not."
  [{:keys [conn name immutable server-admin?]} there opts]
  (exchange/incoming {:project name :state (ops/state conn) :remotes (ops/remotes conn) :immutable (set immutable)
                      :admin? (when server-admin? (server-admin?))}
                     (end-of there) opts))

(defn outgoing
  "The effects bringing `there` what local `:branches` of `db` hold and it does
  not."
  [{:keys [conn] :as db} there opts]
  (exchange/outgoing {:state (ops/state conn) :conflicts? #(store/conflicts? conn (:snapshot %)) :packed (partial history/packed db)}
                     (end-of there) opts))

(defn unsent
  "`exchange/unsent` of value `db`."
  [{:keys [conn]} branch since]
  (exchange/unsent (ops/state conn) #(store/conflicts? conn (:snapshot %)) branch since))

(defn transact
  "Does `effects` to the project elsewhere at `conn`: commits, then at most one
  effect more. Commits show nowhere until a branch moves to them, so that one
  is all there is to see, and it happens or not."
  [{:keys [pull] :as conn} effects]
  (let [effects (exchange/taken effects)
        before (value conn)
        r (reduce-kv (fn [_ i [k q v :as effect]]
                       (try (working-copy/ask pull (working-copy/write k q v))
                            (catch clojure.lang.ExceptionInfo e
                              (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e)))))
                     nil effects)]
    {:db-before before
     :db-after (value conn)
     :operation (when (= :operations (first (peek effects))) (get r 'written))}))

(defn transact-server
  "Does the one effect in `effects`, on `:registry` or `:admins`, to the
  server at `conn`: a project made, described, restored or purged, or who is a
  server admin."
  [{:keys [pull]} effects]
  (let [[k q v] (exchange/taken-by-server effects)]
    {k (get (working-copy/ask pull (working-copy/write k q v)) 'written)}))
