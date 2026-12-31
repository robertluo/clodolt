(ns robertluo.clodolt.effects
  "Effects: what is to be done to a project, as data, and the one place where
  it is done. An effect is [collection query value], a write as the API has
  it (docs/api.md): query nil creates, value nil deletes. See
  `robertluo.clodolt/transact`."
  (:require [clojure.string :as str]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.writes :as writes]))

(defn- refuse [type message] (throw (ex-info message {:type type})))

(defn- tx [effects]
  (if (map? effects) [(:tx-data effects) (:description (:tx-meta effects))] [effects nil]))

(defn- applied
  "`with`'s answer, and the operation as `ops` has it under ::op."
  [{:keys [conn author] :as repo} role effects]
  (let [[effects description] (tx effects)
        before (ops/value conn)
        {:keys [state tempids left-out]} (writes/all-done (api/env repo @before) (value/state-of before) role effects)
        [after op] (ops/finish before state (:user/name author) (some-> description str/trim not-empty))
        db-after (assoc repo :conn after)]
    {:db-before (assoc repo :conn before) :db-after db-after :tempids tempids :left-out left-out
     :operation (when op (api/last-operation db-after))
     ::op op}))

(defn- store-commits!
  "Stores the commits among `effects`, made elsewhere, each as it comes: they
  never change and show nowhere until a branch moves to them, so what is cut
  short goes on where it was, and one is held in memory at a time."
  [repo role effects]
  (let [[effects] (tx effects)]
    (doseq [[i [_ _ v :as effect]] (writes/commits-in effects)
            :when (not (ops/commit (:conn repo) (:commit/id v)))]
      (writes/located effects i #(do (writes/check-write role effect) (api/receive! repo v))))))

(defn with [repo role effects] (dissoc (applied repo role effects) ::op))

(defn- write-registry! [{:keys [conn root name] :as repo} role [k q v :as effect]]
  (when-not root (refuse :forbidden (str "No effects on " k " here: the project is not connected to by a registry")))
  (let [before (assoc repo :conn (ops/value conn))]
    (writes/located [effect] 0 #(do (writes/check-write role effect)
                             (working-copy/ask root (working-copy/in-project name (working-copy/write k q v)))))
    {:db-before before :db-after (assoc repo :conn (ops/value conn)) :tempids {} :left-out {} :operation nil}))

(defn- transact-own [{:keys [conn] :as repo} role effects]
  (store-commits! repo role effects)
  (db/with-lock (db/name-of conn)
    (fn []
      (let [{:keys [db-before db-after] ::keys [op] :as r} (applied repo role effects)
            changed? (not (identical? (:conn db-before) (:conn db-after)))]
        (when changed? (ops/record! conn (:conn db-before) (:conn db-after) op))
        (cond-> (dissoc r ::op)
          changed? (assoc :db-after (assoc repo :conn (ops/value conn))))))))

(defn transact
  "Does `effects` to the project `repo` is connected to, as one operation."
  [{:keys [conn] :as repo} role effects]
  (value/writable! conn)
  (if-let [effect (writes/registry-effect (first (tx effects)))]
    (write-registry! repo role effect)
    (transact-own repo role effects)))

(defmethod api/operate! :transact [repo role {:op/keys [description effects]}]
  (let [{:keys [operation tempids left-out]}
        (try (transact-own repo role {:tx-data effects :tx-meta {:description description}})
             (catch clojure.lang.ExceptionInfo e
               (let [{:keys [index effect]} (ex-data e)]
                 (throw (if index
                          (ex-info (str "Nothing was done. Effect " index ", on " (first effect) ": " (ex-message e))
                                   (ex-data e) e)
                          e)))))]
    (when-not operation (refuse :invalid-mutation "These effects change nothing"))
    (cond-> operation (seq tempids) (assoc :op/tempids tempids) (seq left-out) (assoc :op/left-out left-out))))
