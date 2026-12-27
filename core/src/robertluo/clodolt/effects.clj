(ns robertluo.clodolt.effects
  "Effects: what is to be done to a project, as data, and the one place where
  it is done. An effect is [collection query value], a write as the API has
  it (docs/api.md): query nil creates, value nil deletes. See
  `robertluo.clodolt/transact`."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.value :as value]
            [sg.flybot.pullable.collection :as coll]))

(def ^:private id-keys
  "What a created entity is known by, where its id is made for it."
  (merge {:changes :change/id}
         (select-keys views/id-keys [:namespaces :definitions :methods :extensions])))

(def ^:private naming
  "The attributes whose value is an id, or a vector of them: there, a keyword
  is a temporary one."
  #{:change/id :change/parents :branch/change :op/change
    :ns/id :require/ns :ref/ns :keyword/ns-ref :map/ns-ref
    :definition/id :definition/follows :method/id :method/follows :extension/id :extension/follows
    :file/order})

(defn- refuse [type message] (throw (ex-info message {:type type})))

(defn- resolved
  "`x` with the temporary ids in it replaced by those they became."
  [x ids]
  (let [id (fn [v]
             (if (keyword? v)
               (or (ids v) (refuse :invalid-mutation (str "Nothing before it creates " v)))
               v))]
    (walk/postwalk (fn [n]
                     (if (and (map-entry? n) (naming (key n)))
                       (let [[k v] n] (clojure.lang.MapEntry/create k (if (vector? v) (mapv id v) (id v))))
                       n))
                   x)))

(defn- commit-of-change [repo change]
  (let [dag (history/commits (:conn repo))]
    (try (history/resolve-rev repo dag change) (catch clojure.lang.ExceptionInfo _ nil))))

(defn- unmoved
  "Query `q` without the commit it was computed from, having checked that what
  it names was there in `before`."
  [before q]
  (if-let [[k at] (find q :change/commit)]
    (if (= at (some->> (:change/id q) (commit-of-change before)))
      (dissoc q k)
      (refuse :conflict (str "Change " (:change/id q) " is not at commit " at " any more")))
    (if-let [[k at] (find q :branch/commit)]
      (if (= at (get (ops/heads (:conn before)) (:branch/name q)))
        (dissoc q k)
        (refuse :conflict (str "Branch " (:branch/name q) " is not at commit " at " any more")))
      q)))

(defn- check-shape! [effect]
  (when-not (and (vector? effect) (= 3 (count effect)) (keyword? (first effect))
                 (or (nil? (second effect)) (map? (second effect)))
                 (or (nil? (peek effect)) (map? (peek effect)))
                 (or (second effect) (peek effect)))
    (refuse :invalid-mutation "An effect is [collection query value], one of the last two nil at most")))

(defn- set-project!
  "Sets how the project is kept, outside its history: where it lives and how
  its tests run, which is a server admin's to say."
  [{:keys [conn name server-admin?]} q v]
  (when-not (and server-admin? (server-admin?))
    (refuse :forbidden "A project's directory, test command and remotes are a server admin's to set"))
  (let [{:keys [query update]} (schema/writes (schema/trees :admin) :project)]
    (when-not (and q v (m/validate query q) (m/validate update v))
      (refuse :invalid-mutation "The project is only updated: [:project {:project/name n} {attribute value}]")))
  (when (not= name (:project/name q)) (refuse :not-found (str "No project " (:project/name q) " here")))
  (doseq [[k x] v]
    (when-not (api/settings k) (refuse :forbidden (str "No effects on " k " here")))
    (api/set-setting! conn k x))
  true)

(defn- done
  "Does `effect` to `draft`, a repo on a draft made from `before`. Answers the
  temporary ids known after it."
  [before draft role ids effect]
  (check-shape! effect)
  (let [[k q v] effect
        id-key (when (nil? q) (id-keys k))
        temp (when (keyword? (get v id-key)) (get v id-key))
        _ (when (contains? ids temp) (refuse :invalid-mutation (str "Two effects create " temp)))
        q (some->> (resolved q ids) (unmoved before))
        v (resolved (cond-> v temp (dissoc id-key)) ids)
        project? (= :project k)
        _ (when-not (schema/writes (schema/trees role) k)
            (refuse :forbidden (str "No effects on " k " here")))
        c (when-not project? (get (api/project-tree-of draft role false) k))
        _ (when-not (or project? (satisfies? coll/Mutable c)) (refuse :forbidden (str "No effects on " k " here")))
        r (if project? (set-project! draft q v) (coll/mutate! c q v))]
    (when-let [{:keys [type message]} (when (map? r) (:error r))] (refuse type message))
    (cond-> ids temp (assoc temp (or (get r id-key) (refuse :invalid-mutation (str temp " names nothing")))))))

(defn- alone!
  "Undoing goes by the log, which says what one operation undid."
  [effects]
  (when (and (next effects)
             (some (fn [e] (and (vector? e) (= :operations (first e)) (#{:undo :restore} (:op/kind (peek e))))) effects))
    (refuse :invalid-mutation "Undo and restore are transactions of their own")))

(defn- tx [effects]
  (if (map? effects) [(:tx-data effects) (:description (:tx-meta effects))] [effects nil]))

(defn- applied
  "`with`'s answer, and the operation as `ops` has it under ::op."
  [repo role effects]
  (let [[effects description] (tx effects)
        _ (when-not (sequential? effects) (refuse :invalid-mutation "Effects are a vector of [collection query value]"))
        effects (vec effects)
        _ (alone! effects)
        who (or (:author repo) (let [u (System/getProperty "user.name")] {:user/name u :user/email (str u "@localhost")}))
        before (assoc repo :conn (ops/value (:conn repo)))
        draft (assoc repo :conn (value/draft (:conn before)) :author who)
        ids (reduce-kv (fn [ids i effect]
                         (try (done before draft role ids effect)
                              (catch clojure.lang.ExceptionInfo e
                                (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e)))))
                       {} effects)
        [after op] (ops/finish (:conn draft) (:conn before) (:user/name who) (some-> description str/trim not-empty))
        db-after (assoc repo :conn after)]
    {:db-before before :db-after db-after :tempids ids
     :operation (when op (first (api/project-operations db-after)))
     ::op op}))

(defn- store-commits!
  "Stores the commits among `effects`, made elsewhere, each as it comes: they
  never change and show nowhere until a branch moves to them, so what is cut
  short goes on where it was, and one is held in memory at a time."
  [repo role effects]
  (let [effects (first (tx effects))]
    (when (sequential? effects)
      (doseq [[i [k q v :as effect]] (map-indexed vector effects)
              :when (and (vector? effect) (= :commits k) (nil? q) (not (ops/commit (:conn repo) (:commit/id v))))]
        (try (done nil repo role {} effect)
             (catch clojure.lang.ExceptionInfo e
               (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e))))))))

(defn with [repo role effects] (dissoc (applied repo role effects) ::op))

(defn transact
  "Does `effects` to the project `repo` is connected to, as one operation."
  [{:keys [conn] :as repo} role effects]
  (value/writable! conn)
  (store-commits! repo role effects)
  (db/with-lock (db/name-of conn)
    (fn []
      (when ops/*op* (throw (ex-info "Effects are transacted outside of any operation" {})))
      (let [{:keys [db-before db-after] ::keys [op] :as r} (applied repo role effects)
            changed? (not (identical? (:conn db-before) (:conn db-after)))]
        (when changed? (ops/record! conn (:conn db-before) (:conn db-after) op))
        (cond-> (dissoc r ::op)
          changed? (assoc :db-after (assoc repo :conn (ops/value conn))))))))
