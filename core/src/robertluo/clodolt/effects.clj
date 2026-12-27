(ns robertluo.clodolt.effects
  "Effects: what is to be done to a project, as data, and the one place where
  it is done. An effect is [collection query value], a write as the API has
  it (docs/api.md): query nil creates, value nil deletes. See
  `robertluo.clodolt/transact`."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.working-copy :as working-copy]
            [sg.flybot.lasagna.collection :as coll]))

(def ^:private id-keys
  "What a created entity is known by, where its id is made for it."
  (merge {:changes :change/id}
         (select-keys views/id-keys [:namespaces :definitions :methods :extensions :decisions])))

(def ^:private naming
  "The attributes whose value is an id, or a vector of them: there, a keyword
  is a temporary one."
  #{:change/id :change/parents :branch/change :op/change
    :ns/id :require/ns :ref/ns :keyword/ns-ref :map/ns-ref
    :definition/id :definition/follows :method/id :method/follows :extension/id :extension/follows
    :file/order :decision/id})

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

(defn- check-write!
  "Checks write `q` `v` on collection `k` against what `role` may make there."
  [role k q v]
  (let [{:keys [query create update delete]} (or (schema/writes role k) (refuse :forbidden (str "No effects on " k " here")))
        check (fn [what s x]
                (when-not s (refuse :invalid-mutation (str (name k) " are not " what " here")))
                (when-let [e (m/explain s x)] (refuse :invalid-mutation (pr-str (me/humanize e)))))]
    (cond (nil? q) (check "created" create v)
          (nil? v) (check "deleted" delete q)
          :else (do (check "written" query q) (check "written" update v)))))

(defn- set-project!
  "Sets how the project is kept, outside its history: where it lives and how
  its tests run, which is a server admin's to say."
  [{:keys [conn name server-admin?]} q v]
  (when-not (and server-admin? (server-admin?))
    (refuse :forbidden "A project's directory, test command and remotes are a server admin's to set"))
  (let [{:keys [query update]} (schema/writes :admin :project)]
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
        _ (when-not (schema/writes role k) (refuse :forbidden (str "No effects on " k " here")))
        _ (when-not project? (check-write! role k q v))
        c (when-not project? (get (api/project-tree-of draft role false) k))
        _ (when-not (or project? (satisfies? coll/Mutable c)) (refuse :forbidden (str "No effects on " k " here")))
        r (if project? (set-project! draft q v) (coll/mutate! c q v))]
    (when (coll/error? r) (let [{:keys [type message]} (::coll/error r)] (refuse type message)))
    (cond-> ids temp (assoc temp (or (get r id-key) (refuse :invalid-mutation (str temp " names nothing")))))))

(defn- code-edit
  "Code effect `effect` as an edit of `api/write-code!`, and the temporary ids
  known after it: [edit ids]. The id of what it creates is made here, unless
  it is given, a UUID."
  [before role ids effect]
  (check-shape! effect)
  (let [[k q v] effect
        id-key (when (nil? q) (id-keys k))
        given (get v id-key)
        temp (when (keyword? given) given)
        _ (when (contains? ids temp) (refuse :invalid-mutation (str "Two effects create " temp)))
        _ (when-not (schema/writes role k) (refuse :forbidden (str "No effects on " k " here")))
        q (some->> (resolved q ids) (unmoved before))
        v (resolved (cond-> v (or temp (uuid? given)) (dissoc id-key)) ids)
        _ (check-write! role k q v)
        id (cond q (get q (api/code-key k))
                 (nil? id-key) (get v (api/code-key k))
                 (uuid? given) given
                 :else (random-uuid))]
    [[k q v id] (cond-> ids temp (assoc temp id))]))

(defn- change-of [[_ q v]] (:change/id (or q v)))

(defn- located
  "Calls `f`; what it throws says which effect it is about: the one at `i`, or
  so many after it (`:edit`)."
  [effects i f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (let [i (+ i (:edit (ex-data e) 0))]
           (throw (ex-info (ex-message e)
                           (-> (ex-data e) (dissoc :edit) (assoc :type (api/error-type e) :effect (nth effects i) :index i))
                           e))))))

(defn- done-all
  "Does `effects` to `draft` in order, those on one change's code that follow
  each other as one amend of it. Answers what the temporary ids became."
  [before draft role effects]
  (let [code? (fn [e] (and (vector? e) (contains? api/code-key (first e)) (every? #(or (nil? %) (map? %)) (rest e))))]
    (loop [i 0, ids {}]
      (if (= i (count effects))
        ids
        (let [effect (nth effects i)]
          (if-not (code? effect)
            (recur (inc i) (located effects i #(done before draft role ids effect)))
            (let [n (count (take-while #(and (code? %) (= (change-of effect) (change-of %))) (subvec effects i)))
                  [edits ids] (reduce (fn [[edits ids] j]
                                        (let [[edit ids] (located effects j #(code-edit before role ids (nth effects j)))]
                                          [(conj edits edit) ids]))
                                      [[] ids] (range i (+ i n)))]
              (located effects i #(api/write-code! draft (change-of (first edits)) edits nil))
              (recur (+ i n) ids))))))))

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
        ids (done-all before draft role effects)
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
        (located effects i #(done nil repo role {} effect))))))

(defn with [repo role effects] (dissoc (applied repo role effects) ::op))

(defn- registry's
  "The effect among `effects` on what the registry holds of a project, not its
  own database: grants, its description, its being there. It is alone."
  [effects]
  (let [effects (first (tx effects))]
    (when (sequential? effects)
      (when-let [e (some (fn [[k _ v :as e]]
                           (when (or (= :grants k) (and (= :project k) (or (nil? v) (contains? v :project/description)))) e))
                         (filter vector? effects))]
        (when (next effects)
          (refuse :invalid-mutation "What the registry holds of a project, its grants and description, is written in transactions of their own"))
        e))))

(defn- write-registry! [{:keys [conn root name] :as repo} role [k q v :as effect]]
  (when-not root (refuse :forbidden (str "No effects on " k " here: the project is not connected to by a registry")))
  (let [before (assoc repo :conn (ops/value conn))]
    (located [effect] 0 #(do (check-write! role k q v)
                             (working-copy/ask root (working-copy/in-project name (working-copy/write k q v)))))
    {:db-before before :db-after (assoc repo :conn (ops/value conn)) :tempids {} :operation nil}))

(defn- transact-own [{:keys [conn] :as repo} role effects]
  (store-commits! repo role effects)
  (db/with-lock (db/name-of conn)
    (fn []
      (when ops/*op* (throw (ex-info "Effects are transacted outside of any operation" {})))
      (let [{:keys [db-before db-after] ::keys [op] :as r} (applied repo role effects)
            changed? (not (identical? (:conn db-before) (:conn db-after)))]
        (when changed? (ops/record! conn (:conn db-before) (:conn db-after) op))
        (cond-> (dissoc r ::op)
          changed? (assoc :db-after (assoc repo :conn (ops/value conn))))))))

(defn transact
  "Does `effects` to the project `repo` is connected to, as one operation."
  [{:keys [conn] :as repo} role effects]
  (value/writable! conn)
  (if-let [effect (registry's effects)]
    (write-registry! repo role effect)
    (transact-own repo role effects)))

(defmethod api/operate! :transact [repo role {:op/keys [description effects]}]
  (when (value/draft? (:conn repo))
    (refuse :invalid-mutation "A transaction is no effect of another"))
  (let [{:keys [operation tempids]}
        (try (transact-own repo role {:tx-data effects :tx-meta {:description description}})
             (catch clojure.lang.ExceptionInfo e
               (let [{:keys [index effect]} (ex-data e)]
                 (throw (if index
                          (ex-info (str "Nothing was done. Effect " index ", on " (first effect) ": " (ex-message e))
                                   (ex-data e) e)
                          e)))))]
    (when-not operation (refuse :invalid-mutation "These effects change nothing"))
    (cond-> operation (seq tempids) (assoc :op/tempids tempids))))
