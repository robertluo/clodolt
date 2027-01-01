(ns robertluo.clodolt.writes
  "What an effect, [collection query value] (docs/api.md), does to a project, and
  what several do: pure, on the state `robertluo.clodolt.changes` works on.
  Query nil creates, value nil deletes.

  `env` is that of `changes`, and
    :edit    (fn [collection code query value id]) the code with a write done
    :left-out (fn [code code2 edit]) what of a definition an edit, which made `code`
             be `code2`, left out, texts; nil when nothing
    :unpack  (fn [state commit pack code]) [state told], the state with what `pack`
             makes of a commit's code in it, and what a commit says of that, as `:hold`
    :synced  (fn [env state value]) the operation writing a view back
    :reread  (fn [code]) the code with what its files say as they are read now
    :new-id  (fn []) an id of something in the code
    :taken   the names of the collections the project was given besides CloDolt's own
    :project the project's name, :server-admin? whether who asks is one"
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.kinds :as kinds]))

(defn- refuse [type message] (throw (ex-info message {:type type})))

(defn error-type
  "The type of error `e`, an ex-info."
  [e]
  (or (:type (ex-data e))
      (if (re-find #"^No (branch|operation|change)" (str (ex-message e))) :not-found :invalid-mutation)))

(def code-key
  "The id key of each collection of a change's code."
  {:vars :var/id :namespaces :ns/id :definitions :definition/id :methods :method/id
   :extensions :extension/id :files :file/path :assets :asset/path :decisions :decision/id
   :platforms :platform/name :kinds :kind/name :conflicts :conflict/id})

(def ^:private made-key
  "What a created entity is known by, where its id is made for it."
  (assoc (select-keys code-key [:namespaces :definitions :methods :extensions :decisions]) :changes :change/id))

;; ---------------------------------------------------------------------------
;; Settings

(def settings
  "Project attributes kept as settings, outside its history, by setting."
  {:project/directory :directory :project/test-command :test-command :project/remotes :remotes :project/trusted? :trusted?})

(defn api-url
  "`url`, with the API's path when it names a server alone. Refused when it
  holds credentials."
  [url]
  (let [uri (try (java.net.URI. ^String url) (catch java.net.URISyntaxException _ nil))]
    (when-not (and uri (#{"http" "https"} (.getScheme uri)) (.getHost uri)) (refuse :invalid-mutation (str "Not a server's URL: " url)))
    (when (.getUserInfo uri) (refuse :invalid-mutation "Credentials do not belong in a remote's URL: it is stored"))
    (if (contains? #{"" "/"} (or (.getPath uri) "")) (str (str/replace url #"/$" "") "/api") url)))

(defn git-url
  "`url`, of a Git repository: by https, ssh or a path here. Refused when it
  holds a password, or is anything else: Git runs programs that some name."
  [url]
  (cond
    (re-find #"(?i)^[a-z+]+://[^/@]*:[^/@]*@|^https?://[^/]*@" url) (refuse :invalid-mutation "Credentials do not belong in a remote's URL: it is stored")
    (re-matches #"(?i)(?:https|ssh|file)://[^\s]+|[\w.-]+@[\w.-]+:[^\s:]+|/.*" url) url
    :else (refuse :invalid-mutation (str "Not a Git repository's URL: " url))))

(defn- remote-kept [{:keys [kind url project] :as remote}]
  (if (= :git kind)
    (assoc remote :url (git-url url))
    {:url (api-url url) :project project}))

(defn- check-remote-name [remote]
  (when-not (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]*" (str remote))
    (refuse :invalid-mutation (str "Not a remote's name: " (pr-str remote)))))

(defn kept
  "Project attributes `v`, those that are settings, as they are kept: {setting
  value}, nil for one removed. Of trust only that there is none is kept."
  [v]
  (into {} (for [[k setting] settings :when (contains? v k), :let [x (get v k)]]
             [setting (case setting
                        :remotes (not-empty (into (sorted-map) (for [[remote how] x]
                                                                 (do (check-remote-name remote)
                                                                     [remote (remote-kept how)]))))
                        :trusted? (when (false? x) false)
                        x)])))

(def not-yours
  "Why a setting is not set."
  "A project's settings are a server admin's to set")

(defn- set-project [{:keys [project server-admin?]} s q v]
  (when-not server-admin? (refuse :forbidden not-yours))
  (let [{:keys [query update]} (schema/writes :admin :project)]
    (when-not (and q v (m/validate query q) (m/validate update v))
      (refuse :invalid-mutation "The project is only updated: [:project {:project/name n} {attribute value}]")))
  (when (not= project (:project/name q)) (refuse :not-found (str "No project " (:project/name q) " here")))
  (when-let [k (some #(when-not (settings %) %) (keys v))] (refuse :forbidden (str "No effects on " k " here")))
  {:state (update s :settings merge (kept v))})

;; ---------------------------------------------------------------------------
;; One write

(defn- write-change [env s q {:change/keys [parents description] :as v}]
  (cond (nil? q) (changes/new-change env s parents description)
        (nil? v) (changes/abandon env s (:change/id q))
        :else (changes/edit env s (:change/id q) (when (contains? v :change/description) (str description)) (first parents))))

(defn- write-branch [{protected :immutable :as env} s role q v]
  (let [b (or (:branch/name q) (:branch/name v))
        there? (and (contains? (changes/heads s) b) (not (changes/hidden? b)))]
    (when (and (not= :admin role) (contains? protected b)) (refuse :forbidden (str "Branch " b " is protected")))
    (when (and (nil? q) there?) (refuse :invalid-mutation (str "Branch " b " exists")))
    (when (and q (not there?)) (refuse :not-found (str "No branch " b)))
    (if v (changes/set-branch env s b (:branch/change v)) (changes/delete-branch env s b))))

(defn received
  "The commit that `v` (docs/api.md, Commits) tells of."
  [{:commit/keys [id code parents change description author date]}]
  (when-not (re-matches #"[k-z]{32}" (str change)) (refuse :invalid-mutation (str "Not a change id: " change)))
  {:commit id :code code :parents (vec parents) :change change :description description
   :author (:author/name author) :email (:author/email author) :date date})

(defn receive
  "State `s` with the commit made elsewhere that `v` tells of: on no branch yet.
  As it was when it is there already."
  [{:keys [unpack]} s {:commit/keys [id pack] :as v}]
  (let [{:keys [code] [parent] :parents :as c} (received v)]
    (if-not (changes/received? s c)
      s
      (let [_ (when-not pack (refuse :invalid-mutation (str "Commit " id " comes without its code")))
            [s told] (unpack s parent pack code)]
        (assoc (first (changes/with-commit s (merge c told))) :received? true)))))

(defn- operate [env s role {:op/keys [kind change moves remote seen restores] :as v}]
  (case kind
    :squash (changes/squash env s change)
    :reread (assoc-in (changes/amend env s change (:reread env) "Read again") [:entry :kind] :reread)
    :push (changes/push env s moves (= :admin role))
    :fetch (do (check-remote-name remote) (changes/fetch env s remote seen moves))
    :sync ((:synced env) env s {:change change :base (:op/base v) :branch (:op/branch v)
                                :entities (:op/entities v) :removed (:op/removed v)})
    :undo (changes/undo s)
    :restore (changes/restore s restores)
    :transact (refuse :invalid-mutation "A transaction is no effect of another")))

(defn change-of [[_ q v]] (:change/id (or q v)))

(defn- code-edit
  "Code effect `[k q v]` with the id of what it is about, made for what it
  creates unless it is given: [k q v id]."
  [{:keys [new-id]} [k q v]]
  (let [own? (kinds/own? k)
        given (get (or q v) (if own? (kinds/id-in (or q v)) (code-key k)))]
    (cond (and (nil? q) own?) [k q v (or given (new-id))]
          (and (nil? q) (made-key k)) [k q (dissoc v (made-key k)) (or given (new-id))]
          :else [k q v given])))

(defn- told
  "What `edits` do, in words."
  [edits]
  (let [what (fn [[k q v]] (str (cond (nil? q) "Create " (nil? v) "Delete " :else "Write ") (subs (name k) 0 (dec (count (name k))))))
        whats (distinct (map what edits))]
    (if (next edits)
      (str (count edits) " writes (" (str/join ", " (take 3 whats)) (when (< 3 (count whats)) ", …") ")")
      (first whats))))

(defn write-code
  "`edits` ([collection query value id]) on the code of change `change`, as one
  amend. Throws as the writes do, `:edit` being which."
  [{:keys [edit] :as env} s change edits]
  (changes/amend env s change
                 (fn [g]
                   (reduce-kv (fn [g i [k q v id]]
                                (try (edit k g q v id)
                                     (catch clojure.lang.ExceptionInfo e
                                       (throw (ex-info (ex-message e) (assoc (ex-data e) :edit i) e)))))
                              g (vec edits)))
                 (told edits)))

(defn- commit-of-change [s change]
  (try (changes/resolve-rev (changes/heads s) (changes/commits s) change) (catch clojure.lang.ExceptionInfo _ nil)))

(defn- left-out
  "What `edits` on the code of change `change`, which made state `s` be
  `s2`, left out of what they wrote, by its id: {id [text]}."
  [{:keys [graph-at left-out]} s s2 change edits]
  (let [code #(graph-at % (commit-of-change % change)), was (delay (code s)), is (delay (code s2))]
    (into {} (for [[_ q v id :as edit] edits
                   :when (and q v)
                   :let [texts (left-out @was @is edit)] :when (seq texts)]
               [id texts]))))

(defn write
  "The operation (as `changes` has them) that effect `[k q v]` is, done by
  one of `role`; what it created or wrote is its result's `:id`, and what
  that left out of a definition its `:left-out`."
  [env s role [k q v :as effect]]
  (let [create-only #(when q (refuse :invalid-mutation %))]
    (case k
      :changes (let [r (write-change env s q v)] (assoc-in r [:result :id] (get-in r [:result :change])))
      :branches (write-branch env s role q v)
      :commits (do (create-only "Commits do not change") {:state (receive env s v)})
      :operations (do (create-only "Operations are records: they are only created") (operate env s role v))
      :project (set-project env s q v)
      (let [[_ _ _ id :as edit] (code-edit env effect)
            change (change-of effect)
            {s2 :state :as r} (write-code env s change [edit])
            out (get (left-out env s s2 change [edit]) id)]
        (update r :result merge {:id id} (when out {:left-out out}))))))

;; ---------------------------------------------------------------------------
;; Effects, checked

(defn- check-shape [effect]
  (when-not (and (vector? effect) (= 3 (count effect)) (keyword? (first effect))
                 (every? #(or (nil? %) (map? %)) (rest effect)) (some some? (rest effect)))
    (refuse :invalid-mutation "An effect is [collection query value], one of the last two nil at most")))

(defn check-write
  "Throws unless effect `[k q v]` is one that `role` may make."
  [role [k q v]]
  (let [{:keys [query create update delete]} (or (schema/writes role k) (refuse :forbidden (str "No effects on " k " here")))
        check (fn [what s x]
                (when-not s (refuse :invalid-mutation (str (name k) " are not " what " here")))
                (when-let [e (m/explain s x)] (refuse :invalid-mutation (pr-str (me/humanize e)))))]
    (cond (nil? q) (check "created" create v)
          (nil? v) (check "deleted" delete q)
          :else (do (check "written" query q) (check "written" update v)))))

(def ^:private naming
  "The attributes whose value is an id, or a vector of them: there, a keyword
  is a temporary one."
  #{:change/id :change/parents :branch/change :op/change
    :ns/id :require/ns :ref/ns :keyword/ns-ref :map/ns-ref
    :definition/id :definition/follows :method/id :method/follows :extension/id :extension/follows
    :file/order :decision/id})

(defn- resolved
  "`x` with the temporary ids in it replaced by those they became."
  [x ids]
  (let [id (fn [v] (if (keyword? v) (or (ids v) (refuse :invalid-mutation (str "Nothing before it creates " v))) v))]
    (walk/postwalk (fn [n]
                     (if (and (map-entry? n) (or (naming (key n)) (kinds/own-id? (key n))))
                       (let [[k v] n] (clojure.lang.MapEntry/create k (if (vector? v) (mapv id v) (id v))))
                       n))
                   x)))

(defn- resolved-in-own
  "`v`, what a write says of one of the project's kinds, as `resolved` has it: an
  attribute refers to what it is, or to what it has several of. What is within that
  may be data, whose keywords are its own."
  [v ids]
  (let [id? #(or (naming %) (kinds/own-id? %))
        link (fn [x] (if (and (map? x) (every? #(or (id? %) (#{:short :name} %)) (keys x)))
                       (into {} (map (fn [[k v]] [k (if (and (id? k) (keyword? v)) (ids v v) v)])) x)
                       x))]
    (into {} (for [[a x] v]
               [a (cond (id? a) (get (resolved {a x} ids) a) (vector? a) x (vector? x) (mapv link x) :else (link x))]))))

(defn- unmoved
  "Query `q` without the commit it was computed from, having checked that what
  it names was there in state `before`."
  [before q]
  (let [check (fn [k now what]
                (if-let [[_ at] (find q k)]
                  (if (= at (now)) (dissoc q k) (refuse :conflict (str what " is not at commit " at " any more")))
                  q))]
    (if (contains? q :change/commit)
      (check :change/commit #(some->> (:change/id q) (commit-of-change before)) (str "Change " (:change/id q)))
      (check :branch/commit #(get (changes/heads before) (:branch/name q)) (str "Branch " (:branch/name q))))))

(defn- ready
  "Effect `effect` with nothing temporary in it, checked, and the temporary id it
  gives: [effect temp]."
  [taken before role ids effect]
  (check-shape effect)
  (let [[k q v] effect]
    (when (and (= :kinds k) (nil? q) (contains? (set taken) (:kind/name v)))
      (refuse :invalid-mutation (str "No kind is called " (:kind/name v) ": the project has a collection of that name"))))
  (let [[k q v] effect
        key (when (nil? q) (if (kinds/own? k) (kinds/id-in v) (made-key k)))
        given (get v key)
        temp (when (keyword? given) given)
        _ (when (contains? ids temp) (refuse :invalid-mutation (str "Two effects create " temp)))
        own #(some-> % (resolved-in-own ids))
        was (when (and (kinds/own? k) (map? q)) (find q :entity/was))
        q (some->> (resolved (cond-> q was (dissoc :entity/was)) ids) (unmoved before))
        q (cond-> q was (assoc :entity/was (cond-> (val was) (map? (val was)) own)))
        v ((if (kinds/own? k) own #(resolved % ids)) (cond-> v (or temp (uuid? given)) (dissoc key)))]
    (if (= :project k)
      (when-not (schema/writes role k) (refuse :forbidden (str "No effects on " k " here")))
      (check-write role [k q v]))
    [[k q (cond-> v (uuid? given) (assoc key given))] temp]))

(defn- code? [e] (and (vector? e) (or (contains? code-key (first e)) (kinds/own? (first e))) (every? #(or (nil? %) (map? %)) (rest e))))

(defn- stretches
  "`effects` as [index [effect]]: those on one change's code that follow each
  other are one."
  [effects]
  (->> (map-indexed vector effects)
       (partition-by (fn [[i e]] (if (code? e) (change-of e) [i])))
       (map (fn [es] [(ffirst es) (mapv second es)]))))

(defn located
  "`(f)`; what it throws says which of `effects` it is about: the one at `i`, or
  so many after it (`:edit`)."
  [effects i f]
  (try (f)
       (catch clojure.lang.ExceptionInfo e
         (let [i (+ i (:edit (ex-data e) 0))]
           (throw (ex-info (ex-message e)
                           (-> (ex-data e) (dissoc :edit) (assoc :type (error-type e) :effect (nth effects i) :index i))
                           e))))))

(defn commits-in
  "The commits made elsewhere among `effects`: [index effect]."
  [effects]
  (when (sequential? effects)
    (filter (fn [[_ [k q :as e]]] (and (vector? e) (= :commits k) (nil? q))) (map-indexed vector effects))))

(defn registry-effect
  "The effect among `effects` on what the registry holds of a project, not its
  own database: grants, its description, its being there. It is alone."
  [effects]
  (when-let [e (when (sequential? effects)
                 (some (fn [[k _ v :as e]]
                         (when (or (= :grants k) (and (= :project k) (or (nil? v) (contains? v :project/description)))) e))
                       (filter vector? effects)))]
    (when (next effects)
      (refuse :invalid-mutation "What the registry holds of a project, its grants and description, is written in transactions of their own"))
    e))

(defn- edits-of
  "Code effects `es`, the first of them `effects`' `i`th, as edits, and the
  temporary ids known after them: [edits ids]."
  [env before role effects i es ids]
  (reduce (fn [[edits ids] j]
            (located effects (+ i j)
                     #(let [[effect temp] (ready (:taken env) before role ids (nth es j))
                            [_ _ _ id :as edit] (code-edit env effect)]
                        [(conj edits edit) (cond-> ids temp (assoc temp id))])))
          [[] ids] (range (count es))))

(defn all-done
  "State `s` with `effects` done in order by one of `role`, and what their
  temporary ids became, and what they left out of definitions, by id:
  {:state :tempids :left-out}. Throws when one is refused, saying which."
  [env s role effects]
  (when-not (sequential? effects) (refuse :invalid-mutation "Effects are a vector of [collection query value]"))
  (when (and (next effects) (some #(and (vector? %) (= :operations (first %)) (#{:undo :restore} (:op/kind (peek %)))) effects))
    (refuse :invalid-mutation "Undo and restore are transactions of their own"))
  (let [effects (vec effects)
        step (fn [now ids i f] (located effects i #(let [{:keys [state result]} (changes/step now f)] {:state state :tempids (ids result)})))]
    (reduce (fn [{now :state ids :tempids out :left-out} [i es]]
              (if (code? (first es))
                (let [[edits ids] (edits-of env s role effects i es ids)
                      change (change-of (first edits))
                      done (step now (constantly ids) i #(write-code env % change edits))]
                  (assoc done :left-out (merge-with into out (left-out env now (:state done) change edits))))
                (let [[effect temp] (located effects i #(ready (:taken env) s role ids (first es)))]
                  (assoc (step now #(cond-> ids temp (assoc temp (or (:id %) (refuse :invalid-mutation (str temp " names nothing")))))
                               i #(write env % role effect))
                         :left-out out))))
            {:state s :tempids {} :left-out {}} (stretches effects))))
