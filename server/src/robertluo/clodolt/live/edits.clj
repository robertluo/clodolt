(ns robertluo.clodolt.live.edits
  "What a client's edit of a live change (`robertluo.clodolt.live`) is as effects,
  and what a request and an operation are about: pure."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.lasagna.sync :as sync]))

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

(def ^:private order [:namespaces :files :definitions :methods :extensions :vars :assets :decisions :platforms :conflicts])

(defn- keys-of [s] (if s (set (map first (m/children s))) #{}))

(defn- checked
  "`v` checked against write schema `s`."
  [s v]
  (if (m/validate s v) v (refuse :invalid-mutation (str (me/humanize (m/explain s v))))))

(defn- edit-of
  "The effect a proposal has on entity [k q]."
  [change writes removed before after paths [k q :as at]]
  (let [id-key (wire/id-keys k)
        id (get q id-key)
        {:keys [create update]} (get writes k)
        old (sync/get-path before at nil)
        new (sync/get-path after at nil)
        attrs (set (keep #(when (= at (subvec % 0 2)) (get % 2)) paths))]
    (cond
      (or (removed at) (nil? new)) [k {:change/id change id-key id} nil]

      (and (nil? old) (nil? create)) (refuse :forbidden (str "Nothing is created in " (name k) " here"))

      (nil? old)
      (let [allowed (disj (keys-of create) :change/id)
            extra (remove (conj allowed id-key) (keys new))]
        (when (seq extra) (refuse :forbidden (str "Read-only: " (str/join ", " (sort extra)))))
        [k nil (assoc (checked create (assoc (select-keys new allowed) :change/id change)) id-key id)])

      :else
      (let [extra (remove (keys-of update) attrs)]
        (when (seq extra) (refuse :forbidden (str "Read-only: " (str/join ", " (sort extra)))))
        [k {:change/id change id-key id} (checked update (select-keys new attrs))]))))

(defn effects
  "What transacts a proposal, {:paths :removed :before :after}, on change
  `change`, `writes` being the write schemas of who sent it: its edits, creates
  and updates first (namespaces before what goes in them), then deletes, the
  other way round. Nil when it holds none."
  [change writes {:keys [paths removed before after]}]
  (let [paths (mapv vec paths)
        removed (set (map vec removed))
        entities (distinct (map #(subvec % 0 2) (filter #(<= 2 (count %)) paths)))
        es (for [at entities] (edit-of change writes removed before after paths at))
        rank (fn [[k _ v]] (let [i (.indexOf ^java.util.List order k)] (if v [0 i] [1 (- i)])))]
    (when-let [odd (seq (filter #(< (count %) 2) paths))]
      (refuse :forbidden (str "Not an entity: " (pr-str (first odd)))))
    (when (seq es)
      {:tx-data (vec (sort-by rank es))
       :tx-meta {:description (str "Live edit in change " (subs change 0 (min 12 (count change))))}})))

(defn error-of
  "Exception `e` as a client is told of it: {:type :message}."
  [^Exception e]
  (let [{:keys [type]} (ex-data e)
        msg (ex-message e)]
    (cond
      (and msg (str/starts-with? msg "Another CloDolt operation")) {:type :unavailable :message msg}
      type {:type type :message msg}
      (and msg (re-find #"^No (change|branch)" msg)) {:type :not-found :message msg}
      :else {:type :rejected :message (or msg (str e))})))

(defn asked
  "The [project change] a request for `uri` is about, below `path`, or nil."
  [path uri]
  (let [prefix (str path "/")]
    (when (and uri (str/starts-with? uri prefix))
      (let [[project change] (str/split (subs uri (count prefix)) #"/" 2)] [project change]))))

(defn changed
  "The changes whose code `paths` (`clodolt/watch`) say is another now."
  [paths]
  (distinct (keep #(get-in % [3 :change/id]) paths)))
