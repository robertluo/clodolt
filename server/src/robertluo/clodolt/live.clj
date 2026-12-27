(ns robertluo.clodolt.live
  "Editing a change live (docs/api.md, Serving and sync): clients hold a
  replica of one change's code, edit it offline or online, and see each
  other's edits and any other write as they happen. Built on lasagna-sync's
  `:replica` mode over Server-Sent Events.

  One sync server per change, made when its first client connects at
  `<path>/<project>/<change-id>` (the full id). Its source is the change's
  code as now: the collections of the API's code, each keyed by its own id
  (`layout`), without `:change/id`. A client subscribes with
  `{:mode :replica}`; who it is from decides what it may do, as in the API:
  a project's readers read only, and who holds no role in it finds
  nothing there.

  A client's change is written as one operation (an amend of the change,
  rebasing its descendants) by the accept function, under the rules of the
  API's writes: only writable attributes, as the write schemas say, and a
  write the graph refuses is rejected, which rolls it back on the client.
  What a write changes besides (a new var, a require) and every other
  operation on the change reach the clients through the operation log.
  Assets are here too, their content bytes, carried by `handlers`: a client
  connects with them, `(remote-sync/connect transport {:replica …
  :handlers live/handlers})`."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.pullable.remote.sync :as remote-sync]
            [sg.flybot.pullable.remote.sync.sse :as sse]
            [sg.flybot.pullable.sync :as sync]
            [sg.flybot.pullable.sync.lww :as lww]
            [sg.flybot.pullable.sync.server :as server]))

(def id-keys
  "The live collections and the id key of each."
  wire/id-keys)

(def layout
  "The lww layout of a change's code, the same on the server and every
  client: `(lww/replica (assoc layout :actor id))`."
  wire/layout)

(def handlers
  "Wire handlers for what the live tree holds besides plain data, the same
  on the server and every client: an asset's bytes, as base64."
  wire/handlers)

;; ---------------------------------------------------------------------------
;; The source

(defn- entity-coll
  "A read-only collection of entities `es` (a delay) keyed by `id-key`."
  [id-key es]
  (let [by-id (delay (into {} (map (juxt id-key identity)) @es))]
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf]
        (if-some [id (and (map? q) (get q id-key))]
          (get @by-id id nf)
          (or (some #(when (and (map? q) (= q (select-keys % (keys q)))) %) @es) nf)))
      clojure.lang.Seqable
      (seq [_] (seq @es)))))

(defn tree
  "The code of change `change` of the project at `conn` as now, keyed for the
  replica."
  [conn change]
  (let [db (delay (clodolt/db conn))]
    (into {} (for [[k id-key] id-keys]
               [k (entity-coll id-key (delay (mapv #(dissoc % :change/id)
                                                   ('es (clodolt/pull @db {k {{:change/id change} '?es}})))))]))))

;; ---------------------------------------------------------------------------
;; Accepting a client's change

(defn- refuse [type msg] (throw (ex-info msg {:type type})))

(def ^:private order [:namespaces :files :definitions :methods :extensions :vars :assets :decisions :conflicts])

(defn- keys-of [s] (set (map first (m/children s))))

(defn- checked
  "`v` checked against write schema `s`."
  [s v]
  (if (m/validate s v) v (refuse :invalid-mutation (str (me/humanize (m/explain s v))))))

(defn- edit-of
  "The effect a proposal has on entity [k q]."
  [change writes removed before after paths [k q :as at]]
  (let [id-key (id-keys k)
        id (get q id-key)
        {:keys [create update]} (get writes k)
        old (sync/get-path before at nil)
        new (sync/get-path after at nil)
        attrs (set (keep #(when (= at (subvec % 0 2)) (get % 2)) paths))]
    (cond
      (or (removed at) (nil? new)) [k {:change/id change id-key id} nil]

      (nil? old)
      (let [allowed (disj (keys-of create) :change/id)
            extra (remove (conj allowed id-key) (keys new))]
        (when-not create (refuse :forbidden (str "Nothing is created in " (name k) " here")))
        (when (seq extra) (refuse :forbidden (str "Read-only: " (str/join ", " (sort extra)))))
        [k nil (assoc (checked create (assoc (select-keys new allowed) :change/id change)) id-key id)])

      :else
      (let [extra (remove (keys-of update) attrs)]
        (when (seq extra) (refuse :forbidden (str "Read-only: " (str/join ", " (sort extra)))))
        [k {:change/id change id-key id} (checked update (select-keys new attrs))]))))

(defn- edits
  "The effects of a proposal, creates and updates first (namespaces before
  what goes in them), then deletes, the other way round."
  [change writes {:keys [paths removed before after]}]
  (let [paths (mapv vec paths)
        removed (set (map vec removed))
        entities (distinct (map #(subvec % 0 2) (filter #(<= 2 (count %)) paths)))
        es (for [at entities] (edit-of change writes removed before after paths at))
        rank (fn [[k _ v]] (let [i (.indexOf ^java.util.List order k)] (if v [0 i] [1 (- i)])))]
    (when-let [odd (seq (filter #(< (count %) 2) paths))]
      (refuse :forbidden (str "Not an entity: " (pr-str (first odd)))))
    (sort-by rank es)))

(defn- error-of [^Exception e]
  (let [{:keys [type]} (ex-data e)
        msg (ex-message e)]
    (cond
      (and msg (str/starts-with? msg "Another CloDolt operation")) {:type :unavailable :message msg}
      type {:type type :message msg}
      (and msg (re-find #"^No (change|branch)" msg)) {:type :not-found :message msg}
      :else {:type :rejected :message (or msg (str e))})))

(defn- accept
  "The accept function of change `change`'s sync server: a client's edit is
  written on behalf of who the client is."
  [change]
  (let [writes (clodolt/schema :member)]
    (fn [{:keys [tree] :as proposal} cb]
      (cb (try
            (let [conn (or (::writer (meta tree)) (refuse :forbidden "This role reads only"))
                  es (edits change writes proposal)]
              (when (seq es) (clodolt/transact conn {:tx-data (vec es) :tx-meta {:description (str "Live edit in change " (subs change 0 12))}})))
            {:result :ok}
            (catch Exception e {:error (error-of e)}))))))

;; ---------------------------------------------------------------------------
;; Serving

(defn- held
  "The connection to `project` of `who`, or nil when they hold no role in it."
  [projects project who]
  (when who
    (try (clodolt/connect {:project project :registry projects :user who})
         (catch clojure.lang.ExceptionInfo e (when-not (= :not-found (:type (ex-data e))) (throw e))))))

(defn- data-of
  "A client's data tree: the change's code, writable by the project's
  members and admins; nothing for who holds no role in it."
  [projects project change identity-of]
  (fn [request]
    (when-let [conn (held projects project (identity-of request))]
      (let [t (tree conn change)]
        (if (= :reader (clodolt/role conn)) t (with-meta t {::writer conn}))))))

(defn- start-hub [projects project conn change {:keys [identity-of client-id]}]
  (let [hub (remote-sync/start
             {:registry (sync/registry {:replica (lww/replica (assoc layout :actor "server"))
                                        :source #(tree conn change)
                                        :history (sync/memory-history {:limit 500})})
              :data (data-of projects project change identity-of)
              :accept (accept change)
              :handlers handlers})]
    {:hub hub
     :handler (sse/handler hub {:client-id client-id})}))

(defn- change-exists? [conn change]
  (= change (:change/id ('c (clodolt/pull (clodolt/db conn) {:changes {{:change/id change} '?c}})))))

(defn- client-of
  "The default client id: who the request is from and its `client` query
  parameter."
  [identity-of]
  (fn [request]
    (when-let [c (remote-sync/default-client-id request)]
      (str (:user/name (identity-of request)) "/" c))))

(defn handler
  "Live editing of the changes of the projects of `projects` (a connection
  to a server here), at
  `path`/<project>/<change-id> (\"/live\" by default). `identity-of` takes
  a request and answers who it is from, as for `clodolt/handler`. `client-id`
  derives a client's id from its request (by default, who it is from and
  its `client` query parameter). `interval` is how often (ms) a project's
  operation log is read for other writes, while it has a live change.
  Answers {:handler ring-handler :stop fn}: the handler answers nil for
  another path."
  [projects {:keys [identity-of path interval client-id] :or {path "/live" interval 250} :as opts}]
  (when-not (fn? identity-of) (throw (ex-info "live/handler needs :identity-of, request -> {:user/name :user/email}" {})))
  (let [opts (assoc opts :client-id (or client-id (client-of identity-of)))
        hubs (atom {})
        watches (atom {})
        notify! (fn [project {:keys [changes]}]
                  (doseq [c (distinct (keep #(get-in % [3 :change/id]) changes))
                          :let [{:keys [hub]} (@hubs [project c])]
                          :when hub]
                    (server/notify! hub {:changes (vec (for [k (keys id-keys)] [k]))})))
        ;; `conn` is who first asked for it: a hub reads as them, and each
        ;; client's data and edits go by its own role
        hub-of (fn [conn project change]
                 (or (@hubs [project change])
                     (locking hubs
                       (or (@hubs [project change])
                           (when (change-exists? conn change)
                             (when-not (@watches project)
                               (swap! watches assoc project
                                      (clodolt/watch projects project #(notify! project %) {:interval interval})))
                             (let [h (start-hub projects project conn change opts)]
                               (swap! hubs assoc [project change] h)
                               h))))))
        not-found (fn [what] {:status 404 :headers {"Content-Type" "text/plain"} :body (str "No " what)})
        prefix (str path "/")]
    {:handler (fn [{:keys [uri] :as request}]
                (when (and uri (str/starts-with? uri prefix))
                  (let [[project change] (str/split (subs uri (count prefix)) #"/" 2)
                        conn (held projects project (identity-of request))]
                    (if-not conn
                      (not-found (str "project " project))
                      (if-let [{:keys [handler]} (hub-of conn project change)]
                        (handler request)
                        (not-found (str "change " change)))))))
     :stop (fn []
             (doseq [stop (vals @watches)] (stop))
             (doseq [{:keys [hub]} (vals @hubs), [cid] (remote-sync/clients hub)]
               (remote-sync/disconnect! hub cid)))}))
