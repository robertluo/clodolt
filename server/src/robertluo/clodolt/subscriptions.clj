(ns robertluo.clodolt.subscriptions
  "Subscriptions to the API over HTTP (docs/api.md, Serving and sync):
  lasagna-sync's `:view` mode over Server-Sent Events. A client subscribes
  with a pattern over its own tree, as it would pull it, and is pushed what
  changes in its result whenever a project's operation log says that part
  of the tree changed (`clodolt/watch`): operations from
  any process, the CLI and directory views included.

  The tree is the caller's, built from its request on every run, so a
  subscription sees what a pull would. Nothing is written here: writes go
  to the API."
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.server :as server]))

(defn- client-of
  "The default client id: who the request is from and its `client` query
  parameter."
  [identity-of]
  (fn [request]
    (when-let [c (remote-sync/default-client-id request)]
      (when-let [who (identity-of request)]
        (str (:user/name who) "/" c)))))

(defn handler
  "Subscriptions to the API of the projects of `projects` (a
  connection to a server here), at `path`
  (\"/sync\" by default): a client connects with lasagna-remote's SSE
  transport and subscribes in `:view` mode. `identity-of` takes a request
  and answers who it is from, as for `http/handler`; `client-id` derives a
  client's id from its request (by default, who it is from and its
  `client` query parameter). `interval` is how often (ms) the operation log
  of a project someone subscribed in is read. Answers {:handler
  ring-handler :stop fn}: the handler answers nil for another path."
  [projects {:keys [identity-of path interval client-id] :or {path "/sync" interval 500}}]
  (when-not (fn? identity-of) (throw (ex-info "subscriptions/handler needs :identity-of, request -> {:user/name :user/email}" {})))
  (let [watches (atom {})
        hub (promise)
        watch! (fn [project]
                 (when-not (@watches project)
                   (locking watches
                     (when-not (@watches project)
                       (swap! watches assoc project
                              (clodolt/watch projects project
                                         (fn [{:keys [changes]}]
                                           (when (seq changes) (server/notify! @hub {:changes changes})))
                                         {:interval interval}))))))
        data (fn [request]
               (when-let [who (identity-of request)]
                 (let [{:keys [data]} (clodolt/api projects who)]
                   (doseq [p (keys (:projects data))]
                     ;; one that cannot be read is tried again by who connects next
                     (try (watch! (name p)) (catch Exception _ nil)))
                   data)))
        h (remote-sync/start {:registry (sync/registry) :data data :handlers wire/handlers})
        _ (deliver hub h)
        sse-handler (sse/handler h {:client-id (or client-id (client-of identity-of))})]
    {:handler (fn [{:keys [uri] :as request}]
                (when (= uri path)
                  (sse-handler request)))
     :stop (fn []
             (doseq [stop (vals @watches)] (stop))
             (doseq [[cid] (remote-sync/clients h)]
               (remote-sync/disconnect! h cid)))}))
