(ns robertluo.clodolt.server
  "Serving the API, subscriptions and live editing over HTTP with Jetty,
  and beside them what is given as `:web`, the web client say. For an application with its own server:
  `robertluo.clodolt.http/handler`, `robertluo.clodolt.subscriptions/handler`,
  `robertluo.clodolt.live/handler` are the Ring handlers."
  (:require [clojure.string :as str]
            [ring.adapter.jetty :as jetty]
            [robertluo.clodolt.http :as http]
            [robertluo.clodolt.live :as live]
            [robertluo.clodolt.subscriptions :as subscriptions]))

(defn start!
  "Serves the API of the projects of `projects`, a connection to a server here
  (`(clodolt/connect {:registry nil})`), at /api, subscriptions
  to it at /sync, live editing at /live/<project>/<change-id>, and `web`, a
  Ring handler (`robertluo.clodolt.web/handler`, the web client), at every
  other path, on `host` (127.0.0.1 by default) and `port` (8080 by default; 0 picks a free
  one). `identity-of` takes a request and answers who it is from,
  {:user/name :user/email}; without it, every request is from `user`, such
  an identity, which suits a server only you reach. Answers the server:
  `port` tells its port, `join` waits for it, `stop!` stops it."
  [projects {:keys [host port identity-of user web] :or {host "127.0.0.1" port 8080}}]
  (let [identity-of (or identity-of
                        (when user (constantly user))
                        (throw (ex-info "start! needs :identity-of, request -> {:user/name :user/email}, or :user" {})))
        api (http/handler projects {:identity-of identity-of})
        {live :handler stop-live :stop} (live/handler projects {:identity-of identity-of})
        {subs :handler stop-subs :stop} (subscriptions/handler projects {:identity-of identity-of})
        handler (fn [{:keys [uri] :as request}]
                  (or (live request)
                      (subs request)
                      (when (and web (not (str/starts-with? uri "/api"))) (web request))
                      (api request)))
        jetty (jetty/run-jetty handler {:host host :port port :join? false})]
    {:jetty jetty :stop-live (fn [] (stop-subs) (stop-live))}))

(defn port [{:keys [^org.eclipse.jetty.server.Server jetty]}]
  (.getLocalPort ^org.eclipse.jetty.server.ServerConnector (first (.getConnectors jetty))))

(defn join [{:keys [^org.eclipse.jetty.server.Server jetty]}] (.join jetty))

(defn stop! [{:keys [^org.eclipse.jetty.server.Server jetty stop-live]}]
  (stop-live)
  (.stop jetty))
