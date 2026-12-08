(ns robertluo.clodolt.server
  "Serving the API, subscriptions, live editing and the web client over
  HTTP with Jetty. For an application with its own server:
  `robertluo.clodolt.api/handler`, `robertluo.clodolt.subscriptions/handler`,
  `robertluo.clodolt.live/handler` and `web` are the Ring handlers."
  (:require [clojure.string :as str]
            [ring.adapter.jetty :as jetty]
            [ring.util.mime-type :as mime]
            [ring.util.response :as resp]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.live :as live]
            [robertluo.clodolt.subscriptions :as subscriptions]))

(defn- html? [{:keys [headers]}]
  (str/includes? (get headers "accept" "") "text/html"))

(defn web
  "A Ring handler serving the web client (docs/web.md): the files under
  `public` on the classpath, and its page, `public/index.html`, for any
  other GET asking for HTML, a route of the client. Nil for anything else."
  [{:keys [uri request-method] :as request}]
  (when (= :get request-method)
    (if-let [r (when-not (str/ends-with? uri "/") (resp/resource-response uri {:root "public"}))]
      (resp/content-type r (or (mime/ext-mime-type uri) "application/octet-stream"))
      (when (html? request)
        (some-> (resp/resource-response "index.html" {:root "public"})
                (resp/content-type "text/html; charset=utf-8")
                (resp/header "Cache-Control" "no-cache"))))))

(defn start!
  "Serves the API of the projects in registry `reg` at /api, subscriptions
  to it at /sync, live editing at /live/<project>/<change-id> and the web
  client at every other path, on
  `host` (127.0.0.1 by default) and `port` (8080 by default; 0 picks a free
  one). `identity-of` takes a request and answers who it is from,
  {:user/name :user/email}; without it, every request is from `user`, such
  an identity, which suits a server only you reach. Answers the server:
  `port` tells its port, `join` waits for it, `stop!` stops it."
  [reg {:keys [host port identity-of user] :or {host "127.0.0.1" port 8080}}]
  (let [identity-of (or identity-of
                        (when user (constantly user))
                        (throw (ex-info "start! needs :identity-of, request -> {:user/name :user/email}, or :user" {})))
        api (api/handler reg {:identity-of identity-of})
        {live :handler stop-live :stop} (live/handler reg {:identity-of identity-of})
        {subs :handler stop-subs :stop} (subscriptions/handler reg {:identity-of identity-of})
        handler (fn [{:keys [uri] :as request}]
                  (or (live request)
                      (subs request)
                      (when-not (str/starts-with? uri "/api") (web request))
                      (api request)))
        jetty (jetty/run-jetty handler {:host host :port port :join? false})]
    {:jetty jetty :stop-live (fn [] (stop-subs) (stop-live))}))

(defn port [{:keys [^org.eclipse.jetty.server.Server jetty]}]
  (.getLocalPort ^org.eclipse.jetty.server.ServerConnector (first (.getConnectors jetty))))

(defn join [{:keys [^org.eclipse.jetty.server.Server jetty]}] (.join jetty))

(defn stop! [{:keys [^org.eclipse.jetty.server.Server jetty stop-live]}]
  (stop-live)
  (.stop jetty))
