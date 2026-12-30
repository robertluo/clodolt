(ns robertluo.clodolt.web
  "Serving the web client (docs/web.md), and what it needs of a server besides the API
  (`collections`); its pages are in
  `robertluo.clodolt.web.core` and beside it, in ClojureScript."
  (:require [clojure.string :as str]
            [ring.middleware.not-modified :as not-modified]
            [ring.util.mime-type :as mime]
            [ring.util.response :as resp]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.web.excerpts :as excerpts]))

(defn- excerpted [db {of :excerpt/of :as q}]
  (when-let [{id :change/id} ('c (clodolt/pull db {:changes {(select-keys q [:change/id]) '?c}}))]
    (excerpts/answer id (clodolt/excerpt db id of :cljs))))

(def collections
  "`:excerpts`, code of a project that the client runs, for `robertluo.clodolt/connect`
  to a server."
  {:excerpts {:schema [:map-of excerpts/asked [:maybe excerpts/answered]] :read excerpted :follows-code? true}})

(defn- html? [{:keys [headers]}]
  (str/includes? (get headers "accept" "") "text/html"))

(defn handler
  "A Ring handler serving the web client: the files under `public` on the
  classpath, and its page, `public/index.html`, for any other GET asking for
  HTML, a route of the client. Nil for anything else. A browser asks each time
  whether a file is another: those of one build go together. `:web` of
  `robertluo.clodolt.server/start!`."
  [{:keys [uri request-method] :as request}]
  (when (= :get request-method)
    (some-> (if-let [r (when-not (str/ends-with? uri "/") (resp/resource-response uri {:root "public"}))]
              (resp/content-type r (or (mime/ext-mime-type uri) "application/octet-stream"))
              (when (html? request)
                (some-> (resp/resource-response "index.html" {:root "public"})
                        (resp/content-type "text/html; charset=utf-8"))))
            (resp/header "Cache-Control" "no-cache")
            (not-modified/not-modified-response request))))
