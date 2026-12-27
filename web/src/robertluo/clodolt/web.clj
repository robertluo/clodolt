(ns robertluo.clodolt.web
  "Serving the web client (docs/web.md); its pages are in
  `robertluo.clodolt.web.core` and beside it, in ClojureScript."
  (:require [clojure.string :as str]
            [ring.util.mime-type :as mime]
            [ring.util.response :as resp]))

(defn- html? [{:keys [headers]}]
  (str/includes? (get headers "accept" "") "text/html"))

(defn handler
  "A Ring handler serving the web client: the files under `public` on the
  classpath, and its page, `public/index.html`, for any other GET asking for
  HTML, a route of the client. Nil for anything else. `:web` of
  `robertluo.clodolt.server/start!`."
  [{:keys [uri request-method] :as request}]
  (when (= :get request-method)
    (if-let [r (when-not (str/ends-with? uri "/") (resp/resource-response uri {:root "public"}))]
      (resp/content-type r (or (mime/ext-mime-type uri) "application/octet-stream"))
      (when (html? request)
        (some-> (resp/resource-response "index.html" {:root "public"})
                (resp/content-type "text/html; charset=utf-8")
                (resp/header "Cache-Control" "no-cache"))))))
