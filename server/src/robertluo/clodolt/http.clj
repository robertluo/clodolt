(ns robertluo.clodolt.http
  "The API over HTTP, both ends of it: `handler` serves it and `pull` asks it, by
  lasagna-remote's protocol. CloDolt itself needs neither: a program that embeds
  it asks its connection (docs/api.md, In process)."
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.lasagna.remote :as remote]
            [sg.flybot.lasagna.remote.format :as format])
  (:import (java.net URI)
           (java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpRequest$Builder HttpResponse$BodyHandlers)))

(def ^:private transit (format/transit-json {:strict? false}))
(def ^:private edn "It has bytes as `wire/handlers` say." (format/edn {:strict? false :handlers wire/handlers}))

(defn handler
  "A Ring handler serving the API of the projects of `projects`, a connection to a
  server here, at `:path` (\"/api\"; the caller's schema at `path`/_schema), in
  transit+json or EDN. `:identity-of` takes a request and answers who it is from,
  {:user/name :user/email}, or nil: authentication is the application's."
  [projects {:keys [identity-of path] :or {path "/api"}}]
  (when-not (fn? identity-of) (throw (ex-info "handler needs :identity-of, request -> {:user/name :user/email}" {})))
  (remote/make-handler (fn [request] (clodolt/api projects (identity-of request)))
                       {:path path :formats [transit edn]}))

(defn pull
  "A pull function, from a pattern to its bindings or {:errors [...]}, of the API at
  `url` (e.g. http://127.0.0.1:8080/api), each request carrying `:headers`, the
  credentials the server's authentication takes. `robertluo.clodolt/connect` takes it,
  `:reach`, with a `:url`."
  [url {:keys [headers]}]
  (let [client (HttpClient/newHttpClient)
        media (format/media-type transit)]
    (fn [pattern]
      (let [req (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Content-Type" media)
                    (.header "Accept" media)
                    (as-> b (reduce-kv (fn [b k v] (.header ^HttpRequest$Builder b (str k) (str v))) b headers))
                    (.POST (HttpRequest$BodyPublishers/ofString (format/encode transit {:pattern pattern})))
                    (.build))
            res (.send client req (HttpResponse$BodyHandlers/ofString))]
        (try (format/decode transit (.body res))
             (catch Exception _
               {:errors [{:code :http :reason (str "HTTP " (.statusCode res) " from " url)}]}))))))
