(ns robertluo.clodolt.working-copy
  "What a directory view of a change keeps, under .clodolt/: what it is a view
  of (`working-copy.edn`: project, change, commit, branch, server) and the
  entities it was taken from (`base.transit`); and how an API is reached, a
  pull function: from a pattern to its bindings, or {:errors [...]}.
  `robertluo.clodolt.directory` does the rest."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [sg.flybot.lasagna.remote.format :as format]))

(def state-path ".clodolt/working-copy.edn")
(def ^:private base-path ".clodolt/base.transit")

(def colls [:namespaces :vars :definitions :methods :extensions :files :assets :decisions :conflicts])

(def ^:private transit (format/transit-json {:strict? false}))

;; ---------------------------------------------------------------------------
;; The API

(defn remote
  "A pull function over HTTP: lasagna-remote's protocol to the API at `url`
  (e.g. http://127.0.0.1:8080/api), each request carrying `headers` (the
  credentials the server's authentication takes). Errors are answered as
  data, {:errors [...]}, as `api/local` answers them."
  ([url] (remote url {}))
  ([url {:keys [headers]}]
   (let [client (java.net.http.HttpClient/newHttpClient)
         media (format/media-type transit)]
     (fn [pattern]
       (let [req (-> (java.net.http.HttpRequest/newBuilder (java.net.URI/create url))
                     (.header "Content-Type" media)
                     (.header "Accept" media)
                     (as-> b (reduce-kv (fn [b k v] (.header ^java.net.http.HttpRequest$Builder b (str k) (str v))) b headers))
                     (.POST (java.net.http.HttpRequest$BodyPublishers/ofString (format/encode transit {:pattern pattern})))
                     (.build))
             res (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
         (try (format/decode transit (.body res))
              (catch Exception _
                {:errors [{:code :http :reason (str "HTTP " (.statusCode res) " from " url)}]})))))))

(defn ask
  "The bindings of `pattern`; an ex-info for its first error."
  [pull pattern]
  (let [r (pull pattern)]
    (when-let [[e] (:errors r)]
      (throw (ex-info (str (:reason e)) {:type (:code e) :errors (:errors r)})))
    r))

(defn write
  "The pattern of a write on collection `k`, `[query value]`, its answer bound
  to `written`."
  [k q v]
  {k {[q v] '?written}})

(defn in-project
  "`tree` as a pattern inside `project`."
  [project tree]
  {:projects {(keyword project) tree}})

;; ---------------------------------------------------------------------------
;; The view's own files

(defn write-state! [dir st]
  (let [f (io/file dir state-path)]
    (io/make-parents f)
    (spit f (pr-str st))))

(defn read-state
  "What the view in `dir` is a view of: {:project :change :commit :branch
  :server}."
  [dir]
  (let [f (io/file dir state-path)]
    (when-not (.isFile f)
      (throw (ex-info (str "Not a view: no " state-path " (export it again)") {:dir (str dir)})))
    (edn/read-string (slurp f))))

(defn write-base! [dir es]
  (let [f (io/file dir base-path)]
    (io/make-parents f)
    (spit f (format/encode transit (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs)))))))

(defn read-base [dir] (format/decode transit (slurp (io/file dir base-path))))

(defn edited? [{:keys [entities removed]}]
  (boolean (or (some seq (vals entities)) (some seq (vals removed)))))

(defn edit-summary [{:keys [entities removed]}]
  (str/join ", " (concat (for [[k es] entities :when (seq es)] (str (count es) " " (name k) " written"))
                         (for [[k ids] removed :when (seq ids)] (str (count ids) " " (name k) " removed")))))
