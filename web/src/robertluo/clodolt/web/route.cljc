(ns robertluo.clodolt.web.route
  "The web client's routes (docs/web.md, Pages and routes): a path and the
  page it names, both ways. A route is a map: `:page`, and what the page is
  of: `:project`, `:rev` (a change id, a prefix of one, or a branch name),
  `:ns`, `:name`, `:path`, or, of what the project declares, `:kind` and `:id`;
  of a page it brings, `:id`. Of a file, `:at` is a place in it, the fragment."
  (:require [clojure.string :as str]))

(def ^:private project-name #"[a-z][a-z0-9_-]*")

(defn- decode [s]
  #?(:clj (java.net.URLDecoder/decode (str/replace s "+" "%2B") "UTF-8")
     :cljs (js/decodeURIComponent s)))

(defn- encode [s]
  #?(:clj (-> (java.net.URLEncoder/encode (str s) "UTF-8") (str/replace "+" "%20"))
     :cljs (js/encodeURIComponent s)))

(defn place "The place in a page that `path` names, its fragment." [path]
  (some-> (re-find #"#(.+)$" (or path "")) second decode))

(defn parse
  "The route of `path` (the query ignored, and the fragment but in a file);
  `{:page :not-found}` for a path that names no page."
  [path]
  (let [at (place path)
        placed #(cond-> % at (assoc :at at))
        p (-> (or path "/") (str/replace #"[?#].*$" ""))
        segments (mapv decode (remove str/blank? (str/split p #"/")))
        [a project b rev c & more] segments
        project? (and (= "p" a) project (re-matches project-name project))]
    (cond
      (empty? segments) {:page :projects}
      (not project?) {:page :not-found :path p}
      (nil? b) {:page :log :project project}
      (and (= "ops" b) (nil? rev)) {:page :ops :project project}
      (and (= "c" b) rev (nil? c)) {:page :change :project project :rev rev}
      (and (= "c" b) rev (= "ns" c) (= 1 (count more))) {:page :ns :project project :rev rev :ns (first more)}
      (and (= "c" b) rev (= "v" c) (= 2 (count more))) {:page :var :project project :rev rev :ns (first more) :name (second more)}
      (and (= "c" b) rev (= "f" c) (seq more)) (placed {:page :file :project project :rev rev :path (str/join "/" more)})
      (and (= "c" b) rev (= "a" c) (seq more)) (placed {:page :asset :project project :rev rev :path (str/join "/" more)})
      (and (= "c" b) rev (= "h" c) (= "v" (first more)) (= 3 (count more)))
      {:page :history :of :var :project project :rev rev :ns (second more) :name (nth more 2)}
      (and (= "c" b) rev (= "h" c) (= "ns" (first more)) (= 2 (count more)))
      {:page :history :of :ns :project project :rev rev :ns (second more)}
      (and (= "c" b) rev (= "h" c) (= "a" (first more)) (next more))
      {:page :history :of :asset :project project :rev rev :path (str/join "/" (rest more))}
      (and (= "c" b) rev (= "views" c) (= 1 (count more)) (parse-uuid (first more)))
      {:page :view :project project :rev rev :id (first more)}
      (and (= "c" b) rev (= "k" c) (= 1 (count more))) {:page :kind :project project :rev rev :kind (first more)}
      (and (= "c" b) rev (= "k" c) (= 2 (count more)) (parse-uuid (second more)))
      {:page :entity :project project :rev rev :kind (first more) :id (second more)}
      (and (= "c" b) rev (= "h" c) (= "k" (first more)) (= 3 (count more)) (parse-uuid (nth more 2)))
      {:page :history :of :entity :project project :rev rev :kind (second more) :id (nth more 2)}
      :else {:page :not-found :path p})))

(defn path
  "The path of `route`, as `parse` reads it."
  [{:keys [page project rev ns name kind id] :as route}]
  (let [at (str "/p/" project)
        change (str at "/c/" (encode rev))
        fragment (when (:at route) (str "#" (encode (:at route))))]
    (case page
      :projects "/"
      :log at
      :ops (str at "/ops")
      :change change
      :ns (str change "/ns/" (encode ns))
      :var (str change "/v/" (encode ns) "/" (encode name))
      :file (str change "/f/" (str/join "/" (map encode (str/split (:path route) #"/"))) fragment)
      :asset (str change "/a/" (str/join "/" (map encode (str/split (:path route) #"/"))) fragment)
      :kind (str change "/k/" (encode kind))
      :view (str change "/views/" id)
      :entity (str change "/k/" (encode kind) "/" id)
      :history (str change "/h/"
                    (case (:of route)
                      :var (str "v/" (encode ns) "/" (encode name))
                      :ns (str "ns/" (encode ns))
                      :entity (str "k/" (encode kind) "/" id)
                      :asset (str "a/" (str/join "/" (map encode (str/split (:path route) #"/"))))))
      :not-found (:path route "/"))))

(defn change-route?
  "Whether `route` shows something of one change."
  [{:keys [page]}]
  (contains? #{:change :ns :var :file :asset :kind :entity :view :history} page))
