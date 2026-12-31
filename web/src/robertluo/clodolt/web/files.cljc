(ns robertluo.clodolt.web.files
  "The files of a change as a tree (docs/web.md, Panes, pages and routes): what
  is code, data, of a kind of files, or any other, by path alone. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.own :as own]))

(defn data?
  "Whether file entity `f` is data (EDN, all its content in its head), not
  how a namespace is exported."
  {:examples {[{:file/dialect :edn}] true, [{:file/dialect :clj :file/ns 1}] false, [{:file/dialect :clj}] true}}
  [f]
  (or (= :edn (:file/dialect f)) (nil? (:file/ns f))))

(defn kinds
  "Which of the project's `kinds` are files: their names."
  {:examples '{[[{:kind/name :tickets} {:kind/name :pages :kind/format {:markdown ["*.md"]}} {:kind/name :parts :kind/part-of :pages}]] [:pages]}}
  [kinds]
  (vec (sort (map :kind/name (filter :kind/format kinds)))))

(defn- of-kinds
  "The files that are entities, `pages` being those of each kind that is files."
  {:examples '{[nil] []
               [{:pages [{:change/id "c" :page/id 1 :page/path "a.md"}]}] [{:path "a.md" :route {:page :entity :kind "pages" :id "1"}}]}}
  [pages]
  (vec (for [[k es] pages, e es
             :let [path (some (fn [[a v]] (when (= "path" (name a)) v)) e)] :when path]
         {:path path :route {:page :entity :kind (name k) :id (str (own/id e))}})))

(defn listed
  "Every file of a change, of the index of its code `ix`, its `assets` and
  `pages`, those of each kind that is files: [{:path :route}], the route within
  the change, with the `:ns` whose file it is, or the `:asset`."
  [ix assets pages]
  (let [nses (:ns-by-id ix)
        files (for [{:file/keys [path ns] :as f} (:files ix) :let [n (when-not (data? f) (nses ns))]]
                (if n {:path path :route {:page :ns :ns (:ns/name n)} :ns n} {:path path :route {:page :file :path path}}))
        there (into #{} (keep (comp :ns/id :ns)) files)]
    (vec (concat files
                 ;; one that is in no file is still to be found
                 (for [n (code/project-namespaces ix) :when (not (there (:ns/id n)))]
                   {:path (:ns/name n) :route {:page :ns :ns (:ns/name n)} :ns n})
                 (of-kinds pages)
                 (for [{:asset/keys [path] :as a} assets] {:path path :route {:page :asset :path path} :asset a})))))

(defn- decoded [s]
  #?(:clj (try (java.net.URLDecoder/decode (str/replace s "+" "%2B") "UTF-8") (catch IllegalArgumentException _ s))
     :cljs (try (js/decodeURIComponent s) (catch :default _ s))))

(defn target
  "What a link to `url` in the file at `from` leads to: {:path :at}, the path in
  the project and the place in it; nil when that is outside."
  {:examples {["docs/a.md" "../b%20c.md#d"] {:path "b c.md" :at "d"}
              ["docs/a.md" "./x/"] {:path "docs/x"}, ["docs/a.md" "/x"] {:path "x"}
              ["docs/a.md" "#d"] {:path "docs/a.md" :at "d"}, ["a.md" "../b"] nil, ["docs/a.md" ".."] {:path ""}}}
  [from url]
  (let [[_ p at] (re-find #"^([^?#]*)[^#]*(?:#(.*))?$" url)
        steps (concat (when-not (str/starts-with? p "/") (butlast (str/split from #"/"))) (str/split (decoded p) #"/"))
        path (if (= "" p) from
                 (some->> (reduce (fn [out x] (case x ("" ".") out ".." (if (seq out) (pop out) (reduced nil)) (conj out x))) [] steps)
                          (str/join "/")))]
    (when path (cond-> {:path path} (seq at) (assoc :at (decoded at))))))

(defn led-to
  "The route, among `files` as `listed`, that a link to `url` in the file at
  `from` leads to; of a directory, that of its README."
  {:examples {[[{:path "x/README.md" :route {:page :asset :path "x/README.md"}}] "a.md" "x#b"] {:page :asset :path "x/README.md" :at "b"}
              [[{:path "a.clj" :route {:page :ns :ns "a"}}] "b.md" "a.clj"] {:page :ns :ns "a"}, [[] "a.md" "b"] nil}}
  [files from url]
  (when-let [{:keys [path at]} (target from url)]
    (let [readme (str (when (seq path) (str path "/")) "readme.md")
          is (fn [f] (some #(when (f (:path %)) (:route %)) files))]
      (some-> (or (is #{path}) (is #(= readme (str (subs % 0 (inc (or (str/last-index-of % "/") -1))) (str/lower-case (last (str/split % #"/")))))))
              (cond-> at (assoc :at at))))))

(defn tree
  "`files`, each with a `:path`, as directories and files, by name: {:dirs
  :files}, a directory having its `:name` and `:path` too, a file its `:name`.
  One that holds another only is one with it, `src/a`."
  {:examples {[[]] {:dirs [] :files []}
              [[{:path "b"} {:path "A"} {:path "x/y/c"} {:path "x/y/z/d"}]]
              {:dirs [{:name "x/y" :path "x/y" :files [{:path "x/y/c" :name "c"}]
                       :dirs [{:name "z" :path "x/y/z" :dirs [] :files [{:path "x/y/z/d" :name "d"}]}]}]
               :files [{:path "A" :name "A"} {:path "b" :name "b"}]}}}
  [files]
  (let [by-name (fn [xs] (vec (sort-by (juxt (comp str/lower-case :name) :name) xs)))
        level (fn level [at files]
                (let [{here false below true} (group-by #(boolean (next (:to %))) files)]
                  {:dirs (by-name (for [[n fs] (group-by (comp first :to) below)
                                        :let [path (str at n), {[d & more] :dirs :as in} (level (str path "/") (map #(update % :to next) fs))]]
                                    (if (and d (empty? more) (empty? (:files in)))
                                      (update d :name #(str n "/" %))
                                      (assoc in :name n :path path))))
                   :files (by-name (for [{[n] :to :as f} here] (-> f (dissoc :to) (assoc :name n))))}))]
    (level "" (map #(assoc % :to (str/split (:path %) #"/")) files))))

(defn at
  "The path, among `files` as `listed`, of the one that `route` shows something
  of."
  {:examples {[[{:path "a.clj" :route {:page :ns :ns "a"}}] {:page :var :ns "a" :name "f"}] "a.clj"
              [[{:path "a.clj" :route {:page :ns :ns "a"}}] {:page :file :path "a.clj"}] "a.clj"
              [[{:path "a.md" :route {:page :entity :kind "pages" :id "1"}}] {:page :history :of :entity :kind "pages" :id "1"}] "a.md"
              [[{:path "a.clj" :route {:page :ns :ns "a"}}] {:page :change}] nil}}
  [files {:keys [page ns path kind id]}]
  (:path (first (filter (fn [{r :route p :path}]
                          (cond ns (= ns (:ns r))
                                path (= path p)
                                (and id (not= :view page)) (= [kind id] [(:kind r) (:id r)])))
                        files))))

(defn within?
  "Whether the file at `path` is in the directory at `dir`."
  {:examples {["a/b" "a/b/c"] true, ["a/b" "a/bc"] false, ["a" nil] false}}
  [dir path]
  (boolean (some-> path (str/starts-with? (str dir "/")))))
