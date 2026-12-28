(ns robertluo.clodolt.runtime.code
  "The code a process is given (`robertluo.clodolt.runtime.process`), and what
  stands beside it on its classpath: pure."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.security MessageDigest)
           (java.util Base64)))

(defn root-of "The innermost of `roots` that `path` is in." [roots path] (some #(when (str/starts-with? path (str % "/")) %) (sort-by (comp - count) roots)))

(defn read-by?
  "Whether `platform` reads the code at `path`."
  {:examples {[:clj "a/b.clj"] true, [:clj "b.cljc"] true, [:bb "b.cljs"] false, [:clj "b.edn"] false
              [:cljs "b.cljs"] true, [:cljs "b.cljc"] true, [:cljs "b.clj"] false}}
  [platform path]
  (boolean (re-find (if (= :cljs platform) #"\.clj[cs]$" #"\.cljc?$") path)))

(defn wanted?
  "Whether `path` is of a namespace that `platform` finds under `roots`, directories
  in the project."
  [platform roots path]
  (boolean (and (read-by? platform path) (root-of roots path))))

(defn by-path
  "`sources` (`robertluo.clodolt/sources`) of the files `wanted?` under `roots`,
  as `load` asks for them: {\"/a/util\" {:ns :file :units}}. Of a .clj and a .cljc
  file for one, the .clj, as Clojure does."
  [roots sources]
  (into {}
        (for [{:keys [path ns units]} (reverse (sort-by :path sources))
              :let [file (subs path (inc (count (root-of roots path))))]]
          [(str "/" (str/replace file #"\.clj[cs]?$" ""))
           {:ns ns :file file
            :units (mapv #(if (:conflict? %) (assoc % :refused "It is in conflict: resolve that first") %) units)}])))

(defn all-in
  "The namespaces of `code` (`by-path`), sorted; refused when `ns` is asked for
  and is none of them."
  [code ns]
  (let [all (sort (map :ns (vals code)))]
    (when (and ns (not (some #{ns} all)))
      (throw (ex-info (str "No namespace " ns " on the project's classpath") {:type :not-found})))
    all))

(defn spaces-of
  "The namespaces of `tests`, by their names."
  {:examples {[[{:name "a.b/x"} {:name "c/y"} {:name "a.b/z"}]] ["a.b" "c"]}}
  [tests]
  (vec (distinct (map (comp namespace symbol :name) tests))))

(defn renamed
  "`text` with each of `names`, {old new}, put in place."
  {:examples {["(ns a.x.c (:require [a.y.d]))" {"a.x" "b" "a.y" "b"}] "(ns b.c (:require [b.d]))"}}
  [text names]
  (reduce-kv str/replace text names))

;; ---------------------------------------------------------------------------
;; What is no namespace

(defn- digest [^bytes content]
  (.encodeToString (Base64/getEncoder) (.digest (MessageDigest/getInstance "SHA-256") content)))

(defn base
  "What of graph `g` is no namespace, as a value: a process is of one."
  [g]
  (let [names (fn [u] (for [i (:items u), n (tree-seq :children :children i)
                            :let [{:keys [ns name]} (get-in g [:vars (:target-var n)])] :when name]
                        [(get-in g [:namespaces ns :name]) name]))]
    [(into {} (for [{:keys [path units ns]} (vals (:files g)) :when (not ns)]
                [path (mapv (fn [id] (let [u (get-in g [:units id])] [(:items u) (names u)])) units)]))
     (into {} (for [[path {:keys [content executable?]}] (:assets g)]
                [path [(boolean executable?) (digest content)]]))]))

(defn beside "The paths of what is no namespace, of `base`." [base] (into #{} (mapcat keys) base))

;; ---------------------------------------------------------------------------
;; The classpath

(defn deps-key
  "What the classpath of a project at `home` follows from: its deps.edn
  files, and bb.edn."
  [home base]
  [home (into {} (filter #(re-find #"(?:^|/)(?:deps|bb)\.edn$" (key %))) (first base))])

(defn runs-in
  "The directory whose deps.edn, or for babashka bb.edn, what is in `directory` runs
  by, `paths` being those there are: that one, or the nearest it is in; nil is the
  project's own."
  {:examples {[:clj ["deps.edn" "web/deps.edn"] "web"] "web", [:clj ["deps.edn"] "web/src"] nil, [:clj ["web/deps.edn"] "web/src/a"] "web"
              [:clj ["web/bb.edn"] "web"] nil, [:bb ["web/bb.edn"] "web"] "web", [:clj ["web/deps.edn"] nil] nil}}
  [platform paths directory]
  (let [there? (fn [dir] (some #(contains? (set paths) (str dir "/" %)) (cond-> ["deps.edn"] (= :bb platform) (conj "bb.edn"))))
        up (fn [dir] (when-let [i (str/last-index-of dir "/")] (subs dir 0 i)))]
    (first (filter there? (take-while some? (iterate up directory))))))

(defn evaluated-in
  "The directory whose deps.edn (`runs-in`) code in namespace `ns` of graph `g` is
  evaluated by on `platform`: that of the file it is in, as for its tests. Where
  files of several have the name, the project's own is before others. Without `ns`,
  or with none there is, it is nil, the project's own."
  [platform g ns]
  (let [files (vals (:files g))
        paths (map :path files)
        directory (fn [path] (when-let [i (str/last-index-of path "/")] (subs path 0 i)))]
    (->> files
         (filter #(and ns (= ns (get-in g [:namespaces (:ns %) :name])) (read-by? platform (:path %))))
         (map #(runs-in platform paths (directory (:path %))))
         (sort-by str)
         first)))

(defn within "The path of `file` in `directory` of the project, nil its own." {:examples {[nil "a"] "a", ["web" "a"] "web/a"}} [directory file]
  (if directory (str directory "/" file) file))

(defn no-deps
  "Why a project has no classpath on `platform`."
  {:examples {[:clj] "The project has no deps.edn to run its code by", [:bb] "The project has no deps.edn or bb.edn to run its code by"}}
  [platform]
  (str "The project has no deps.edn " (when (= :bb platform) "or bb.edn ") "to run its code by"))

(defn own-classpath?
  "Whether bb.edn `text`, nil when there is none, says what is on the classpath: one
  of tasks only leaves that to deps.edn."
  {:examples {[nil] false, ["{:tasks {a 1}}"] false, ["{:paths [\"src\"]}"] true, ["{:deps {a/b #x 1}}"] true}}
  [text]
  (let [config (some->> text (edn/read-string {:default tagged-literal}))]
    (boolean (or (:paths config) (:deps config)))))

(defn entries
  "The entries of classpath `text`."
  {:examples {["src:/a.jar\n"] ["src" "/a.jar"], [""] [], ["nil"] []}}
  [text]
  (let [text (str/trim text)]
    (if (contains? #{"" "nil"} text) [] (str/split text (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator))))))

(defn anywhere
  "Classpath `entries` with `places`, the names of the directory they were made
  in, taken out."
  [entries places]
  (let [places (sort-by (comp - count) (distinct places))]
    (mapv (fn [e] (reduce #(str/replace %1 %2 "<dir>") e places)) entries)))

(defn in-place "`entries` (`anywhere`) in directory `dir`." [entries dir] (mapv #(str/replace % "<dir>" dir) entries))

(defn remember "`m` with `v` at `k`, the last few." [m k v] (assoc (if (> (count m) 16) {} m) k v))

(defn roots
  "The `entries` of a classpath that are in directory `top`, as paths in it. Both
  are absolute and canonical."
  [top entries]
  (let [top (.toPath (io/file top))]
    (vec (for [e entries :let [p (.toPath (io/file e))] :when (and (.startsWith p top) (not= p top))]
           (str (.relativize top p))))))
