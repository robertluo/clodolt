(ns robertluo.clodolt.clojure.twins
  "Namespaces of one name. A name is one namespace's on a classpath, and a project may
  have several: each program of a monorepo its own `build` or `user`, or Clojure's
  a/b.clj, of macros, beside ClojureScript's a/b.cljs. They are told apart by the files
  they are in; which of them code means follows from where it is and what reads it.
  Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure.requires :as requires]))

(defn- reads?
  "Whether `platform`, :clj or :cljs, loads a namespace from the file at `path`."
  [platform path]
  (boolean (some #(str/ends-with? path %) (if (= :cljs platform) [".cljs" ".cljc"] [".clj" ".cljc"]))))

(defn- apart
  "How many directories are between the files at `a` and `b`."
  {:examples {["a/x.clj" "a/y.clj"] 0, ["p/src/x.clj" "p/build.clj"] 1, ["p/src/x.clj" "q/build.clj"] 3, ["build.clj" "p/build.clj"] 1}}
  [a b]
  (let [dirs #(butlast (str/split % #"/"))
        shared (count (take-while true? (map = (dirs a) (dirs b))))]
    (- (+ (count (dirs a)) (count (dirs b))) (* 2 shared))))

(defn ordered
  "`spaces`, {:path} of one name, as code in the file at `from` that `platform` reads
  means them, the likeliest first: of those `platform` loads, its own, then the
  nearest. Without a platform it is the one the file is for, Clojure's of both."
  {:examples {[nil "q/src/a.clj" [{:path "p/build.clj"} {:path "q/build.clj"}]] [{:path "q/build.clj"} {:path "p/build.clj"}]
              [:clj "a/m.cljs" [{:path "a/m.clj"} {:path "a/m.cljs"}]] [{:path "a/m.clj"} {:path "a/m.cljs"}]
              [nil "a/m.cljs" [{:path "a/m.clj"} {:path "a/m.cljs"}]] [{:path "a/m.cljs"} {:path "a/m.clj"}]
              [nil "p/a.clj" [{:path nil}]] [{:path nil}]}}
  [platform from spaces]
  (if (next spaces)
    (let [from (or from "")
          platform (or platform (if (str/ends-with? from ".cljs") :cljs :clj))]
      (vec (sort-by (fn [{:keys [path]}] [(not (reads? platform (or path ""))) (not= from path) (apart from (or path "")) (str path)]) spaces)))
    (vec spaces)))

(defn homes
  "Where each namespace of graph `g` that has a file is: {id path}. Of several files,
  as `in-ns` makes them, the first by path."
  [g]
  (reduce (fn [m {:keys [ns path]}] (if ns (update m ns #(if (and % (neg? (compare % path))) % path)) m)) {} (vals (:files g))))

(defn by-name
  "The namespaces of graph `g`: {name [{:id :path}]}."
  [g]
  (let [homes (homes g)]
    (reduce (fn [m {:keys [id name]}] (update m name (fnil conj []) {:id id :path (homes id)})) {} (vals (:namespaces g)))))

(defn matching
  "{id-in-b id-in-a} of the namespaces that graphs `a` and `b` both have: of one name
  and in one file, or else the only one of its name left in each."
  [a b]
  (let [as (by-name a)]
    (into {} (for [[nm bs] (by-name b)
                   :let [as (as nm)
                         at (into {} (map (juxt :path :id)) as)
                         same (into {} (keep (fn [{:keys [id path]}] (when-let [o (at path)] [id o]))) bs)
                         left-a (remove (comp (set (vals same)) :id) as), left-b (remove (comp same :id) bs)]
                   pair (cond-> same
                          (and (= 1 (count left-a)) (= 1 (count left-b))) (assoc (:id (first left-b)) (:id (first left-a))))]
               pair))))

(defn alias-of
  "The alias that code requiring `items` in graph `g` has for namespace `target`, as
  `(find items target)` tells: it may be that of another of its name, as the alias of
  a/b.cljs is that of its macros."
  ([g items target] (alias-of requires/alias-of g items target))
  ([find g items target]
   (or (find items target)
       (let [nm #(get-in g [:namespaces % :name])]
         (some #(when (and (not= target %) (= (nm target) (nm %))) (find items %))
               (distinct (keep (comp :target :edge) items)))))))

(defn paired
  "Those that are namespace `id` of graph `g` on another platform: of its name, in the
  file beside its own that differs in how it ends."
  [g id]
  (let [homes (homes g)
        stem #(some-> % (str/replace #"\.[^./]+$" ""))
        nm (get-in g [:namespaces id :name])]
    (when-let [at (stem (homes id))]
      (sort-by homes (for [[other n] (:namespaces g) :when (and (not= id other) (= nm (:name n)) (= at (stem (homes other))))] other)))))
