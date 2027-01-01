(ns robertluo.clodolt.clojure.analysis
  "Static analysis by clj-kondo, used as a library under CloDolt's own rules.

  clj-kondo always runs with an empty configuration directory: a project's
  hooks and `lint-as` entries are a tool's convention, not Clojure's semantics,
  and must not decide what a symbol means. Results are indexed by source
  position [row col], the key shared with the syntax tree."
  (:require [clj-kondo.core :as kondo])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^{:private true :impure false} empty-config-dir
  (delay (str (Files/createTempDirectory "clodolt-kondo" (make-array FileAttribute 0)))))

(def known-macros
  "Macros of libraries of Clojure's own that define what is to be known, by the
  one each is like."
  '{clojure.test.check.clojure-test/defspec clojure.test/deftest})

(def ^:private kondo-config
  {:skip-lint true
   :lint-as known-macros
   :analysis {:locals true :java-class-usages true}})

(defn- ^{:impure false} run
  "What clj-kondo says, which for the same text is the same."
  [opts]
  (kondo/run! (merge {:cache false :config-dir @empty-config-dir :config kondo-config} opts)))

(defn- at [row col] (when (and row col) [row col]))

(defn- usages-by-position
  "{position {platform usage}}, the first at each: a cljc file is analyzed once for
  each platform, one of `lang` says none."
  [lang usages]
  (reduce (fn [m u] (if-let [p (at (:name-row u) (:name-col u))] (update-in m [p (or (:lang u) lang)] #(or % u)) m)) {} usages))

(defn- defs-by-position
  "All definitions at each name position, one per var (a cljc file is analyzed
  once per platform)."
  [var-definitions]
  (let [name-at #(at (:name-row %) (:name-col %))
        distinct-vars (fn [ds] (vec (vals (into {} (map (juxt (juxt :ns :name) identity)) (reverse ds)))))]
    (->> (filter name-at var-definitions)
         (group-by name-at)
         (into {} (map (fn [[p ds]] [p (distinct-vars ds)]))))))

(defn index
  "Indexes clj-kondo's analysis by position:
    :defs    position of a defined name -> var definitions there (a record's
             name defines the record and its constructors)
    :usages  position of a symbol -> platform -> var usage (resolved to a namespace)
    :locals  positions of local bindings and their uses
    :classes positions of Java class usages"
  [lang {:keys [var-definitions var-usages locals local-usages java-class-usages]}]
  {:defs (defs-by-position var-definitions)
   :usages (usages-by-position lang (filter #(symbol? (:to %)) var-usages))
   :locals (into (set (keep #(at (:row %) (:col %)) locals))
                 (keep #(at (:name-row %) (:name-col %)) local-usages))
   :classes (set (keep #(at (:name-row %) (:name-col %)) java-class-usages))})

(defn analyze
  "Analyzes source `text` as `lang` (:clj, :cljs or :cljc), indexed."
  [text lang]
  (index lang (:analysis (with-in-str text (run {:lint ["-"] :lang lang})))))

(defn analyze-also
  "`index` of a cljc file, with what is in `texts` where it has nothing: that file as
  other platforms than the two read it."
  [index' texts]
  (reduce (fn [found text]
            (let [more (index :clj (:analysis (with-in-str text (run {:lint ["-"] :lang :cljc :config (assoc kondo-config :cljc {:features [:clj]})}))))]
              (merge-with into more found)))
          index' texts))

(defn external-vars
  "Vars defined in `paths` (jars or directories), as
  {\"ns/name\" {:macro? bool}}: what is known about code outside the project. One that
  is a macro in one version of a library is taken for one."
  [paths]
  (->> (run {:lint (vec paths)
             :config (assoc kondo-config :analysis {:var-definitions {:shallow true}})})
       :analysis :var-definitions
       (reduce (fn [m {:keys [ns name macro]}] (update m (str ns "/" name) #(or (when (:macro? %) %) {:macro? (boolean macro)}))) {})))

(defn ^{:impure false} runtime-vars
  "Public vars of the namespaces `ns-syms`, loaded in this process, in the shape
  of `external-vars`."
  [ns-syms]
  (into {}
        (for [n ns-syms
              :let [_ (require n)]
              [s v] (ns-publics n)]
          [(str n "/" s) {:macro? (boolean (:macro (meta v)))}])))
