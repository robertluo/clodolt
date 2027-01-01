(ns robertluo.clodolt.clojure.expansion
  "Runs `robertluo.clodolt.clojure.expander` in an ephemeral JVM on a project's
  classpath and answers what the expansion says about each symbol, by file and
  source position. See docs/data-model.md, Macro expansion.

  The expander's source is copied to a temporary directory put first on the
  child's classpath; the child loads the project's namespaces, so this runs
  the project's code: callers opt in."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.clojure.syntax :as syntax])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent TimeUnit)))

;; ---------------------------------------------------------------------------
;; Syntax nodes -> specs the expander reads as forms

(declare spec)

(defn- specs [nodes] (mapv spec (remove #(= :comment (:tag %)) nodes)))

(defn- one [node] (spec (first (syntax/code-children node))))

(defn spec
  "The spec of a parsed syntax node: what the expander needs to rebuild it as
  a form, each symbol with its position."
  [node]
  (let [tag (:tag node)
        kids (:children node)]
    (case tag
      :symbol {:t :sym :text (:value node) :pos (syntax/position node)}
      (:list :vector :set :map :fn) {:t tag :items (specs kids)}
      (:quote :syntax-quote :unquote :unquote-splicing :var :deref) {:t tag :item (one node)}
      (:meta :meta*) (let [[m target] (syntax/code-children node)]
                       {:t :meta :meta (spec m) :item (spec target)})
      :namespaced-map (let [[q m] (syntax/code-children node)]
                        {:t :ns-map :qualifier (:value q) :item (spec m)})
      :reader-macro (let [[h body] (syntax/code-children node)]
                      (if (and (= :symbol (:tag h)) (#{"?" "?@"} (:value h)) (= :list (:tag body)))
                        {:t :cond :splice? (= "?@" (:value h)) :items (specs (:children body))}
                        {:t :read :text (syntax/node->str node)}))
      (:comment :uneval) {:t :drop}
      {:t :read :text (syntax/node->str node)})))

;; ---------------------------------------------------------------------------
;; The ephemeral JVM

(defn- temp-dir [prefix]
  (Files/createTempDirectory prefix (make-array FileAttribute 0)))

(defn- expander-dir
  "A directory holding the expander's source, for the child's classpath."
  ^File []
  (let [dir (.toFile (temp-dir "clodolt-expander"))
        f (io/file dir "robertluo/clodolt/clojure/expander.clj")]
    (io/make-parents f)
    (spit f (slurp (io/resource "robertluo/clodolt/clojure/expander.clj")))
    dir))

(defn- java-bin []
  (str (io/file (System/getProperty "java.home") "bin" "java")))

(def default-timeout-minutes 10)

(defn run-expander
  "Runs the expander over `files` ([{:path :ns :forms [{:pos :spec}]}]) in a
  new JVM with `classpath` (entries relative to `root`). Answers its results."
  [root classpath files {:keys [timeout-minutes] :or {timeout-minutes default-timeout-minutes}}]
  (let [work (.toFile (temp-dir "clodolt-expansion"))
        in (io/file work "in.edn")
        out (io/file work "out.edn")
        log (io/file work "stderr.log")
        cp (str/join File/pathSeparator (cons (str (expander-dir)) classpath))
        _ (spit in (binding [*print-length* nil *print-level* nil] (pr-str files)))
        proc (-> (ProcessBuilder. ^java.util.List [(java-bin) "-cp" cp "clojure.main" "-m" "robertluo.clodolt.clojure.expander"
                                                   (str in) (str out)])
                 (.directory (io/file root))
                 (.redirectOutput (java.lang.ProcessBuilder$Redirect/to log))
                 (.redirectError (java.lang.ProcessBuilder$Redirect/appendTo log))
                 (.start))]
    (when-not (.waitFor proc timeout-minutes TimeUnit/MINUTES)
      (.destroyForcibly proc)
      (throw (ex-info "Macro expansion timed out" {:minutes timeout-minutes :log (str log)})))
    (when-not (and (zero? (.exitValue proc)) (.exists out))
      (throw (ex-info "Macro expansion failed" {:exit (.exitValue proc) :log (str log)
                                                 :tail (let [s (slurp log)] (subs s (max 0 (- (count s) 2000))))})))
    (edn/read-string (slurp out))))

;; ---------------------------------------------------------------------------
;; Results

(defn- file-input
  "What the expander needs of a source file: its namespace and the specs of
  its top-level forms, the ns form left out (it is resolved statically)."
  [{:keys [path text]} ns]
  {:path path
   :ns ns
   :forms (vec (for [node (syntax/parse text)
                     :when (not (#{:comment :uneval} (:tag node)))
                     :when (not (and (= :list (:tag node))
                                     (= "ns" (:value (first (syntax/code-children node))))))]
                 {:pos (syntax/position node) :spec (spec node)}))})

(defn expand
  "Expands the Clojure sources of the project at `root` (`sources`
  [{:path :text}] and their namespaces `nses`, {path ns-name}) on `classpath`.
  Answers {path {:roles {pos #{role}} :macros {form-pos #{\"ns/name\"}}
  :vars {\"ns/name\" {:macro? bool}} :errors [..]}}."
  ([root classpath sources nses] (expand root classpath sources nses {}))
  ([root classpath sources nses opts]
   (let [files (vec (for [{:keys [path] :as src} sources
                          :let [ns (get nses path)]
                          :when (and ns (re-find #"\.(clj|cljc)$" path))]
                      (file-input src ns)))]
     (if (empty? files)
       {}
       (into {}
             (for [{:keys [path forms vars error]} (run-expander root classpath files opts)]
               [path {:roles (apply merge-with into {} (keep :found forms))
                      :macros (into {} (for [{:keys [pos macros]} forms :when (seq macros)] [pos macros]))
                      :vars (or vars {})
                      :errors (vec (concat (when error [error]) (keep :error forms)))}]))))))
