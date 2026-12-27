(ns robertluo.clodolt.runtime
  "The code of a graph, running (docs/ai.md, section 10). It is loaded into a
  JVM of its own from the graph: no source file is written. Evaluating is a
  function of the graph and the code evaluated; what is defined is defined in
  the graph and nowhere else.

  What is no namespace is written to a directory, for `io/resource` and the
  classpath: assets, EDN files (deps.edn among them, resolved as for a run of
  the tests), data_readers.clj. A namespace's own source is no resource there.

  This runs the project's code: callers opt in."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.test-run :as test-run]
            [robertluo.clodolt.view :as view])
  (:import (java.io File)
           (java.util.concurrent TimeUnit)))

(def default-timeout-ms 120000)

;; ---------------------------------------------------------------------------
;; The code

(defn- unit-name [g {:keys [var ns file]}]
  (let [ns-name #(get-in g [:namespaces % :name])
        v (get-in g [:vars var])]
    (cond v (str (ns-name (:ns v)) "/" (:name v))
          ns (ns-name ns)
          :else (str (ns-name (get-in g [:files file :ns])) " (top level)"))))

(defn- unit-code [g conflicted uid]
  (let [u (get-in g [:units uid])
        nm (unit-name g u)]
    (cond-> {:id uid :name nm :kind (:kind u)}
      (conflicted uid) (assoc :refused "It is in conflict: resolve that first")
      (not (conflicted uid)) (assoc :text (view/unit-source g u)))))

(defn code
  "The namespaces of graph `g` found under `roots` (directories, as paths in
  the project), as `load` asks for them: {\"/a/util\" {:ns :file :units}}. Of
  a .clj and a .cljc file for one, the .clj, as Clojure does."
  [g roots]
  (let [conflicted (into #{} (keep :unit) (vals (:conflicts g)))
        roots (sort-by (comp - count) roots)]
    (->> (for [{:keys [path ns units]} (sort-by :path #(compare %2 %1) (vals (:files g)))
               :when (and ns (re-find #"\.cljc?$" path))
               :let [root (some #(when (str/starts-with? path (str % "/")) %) roots)]
               :when root]
           [(subs path (inc (count root))) ns units])
         ;; laying code out is what takes long
         (pmap (fn [[file ns units]]
                 [(str "/" (str/replace file #"\.cljc?$" ""))
                  {:ns (get-in g [:namespaces ns :name]) :file file
                   :units (mapv (partial unit-code g conflicted) units)}]))
         (into {}))))

;; ---------------------------------------------------------------------------
;; The process

(defn- without-namespaces [g]
  (update g :files #(into {} (remove (comp :ns val)) %)))

(def ^:private loader-ns "The loader's name in the process: not one a project has." "clodolt-loader.main")

(defn- write-loader! [^File dir]
  (let [f (io/file dir "clodolt_loader/main.clj")]
    (io/make-parents f)
    (spit f (str/replace-first (slurp (io/resource "robertluo/clodolt/loader.clj")) "robertluo.clodolt.loader" loader-ns))))

(defn- roots
  "The entries of `classpath` that are of the project, in `dir`, as paths in it."
  [^File dir classpath]
  (let [top (.toPath (.getCanonicalFile dir))]
    (for [e classpath
          :let [f (io/file e)
                p (.toPath (.getCanonicalFile (if (.isAbsolute f) f (io/file dir e))))]
          :when (and (.startsWith p top) (not= p top))]
      (str (.relativize top p)))))

(defn- run-loader [^File dir classpath input timeout-ms]
  (let [work (test-run/temp-dir "clodolt-loader-")
        [in out log] (map #(io/file work %) ["in.edn" "out.edn" "log"])]
    (try
      (write-loader! work)
      (spit in (binding [*print-length* nil *print-level* nil *print-namespace-maps* false] (pr-str input)))
      (let [p (-> (ProcessBuilder. ^java.util.List
                                   [(str (io/file (System/getProperty "java.home") "bin" "java"))
                                    "-cp" (str/join File/pathSeparator (cons (str work) classpath))
                                    "clojure.main" "-m" loader-ns (str in) (str out)])
                  (.directory dir)
                  (.redirectErrorStream true)
                  (.redirectOutput ^File log)
                  (.start))]
        (try
          (cond
            (not (.waitFor p timeout-ms TimeUnit/MILLISECONDS))
            {:thrown {:message (str "Stopped after " timeout-ms " ms") :type "timeout" :at []}}
            (.exists ^File out) (edn/read-string {:default tagged-literal} (slurp out))
            :else (throw (ex-info (str "The process ended without an answer: " (str/trim (slurp log)))
                                  {:type :runtime :exit (.exitValue p)})))
          (finally (.destroyForcibly p))))
      (finally (test-run/delete-tree! work)))))

(defn evaluate
  "Loads the code of graph `g` and evaluates `code` in namespace `ns`. Without
  `code` it is loaded only: `ns`, or all there is. `home` is the project's
  directory, where a relative :local/root its deps.edn names may be. Answers
  {:value :out :loaded}, :value printed; in its place

    :failed   [{:name :id :kind :line :message :type}], definitions that do
              not load
    :refused  why `code` is not evaluated: it would define something
    :thrown   {:message :type :data :at [{:name :id :line}]}, `:at` the
              definitions it was thrown through"
  [g home {:keys [ns code timeout-ms] :or {timeout-ms default-timeout-ms}}]
  (when (and code (not ns)) (throw (ex-info "Code is evaluated in a namespace: give :ns" {:type :invalid-mutation})))
  (let [dir (test-run/write-run-dir! (without-namespaces g) home)]
    (try
      (let [classpath (or (project/classpath dir)
                          (throw (ex-info "The project has no deps.edn to run its code by" {:type :not-found})))
            sources (robertluo.clodolt.runtime/code g (roots dir classpath))
            all (sort (map :ns (vals sources)))]
        (when (and ns (not (some #{ns} all)))
          (throw (ex-info (str "No namespace " ns " on the project's classpath") {:type :not-found})))
        (run-loader dir classpath {:code sources :nses (if ns [ns] all) :ns ns :text code} timeout-ms))
      (finally (test-run/delete-tree! dir)))))
