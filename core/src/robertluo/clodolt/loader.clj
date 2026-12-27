(ns robertluo.clodolt.loader
  "The process that runs a change's code (see `robertluo.clodolt.runtime`): it
  loads namespaces from what it is given, not from files, and evaluates code
  in one. Depends on Clojure only, so that it cannot clash with the project's
  dependencies; it runs under another name, so that CloDolt can be loaded too.

  `require` asks `load` for a namespace, and `load` is what is replaced here:
  so namespaces are loaded when and in the order Clojure would."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import (clojure.lang Compiler LineNumberingPushbackReader)
           (java.io StringReader StringWriter)))

(def ^:private state
  "The code by path (\"/a/util\"), {:ns :file :units}; what was loaded, in
  order; and what failed, by path."
  (atom {:code {} :loaded [] :failed {}}))

(def ^:dynamic ^:private *loading* [])

(defn- failure [message data] (throw (ex-info message (assoc data ::failure true))))

(defn- root-cause [^Throwable t] (if-let [c (.getCause t)] (recur c) t))

(defn- known-failure
  "The failure of a definition in the causes of `t`, the innermost: a
  namespace fails when one it requires does."
  [t]
  (last (filter (comp ::failure ex-data) (take-while some? (iterate ex-cause t)))))

(defn- each-form
  "Calls `f` with each form of `text`, the next one read after it is done."
  [text f]
  (let [r (LineNumberingPushbackReader. (StringReader. text)), end (Object.)]
    (loop []
      (let [x (read {:read-cond :allow :eof end} r)]
        (when-not (identical? end x)
          (f x)
          (recur))))))

(defn- load-unit [{:keys [file]} {:keys [id name kind text refused]}]
  (when refused (failure refused {:id id :name name :kind kind}))
  (try
    ;; its name stands for the source file in stack traces
    (with-bindings {Compiler/SOURCE name, Compiler/SOURCE_PATH file}
      (each-form text eval))
    (catch Throwable t
      (throw (or (known-failure t)
                 (let [data (some #(when (:clojure.error/line (ex-data %)) (ex-data %)) (take-while some? (iterate ex-cause t)))
                       cause (root-cause t)]
                   (ex-info (or (ex-message cause) (str (class cause)))
                            (cond-> {::failure true :id id :name name :kind kind :type (.getName (class cause))}
                              (:clojure.error/line data) (assoc :line (:clojure.error/line data)))
                            t)))))))

(defn- load-namespace [path {:keys [ns units] :as code}]
  (when-let [t (get-in @state [:failed path])] (throw t))
  (when (some #{ns} *loading*)
    (failure (str "Namespaces depend on each other in a circle: "
                  (str/join " -> " (conj (vec (drop-while (complement #{ns}) *loading*)) ns)))
             {:name ns :kind :ns}))
  (try
    ;; bound once for a namespace, as `load` does for a file: what its forms set lasts to its end
    (binding [*loading* (conj *loading* ns)
              *ns* *ns*
              *warn-on-reflection* *warn-on-reflection*
              *unchecked-math* *unchecked-math*
              *data-readers* *data-readers*]
      (run! (partial load-unit code) units))
    (swap! state update :loaded conj ns)
    (catch Throwable t
      (swap! state assoc-in [:failed path] t)
      ;; its ns form marked it loaded: who requires it next is to fail as this did
      (dosync (commute @#'clojure.core/*loaded-libs* disj (symbol ns)))
      (throw t))))

(defn- absolute [path]
  (if (str/starts-with? path "/")
    path
    (let [here (str "/" (-> (str (ns-name *ns*)) (str/replace "-" "_") (str/replace "." "/")))]
      (str (subs here 0 (str/last-index-of here "/")) "/" path))))

(defn- from-graph
  "`load`, asking the graph first."
  [load-file]
  (fn [& paths]
    (doseq [path paths]
      (if-let [code (get-in @state [:code (absolute path)])]
        (load-namespace (absolute path) code)
        (load-file path)))))

;; ---------------------------------------------------------------------------
;; Code to evaluate

(def ^:private not-here
  "What changes what is defined, past `def`."
  '#{ns in-ns intern alter-var-root ns-unmap ns-unalias remove-ns defmethod remove-method remove-all-methods
     prefer-method extend extend-type extend-protocol load-file load-string load-reader})

(defn- definition-in
  "The head of what in `form`, macros expanded, would define something."
  [form]
  (cond
    (seq? form)
    (let [h (first form)
          v (when (symbol? h) (try (resolve h) (catch Throwable _ nil)))
          nm (when (var? v) (symbol v))]
      (cond
        (= 'quote h) nil
        (contains? '#{def deftype*} h) h
        (and nm (= "clojure.core" (namespace nm)) (not-here (symbol (name nm)))) (symbol (name nm))
        :else (let [x (try (macroexpand-1 form) (catch Throwable _ form))]
                (if (identical? x form)
                  (some definition-in form)
                  (when-let [d (definition-in x)]
                    ;; `defn`, as it was written, not the `def` it becomes
                    (if (= 'def d) (if nm (symbol (name nm)) h) d))))))
    (coll? form) (some definition-in form)))

(defn- read-all [text]
  (let [forms (volatile! [])]
    (each-form text #(vswap! forms conj %))
    @forms))

(defn- named-namespaces
  "The namespaces of the project that the symbols of `forms` name in full."
  [forms]
  (let [ours (into #{} (map :ns) (vals (:code @state)))]
    (distinct (filter ours (keep #(when (symbol? %) (namespace %)) (mapcat #(tree-seq coll? seq %) forms))))))

(defn- cut [s n] (if (> (count s) n) (str (subs s 0 n) "…") s))

(defn- printed [x]
  (binding [*print-length* 200 *print-level* 20 *print-namespace-maps* false] (cut (pr-str x) 20000)))

(defn- where
  "The frames of `t` that are definitions of the project, innermost first."
  [^Throwable t]
  (let [ids (into {} (for [{:keys [units]} (vals (:code @state)), u units] [(:name u) (:id u)]))]
    ;; a function has a frame or two of its own for each call: the first says where
    (->> (for [^StackTraceElement e (.getStackTrace t)
               :let [id (ids (.getFileName e))] :when id]
           {:name (.getFileName e) :id id :line (.getLineNumber e)})
         (partition-by :id) (map first) (take 20) vec)))

(defn- thrown [t]
  (let [cause (root-cause t)
        data (dissoc (or (ex-data cause) {}) ::failure)]
    (cond-> {:message (or (ex-message cause) (str (class cause))) :type (.getName (class cause)) :at (where cause)}
      (seq data) (assoc :data (printed data)))))

(defn- load-all
  "Requires `nses`. Answers what failed, by definition, once each."
  [nses]
  (vec (distinct
        (keep (fn [n]
                (try (require (symbol n)) nil
                     (catch Throwable t
                       (if-let [f (known-failure t)]
                         (assoc (dissoc (ex-data f) ::failure) :message (ex-message f))
                         (assoc (thrown t) :name n)))))
              nses))))

(defn- evaluate [ns code]
  (binding [*ns* (find-ns (symbol ns))]
    (let [forms (read-all code)
          failed (load-all (named-namespaces forms))]
      (if (seq failed)
        {:failed failed}
        (if-let [d (some definition-in forms)]
          {:refused (str "Nothing is defined here (" d "): write it to the graph, where eval finds it")}
          {:value (printed (reduce (fn [_ f] (eval f)) nil forms))})))))

(defn run
  "Loads namespaces `nses` of `code`, and evaluates `text`, when there is one,
  in namespace `ns`: {:value :out :loaded}, with :failed (definitions that do
  not load), :refused or :thrown in place of :value."
  [{:keys [code nses ns text]}]
  (swap! state assoc :code code)
  (alter-var-root #'load from-graph)
  (let [out (StringWriter.)
        answer (binding [*out* out *err* out]
                 (let [failed (load-all nses)]
                   (cond (seq failed) {:failed failed}
                         text (try (evaluate ns text)
                                   (catch Throwable t {:thrown (thrown t)}))
                         :else {})))]
    (assoc answer :out (cut (str out) 20000) :loaded (:loaded @state))))

(defn -main [in out]
  (let [answer (try (run (edn/read-string (slurp in)))
                    (catch Throwable t {:thrown (thrown t)}))]
    (spit out (binding [*print-namespace-maps* false] (pr-str answer)))
    (System/exit 0)))
