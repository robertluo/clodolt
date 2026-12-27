(ns robertluo.clodolt.runtime.loader
  "The process that runs a change's code (see `robertluo.clodolt.runtime.process`): it
  loads namespaces from what it is given, not from files, evaluates again what
  it is told to of those loaded, and evaluates code in one. Depends on Clojure only, so that it cannot clash with the project's
  dependencies; it runs under another name, so that CloDolt can be loaded too.

  `require` asks `load` for a namespace, and `load` is what is replaced here:
  so namespaces are loaded when and in the order Clojure would."
  (:require [clojure.edn :as edn]
            [clojure.string :as str])
  (:import (clojure.lang Compiler LineNumberingPushbackReader)
           (java.io ByteArrayInputStream InputStreamReader OutputStreamWriter PrintStream PushbackReader StringReader StringWriter)
           (java.util.concurrent ThreadPoolExecutor)))

(def ^:private state
  "The code by path (\"/a/util\"), {:ns :file :units}; for the request at hand,
  the namespaces loaded, in order, what of those failed, by path, and the
  units evaluated again; `:broken`, by namespace, what failed in one that was
  loaded before. By unit: the vars it defined, as symbols of its namespace,
  those of them that stood for something else before it, and the compiler
  settings after it."
  (atom {:code {} :loaded [] :failed {} :done [] :broken {} :needs {} :vars {} :shadows {} :settings {}}))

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

(def ^:private settings [#'*warn-on-reflection* #'*unchecked-math* #'*data-readers*])

(defn- metas
  "The metadata of the vars of namespace `ns`, by symbol: `def` always makes it anew."
  [ns]
  (persistent! (reduce (fn [m [sym x]] (if (and (var? x) (identical? ns (.ns ^clojure.lang.Var x))) (assoc! m sym (meta x)) m))
                       (transient {}) (ns-map ns))))

(defn- evaluate-unit [{:keys [file]} {:keys [id name kind text refused]}]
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

(defn- load-unit
  "Evaluates `unit`, noting the vars it defines."
  [code unit]
  (let [ns *ns*, names (ns-map ns), before (metas ns)]
    (evaluate-unit code unit)
    ;; its ns form is what makes the namespace the current one
    (let [vars (into #{} (keep (fn [[sym m]] (when-not (identical? m (before sym)) sym))) (metas *ns*))]
      (swap! state #(-> % (assoc-in [:vars (:id unit)] vars)
                        (update-in [:shadows (:id unit)] into
                                   (when (identical? ns *ns*) (filter (fn [sym] (and (names sym) (not (before sym)))) vars)))
                        (assoc-in [:settings (:id unit)] (mapv deref settings)))))))

(defn- unloaded
  "Forgets namespace `ns`: who requires it next loads it."
  [ns]
  (remove-ns (symbol ns))
  (dosync (commute @#'clojure.core/*loaded-libs* disj (symbol ns))))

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
      (unloaded ns)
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
;; Evaluating again

(defn- restart
  "Gives this process up, for `why`: a new one is to do it."
  [& why]
  (throw (ex-info (apply str why) {::restart true})))

(defn- traits
  "What of metadata `m`, a var's, is compiled into the code that uses it."
  [{:keys [arglists tag] :as m}]
  (let [hint #(some-> (:tag (meta %)) str)]
    [(select-keys m [:macro :const :dynamic :private :inline-arities]) (boolean (:inline m)) (some-> tag str)
     (filter #(some some? (flatten %)) (for [args (when (coll? arglists) arglists)] [(hint args) (map hint args)]))]))

(defn- borrowed
  "What symbols of namespace `ns` stand for besides its own: vars and classes of
  others."
  [ns]
  (let [own-class (str (munge (str (ns-name ns))) ".")]
    (into {} (remove (fn [[_ x]] (if (var? x)
                                   (identical? ns (.ns ^clojure.lang.Var x))
                                   (str/starts-with? (.getName ^Class x) own-class))))
          (ns-map ns))))

(defn- ns-again
  "Evaluates `unit`, that of the ns form of `ns`, in place of what it said."
  [ns code unit]
  (let [names (borrowed ns), aliases (ns-aliases ns), noted (into {} (filter (comp qualified-keyword? key)) (meta ns))]
    (run! #(ns-unmap ns %) (remove #(= (names %) (get clojure.lang.RT/DEFAULT_IMPORTS %)) (keys names)))
    (run! #(ns-unalias ns %) (keys aliases))
    ;; `ns` leaves what it says nothing of, a docstring that is no more
    (reset-meta! ns nil)
    (try (load-unit code unit)
         (catch Throwable t (restart "The ns form of " (ns-name ns) " fails: " (ex-message t))))
    ;; what others, as clojure.test, wrote on it
    (alter-meta! ns #(merge noted %))
    (let [now (borrowed ns), now-aliases (ns-aliases ns)]
      (doseq [[sym x] names :let [y (now sym)]]
        (when (if y (not= x y) (class? x)) (restart sym " is something else in " (ns-name ns))))
      (doseq [[sym x] aliases :let [y (now-aliases sym)]]
        (when (and y (not= x y)) (restart "The alias " sym " is of another namespace in " (ns-name ns)))))))

(defn- shadowed
  "A symbol that a unit of `units` later than one of `ids` gives another
  meaning, and that one mentions: read again, it would have that already."
  [units ids]
  (loop [[{:keys [id text]} & more] units, texts []]
    (when id
      (or (some (fn [sym] (when (some #(str/includes? % (name sym)) texts) sym)) (get-in @state [:shadows id]))
          (recur more (cond-> texts (ids id) (conj (str text))))))))

(defn- space-again
  "Evaluates units `ids` of namespace `ns-name` again, in place."
  [{:keys [units] :as code} ids]
  (let [ns (find-ns (symbol (:ns code)))
        before (metas ns), names (borrowed ns)
        had (into #{} (mapcat (:vars @state)) ids)
        defaults (mapv deref settings)]
    (when-let [sym (shadowed units ids)] (restart (:ns code) " defines its own " sym " after using another"))
    (reduce (fn [prior {:keys [id kind] :as unit}]
              (when (ids id)
                (with-bindings (into {#'*ns* ns} (map vector settings (get-in @state [:settings prior] defaults)))
                  (if (= :ns kind) (ns-again ns code unit) (load-unit code unit)))
                (swap! state update :done conj id))
              id)
            nil units)
    (let [after (metas ns), vars (into #{} (mapcat (:vars @state)) ids)]
      (doseq [sym vars]
        (when (and (names sym) (not (before sym))) (restart sym " was something else in " (:ns code)))
        (when (and (before sym) (or (:const (after sym)) (not= (traits (before sym)) (traits (after sym)))))
          (restart "What uses " (:ns code) "/" sym " is compiled otherwise now")))
      (doseq [sym had :when (and (after sym) (or (not (vars sym)) (:declared (after sym))) (not (:declared (before sym))))]
        (restart (:ns code) "/" sym " is not defined where it was")))))

(defn- needed
  "Namespace `ns` and what of the project it needs."
  [ns]
  (loop [seen #{ns} todo [ns]]
    (if-let [n (peek todo)]
      (let [more (remove seen (get-in @state [:needs n]))]
        (recur (into seen more) (into (pop todo) more)))
      seen)))

(defn- broken-in [ns] (keep (:broken @state) (sort (needed ns))))

(defn- again
  "Brings what is loaded to `:code`: forgets namespaces `gone` and vars
  `dropped`, and evaluates the units of `again`, [[ns ids]] in order. What does
  not go is `:broken`, and what needs that is not reached."
  [{:keys [again dropped gone]}]
  (let [by-ns (into {} (map (juxt :ns identity)) (vals (:code @state)))
        ids (into #{} (mapcat second) again)
        core (ns-publics 'clojure.core)]
    (swap! state assoc :broken {})
    (run! unloaded gone)
    (doseq [[ns nm] dropped :let [sym (symbol nm)]]
      (when (or (core sym) (some (fn [{:keys [id]}] (and (not (ids id)) (contains? (get-in @state [:vars id]) sym))) (:units (by-ns ns))))
        (restart ns "/" nm " is not defined where it was"))
      (ns-unmap (symbol ns) sym))
    (doseq [[ns ids] again :when (empty? (broken-in ns))]
      (try (space-again (by-ns ns) (set ids))
           (catch Throwable t
             (when (::restart (ex-data t)) (throw t))
             (swap! state assoc-in [:broken ns] t))))))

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
                (try (some-> (first (broken-in n)) throw)
                     (require (symbol n))
                     nil
                     (catch Throwable t
                       (if-let [f (known-failure t)]
                         (assoc (dissoc (ex-data f) ::failure) :message (ex-message f))
                         (assoc (thrown t) :name n)))))
              nses))))

(defn- contents [x]
  (cond (instance? clojure.lang.IAtom x) [@x #(reset! x %)]
        (instance? clojure.lang.Volatile x) [@x #(vreset! x %)]))

(defn- keeping-state
  "Calls `f`, then puts back what the vars of the project hold, and the atoms
  they hold: the next evaluation is to find what loading left."
  [f]
  (let [saved (doall (for [{:keys [ns]} (vals (:code @state)), :let [n (find-ns (symbol ns))] :when n
                           ^clojure.lang.Var v (vals (ns-interns n)) :when (.hasRoot v)
                           :let [root (.getRawRoot v), [held put] (contents root)]]
                       [v root held put]))]
    (try (f)
         (finally
           (doseq [[^clojure.lang.Var v root held put] saved]
             (when-not (identical? root (.getRawRoot v)) (.bindRoot v root))
             (when (and put (not (identical? held (first (contents root))))) (put held)))))))

(defn- evaluate [ns code]
  (binding [*ns* (find-ns (symbol ns))]
    (let [forms (read-all code)
          failed (load-all (named-namespaces forms))]
      (if (seq failed)
        {:failed failed}
        (if-let [d (some definition-in forms)]
          {:refused (str "Nothing is defined here (" d "): write it to the graph, where eval finds it")}
          {:value (keeping-state #(printed (reduce (fn [_ f] (eval f)) nil forms)))})))))

(defn- threads
  "The threads that keep a process from ending, those of agents and futures aside."
  []
  (into #{} (filter (fn [^Thread t] (and (.isAlive t) (not (.isDaemon t)) (not (str/starts-with? (.getName t) "clojure-agent-")))))
        (.keySet (Thread/getAllStackTraces))))

(defn- busy?
  "Whether something that was started still runs, besides threads `before`."
  [before]
  (loop [n 10]
    (let [on? (or (some (complement before) (threads))
                  (some #(pos? (.getActiveCount ^ThreadPoolExecutor %)) [clojure.lang.Agent/pooledExecutor clojure.lang.Agent/soloExecutor]))]
      (cond (not on?) false
            (zero? n) true
            :else (do (Thread/sleep 10) (recur (dec n)))))))

(defn- answer
  "Does one request: brings the code to `code`, by path, nil where there is none
  any more, evaluates `again` (see there), loads namespaces `nses`, and evaluates
  `text`, when there is one, in namespace `ns`: {:value :out :loaded :done :busy},
  with :failed (definitions that do not load), :refused or :thrown in place of
  :value; or {:restart why}."
  [{:keys [code needs nses ns text] :as request}]
  (swap! state #(-> % (assoc :loaded [] :failed {} :done [] :needs needs)
                    (update :code (fn [c] (into {} (filter val) (merge c code))))))
  (let [out (StringWriter.), before (threads)
        r (binding [*out* out *err* out]
            (try
              (again request)
              (let [failed (load-all nses)]
                (cond (seq failed) {:failed failed}
                      text (try (evaluate ns text)
                                (catch Throwable t {:thrown (thrown t)}))
                      :else {}))
              (catch Throwable t
                (if (::restart (ex-data t)) {:restart (ex-message t)} (throw t)))))]
    (assoc r :out (cut (str out) 20000) :loaded (:loaded @state) :done (:done @state) :busy (busy? before))))

(defn -main
  "Answers requests, EDN from standard input, on standard output, until there
  are no more. What the project's code prints there goes to standard error."
  []
  (let [in (PushbackReader. (InputStreamReader. System/in "UTF-8"))
        ^PrintStream real System/out
        out (OutputStreamWriter. real "UTF-8")
        log (OutputStreamWriter. System/err)]
    (System/setOut System/err)
    (System/setIn (ByteArrayInputStream. (byte-array 0)))
    (alter-var-root #'*out* (constantly log))
    (alter-var-root #'*in* (constantly (LineNumberingPushbackReader. (StringReader. ""))))
    (alter-var-root #'load from-graph)
    (binding [*out* log, *in* *in*]
      (set! *in* (LineNumberingPushbackReader. (StringReader. "")))
      (loop []
        (let [request (edn/read {:eof nil} in)]
          (when request
            (let [a (try (answer request) (catch Throwable t {:thrown (thrown t) :busy true}))]
              (.write out ^String (binding [*print-namespace-maps* false] (pr-str a)))
              (.write out "\n")
              (.flush out)
              (recur))))))
    (System/exit 0)))
