(ns robertluo.clodolt.runtime.loader
  "The process that runs a change's code (see `robertluo.clodolt.runtime.process`): it
  loads namespaces from what it is given, not from files, evaluates again what
  it is told to of those loaded, and evaluates code in one. Depends on Clojure only, so that it cannot clash with the project's
  dependencies; it runs under another name, so that CloDolt can be loaded too. What it goes by is
  `loader.rules`'.

  `require` asks `load` for a namespace, and `load` is what is replaced here:
  so namespaces are loaded when and in the order Clojure would."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :as test]
            [robertluo.clodolt.runtime.loader.rules :as rules]
            [robertluo.clodolt.runtime.loader.tell :as tell])
  (:import (clojure.lang Compiler LineNumberingPushbackReader)
           (java.io ByteArrayInputStream InputStreamReader OutputStreamWriter PrintStream PushbackReader StringReader StringWriter)
           (java.lang ProcessHandle)
           (java.util.concurrent ThreadPoolExecutor)
           (java.util.function Consumer)))

(def ^:private state
  "The code by path (\"/a/util\"), {:ns :file :units}; for the request at hand,
  the namespaces loaded, in order, what of those failed, by path, and the
  units evaluated again; `:broken`, by namespace, what failed in one that was
  loaded before. By unit: the vars it defined, as symbols of its namespace,
  those of them that stood for something else before it, and the compiler
  settings after it."
  (atom {:code {} :loaded [] :failed {} :done [] :broken {} :needs {} :vars {} :shadows {} :settings {}}))

(def ^:dynamic ^:private *loading* [])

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

(defn- evaluate-unit [{:keys [file]} {:keys [name text refused] :as unit}]
  (when refused (throw (rules/failure refused (select-keys unit [:id :name :kind]))))
  (try
    ;; its name stands for the source file in stack traces
    (with-bindings {Compiler/SOURCE name, Compiler/SOURCE_PATH file}
      (each-form text eval))
    (catch Throwable t (throw (rules/unit-failure unit t)))))

(defn- load-unit
  "Evaluates `unit`, noting the vars it defines."
  [code {:keys [id] :as unit}]
  (let [ns *ns*, names (ns-map ns), before (metas ns)]
    (evaluate-unit code unit)
    ;; its ns form is what makes the namespace the current one
    (swap! state rules/noted id (rules/defined before (metas *ns*)) names (when (identical? ns *ns*) before) (mapv deref settings))))

(defn- unloaded
  "Forgets namespace `ns`: who requires it next loads it."
  [ns]
  (remove-ns (symbol ns))
  (dosync (commute @#'clojure.core/*loaded-libs* disj (symbol ns))))

(defn- load-namespace [path {:keys [ns units] :as code}]
  (when-let [t (get-in @state [:failed path])] (throw t))
  (some-> (rules/circle *loading* ns) throw)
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

(defn- from-graph
  "`load`, asking the graph first."
  [load-file]
  (fn [& paths]
    (doseq [path paths :let [full (rules/absolute (ns-name *ns*) path)]]
      (if-let [code (get-in @state [:code full])]
        (load-namespace full code)
        (load-file path)))))

;; ---------------------------------------------------------------------------
;; Evaluating again

(defn- unless "Gives this process up when there is a reason `why`." [why] (some-> why rules/restart throw))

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
    (run! #(ns-unmap ns %) (rules/to-unmap names clojure.lang.RT/DEFAULT_IMPORTS))
    (run! #(ns-unalias ns %) (keys aliases))
    ;; `ns` leaves what it says nothing of, a docstring that is no more
    (reset-meta! ns nil)
    (try (load-unit code unit)
         (catch Throwable t (unless (str "The ns form of " (ns-name ns) " fails: " (ex-message t)))))
    ;; what others, as clojure.test, wrote on it
    (alter-meta! ns #(merge noted %))
    (unless (rules/renamed (ns-name ns) names (borrowed ns) aliases (ns-aliases ns)))))

(defn- space-again
  "Evaluates units `ids` of namespace `ns-name` again, in place."
  [{:keys [units] :as code} ids]
  (let [ns (find-ns (symbol (:ns code)))
        before (metas ns), names (borrowed ns)
        vars-of (fn [] (into #{} (mapcat (:vars @state)) ids))
        had (vars-of)
        defaults (mapv deref settings)]
    (unless (when-let [sym (rules/shadowed (:shadows @state) units ids)] (str (:ns code) " defines its own " sym " after using another")))
    (doseq [[prior {:keys [id kind] :as unit}] (map vector (cons nil (map :id units)) units) :when (ids id)]
      (with-bindings (into {#'*ns* ns} (map vector settings (get-in @state [:settings prior] defaults)))
        (if (= :ns kind) (ns-again ns code unit) (load-unit code unit)))
      (swap! state update :done conj id))
    (unless (rules/otherwise (:ns code) {:before before :after (metas ns) :names names :had had :vars (vars-of)}))))

(defn- again
  "Brings what is loaded to `:code`: forgets namespaces `gone` and vars
  `dropped`, and evaluates the units of `again`, [[ns ids]] in order. What does
  not go is `:broken`, and what needs that is not reached."
  [{:keys [again dropped gone]}]
  (let [code (:code @state)
        ids (into #{} (mapcat second) again)
        core? (partial contains? (ns-publics 'clojure.core))]
    (run! unloaded gone)
    (doseq [[ns nm] dropped]
      (unless (rules/kept-elsewhere core? (:vars @state) (:units (rules/space-of code ns)) ids ns nm))
      (ns-unmap (symbol ns) (symbol nm)))
    (doseq [[ns ids] again :when (not (rules/broken-in @state ns))]
      (try (space-again (rules/space-of code ns) (set ids))
           (catch Throwable t
             (when (rules/restart? t) (throw t))
             (swap! state assoc-in [:broken ns] t))))))

;; ---------------------------------------------------------------------------
;; Code to evaluate

(defn- read-all [text]
  (let [forms (volatile! [])]
    (each-form text #(vswap! forms conj %))
    @forms))

(defn- load-all
  "Requires `nses`. Answers what failed, by definition, once each."
  [nses]
  (vec (distinct
        (keep (fn [n]
                (try (some-> (rules/broken-in @state n) throw)
                     (require (symbol n))
                     nil
                     (catch Throwable t (rules/failed (:code @state) n t))))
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

(defn- var-of [sym] (let [v (try (resolve sym) (catch Throwable _ nil))] (when (var? v) (symbol v))))
(defn- expanded [form] (try (macroexpand-1 form) (catch Throwable _ form)))

(defn- told-of
  "What is told of `value`: it, printed, or what `pattern`, [form], takes of it."
  [value [form :as pattern]]
  (if (seq pattern)
    ;; loaded only here: evaluating does without
    ((requiring-resolve 'robertluo.clodolt.runtime.loader.pull/pulled) form {:resolve resolve :eval-fn eval} value)
    {:value (tell/printed value)}))

(defn- evaluate [ns code pattern]
  (binding [*ns* (find-ns (symbol ns))]
    (let [forms (read-all code)
          pattern (rules/one-pattern (some-> pattern read-all))
          failed (load-all (rules/named-namespaces (:code @state) (concat forms pattern)))]
      (if (seq failed)
        {:failed failed}
        (if-let [d (some (partial rules/definition-in var-of expanded) (concat forms pattern))]
          (rules/refused d)
          (keeping-state #(told-of (reduce (fn [_ f] (eval f)) nil forms) pattern)))))))

;; ---------------------------------------------------------------------------
;; Tests

(defn- reported
  "What clojure.test reports of the test `v`, its fixtures around it."
  [v]
  (let [events (atom [])]
    (binding [test/report #(swap! events conj (assoc % :about test/*testing-contexts*))
              test/*report-counters* nil]
      ;; what the test itself throws, clojure.test reports
      (try (test/test-vars [v]) (catch Throwable t (swap! events conj (tell/by-fixture t)))))
    @events))

(defn- run-test
  "What test `name` comes to: a `deftest`, or the `examples?` of what it names."
  [{:keys [name examples?]}]
  (let [code (:code @state), out (StringWriter.), v (find-var (symbol name))
        run (cond (nil? v) (constantly {:passed? false :absent true})
                  ;; loaded only here: evaluating does without
                  examples? #((requiring-resolve 'robertluo.clodolt.runtime.loader.examples/result)
                              (if (:macro (meta v)) (partial @v nil nil) @v) (partial rules/thrown code) (:examples (meta v)))
                  :else #(tell/told (partial rules/thrown code) :line (reported v)))
        r (binding [*out* out, *err* out, test/*test-out* out] (keeping-state run))]
    (cond-> r (seq (str out)) (assoc :out (tell/cut (str out) 20000)))))

(defn- run-tests
  "What `tests`, [{:name :examples?}], come to, in order: {:results :failed}. One
  of a namespace that does not load has `:failed`, one not over after `limit` ms
  is `:late`, and the last."
  [tests limit]
  (let [space (comp namespace symbol :name)
        failed (into {} (for [n (distinct (map space tests)), f (load-all [n])] [n f]))]
    {:failed (vec (distinct (vals failed)))
     :results (rules/up-to-late #(if-let [f (failed (space %))]
                                   {:passed? false :failed f}
                                   (deref (future (run-test %)) limit {:passed? false :late limit}))
                                tests)}))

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
  `:value` what `pattern` takes of it, when there is one, or :unmatched;
  with :failed (definitions that do not load), :refused or :thrown in place of
  :value; or {:restart why}. With `tests` it runs those (`run-tests`)."
  [{:keys [nses ns text pattern tests limit] :as request}]
  (swap! state rules/asked request)
  (let [out (StringWriter.), before (threads)
        r (binding [*out* out, *err* out, test/*test-out* out]
            (try
              (again request)
              (let [failed (load-all nses)]
                (cond (seq failed) {:failed failed}
                      tests (run-tests tests limit)
                      text (try (evaluate ns text pattern)
                                (catch Throwable t {:thrown (rules/thrown (:code @state) t)}))
                      :else {}))
              (catch Throwable t
                (if (rules/restart? t) {:restart (ex-message t)} (throw t)))))]
    (assoc r :out (tell/cut (str out) 20000) :loaded (:loaded @state) :done (:done @state) :busy (busy? before))))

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
    ;; it took the real one when clojure.test was loaded, before this
    (alter-var-root #'test/*test-out* (constantly log))
    (alter-var-root #'*in* (constantly (LineNumberingPushbackReader. (StringReader. ""))))
    (alter-var-root #'load from-graph)
    ;; it ends with the server, even one that was killed while code runs here
    (.ifPresent (.parent (ProcessHandle/current))
                (reify Consumer (accept [_ server] (.thenRun (.onExit ^ProcessHandle server) #(.halt (Runtime/getRuntime) 1)))))
    (binding [*out* log, *in* *in*]
      (set! *in* (LineNumberingPushbackReader. (StringReader. "")))
      (loop []
        (let [request (edn/read {:eof nil} in)]
          (when request
            (let [a (try (answer request) (catch Throwable t {:thrown (rules/thrown (:code @state) t) :busy true}))]
              (.write out ^String (binding [*print-namespace-maps* false] (pr-str a)))
              (.write out "\n")
              (.flush out)
              (recur))))))
    (System/exit 0)))
