(ns robertluo.clodolt.runtime.loader.cljs
  "The process that compiles a change's ClojureScript (see
  `robertluo.clodolt.runtime.clojurescript`), and the code to evaluate in it, to what
  `loader/node.js` then runs. Depends on the ClojureScript of the project only, and
  runs under another name. What it goes by is `loader.rules`'."
  (:require [cljs.analyzer :as ana]
            [cljs.analyzer.api :as api]
            [cljs.closure :as closure]
            [cljs.compiler :as compiler]
            [cljs.env :as env]
            [cljs.repl :as repl]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [robertluo.clodolt.runtime.loader.rules :as rules])
  (:import (java.io File StringReader)))

(def ^:private warned "What the compiler warned of: [{:ns :message :type :frames}]." (atom []))

(defn- warn [type env extra]
  (when (type ana/*cljs-warnings*)
    (swap! warned conj (rules/warning type (ana/error-message type extra) (str (-> env :ns :name)) (str ana/*cljs-file*) (:line env) (:locals env)))))

(defn- told "What there is to tell of `t`, thrown compiling." [t]
  (rules/not-compiled (map (fn [x] {:message (ex-message x) :type (.getName (class x)) :data (update-vals (or (ex-data x) {}) #(if (instance? File %) (str %) %))})
                           (take-while some? (iterate ex-cause t)))))

(defn- compiled
  "Compiles namespace `n` and what it needs: {:sources}, or {:failed}."
  [opts n]
  (try {:sources (mapv #(closure/source-on-disk opts %) (closure/compile-inputs [(repl/ns->input (symbol n) opts)] opts))}
       (catch Throwable t {:failed (assoc (told t) :ns n)})))

(defn- space "The analysis environment in namespace `ns`." [ns]
  (assoc (ana/empty-env) :ns (ana/get-namespace ns) :context :expr))

(defn- var-of
  "What a symbol names as `rules/definition-in` has it: of ClojureScript's core as
  of Clojure's."
  [env sym]
  (rules/as-core (if (ana/specials sym) sym (some-> (try (ana/get-expander sym env) (catch Throwable _ nil)) symbol))))

(defn- expanded [env form] (try (ana/macroexpand-1 env form) (catch Throwable _ form)))

(defn- js-of "`form`, in environment `env`, an expression." [opts env form] (compiler/emit-str (ana/analyze env form nil opts)))

(defn- known?
  "Whether `sym`, in environment `env`, names what there is when it runs."
  [env sym]
  (when-let [full (when-not (ana/specials sym) (:name (ana/resolve-var env sym)))]
    (when-let [d (get-in @env/*compiler* [::ana/namespaces (some-> (namespace full) symbol) :defs (symbol (name full))])]
      (not (:macro d)))))

(defn- emitted
  "`text`, in namespace `ns`, as {:js}, a form each, and `pattern`, when there is one,
  as `:pull`, a function of the value; or {:refused}."
  [opts ns text pattern]
  (binding [ana/*cljs-ns* ns, ana/*cljs-file* nil]
    (let [env (space ns)
          ;; by the name reader conditionals are allowed
          read-all (fn [text] (doall (api/forms-seq (StringReader. text) "eval.cljc")))
          forms (read-all text)
          [form :as pattern] (rules/one-pattern (some-> pattern read-all))]
      (if-let [d (some (partial rules/definition-in (partial var-of env) (partial expanded env)) (concat forms pattern))]
        (rules/refused d)
        (cond-> {:js (mapv (partial js-of opts env) forms)}
          (seq pattern) (assoc :pull (js-of opts env (rules/pulling (partial known? env) form))))))))

(defn- write-out!
  "What Node loads the `sources` by, in directory `out`."
  [opts out sources]
  (doseq [[from to] {"cljs/bootstrap_nodejs.js" "goog/bootstrap/nodejs.js" "goog/base.js" "goog/base.js" "goog/deps.js" "goog/deps.js"}
          :let [f (io/file out to)]]
    (io/make-parents f)
    (spit f (slurp (io/resource from))))
  (spit (io/file out "clodolt_deps.js") (closure/deps-file opts sources)))

;; ---------------------------------------------------------------------------
;; Tests

(def ^:private runner "What runs them in Node." 'robertluo.clodolt.runtime.loader.node-tests)

(defn- test-of
  "Test `name` compiled, of a namespace that was: {:js}, its var, or [function examples]
  when it is `examples?`; or {:result} when there is no running it."
  [opts {:keys [name examples?]}]
  (let [sym (symbol name), n (symbol (namespace sym))
        {:keys [file macro] {:keys [examples]} :meta :as d} (get-in @env/*compiler* [::ana/namespaces n :defs (symbol (clojure.core/name sym))])
        f (if macro (list 'cljs.core/partial sym nil nil) sym)]
    (reset! warned [])
    (if-not d
      {:result {:passed? false :absent true}}
      (binding [ana/*cljs-ns* n, ana/*cljs-file* file]
        (let [r (try {:js (js-of opts (space n) (if examples? [f examples] (list 'var sym)))}
                     (catch Throwable t {:failed (assoc (told t) :ns (str n))}))]
          (if-let [failed (or (:failed r) (first (rules/unresolved [(str n)] @warned)))]
            {:result {:passed? false :failed failed}}
            r))))))

(defn- tests-compiled
  "Compiles `tests` to directory `out`: {:plan}, each with the namespaces of `ours` it
  `:needs`, by the names they have there and as they are to be loaded; or {:thrown},
  when what runs them does not compile. What fails is told with the tests that need it."
  [opts {:keys [tests ours out]}]
  (let [{:keys [sources failed]} (compiled opts (str runner))
        by-space (into {} (map (juxt identity (partial compiled opts))) (distinct (map (comp namespace symbol :name) tests)))
        provided (into {} (map (juxt (comp str munge) identity)) ours)
        needs (update-vals by-space (fn [r] (into [] (comp (mapcat :provides) (map (comp str munge)) (filter provided) (distinct)) (:sources r))))
        unresolved (rules/unresolved ours @warned)
        failure (fn [n] (or (:failed (by-space n)) (rules/first-of (map provided (needs n)) unresolved)))]
    (if failed
      {:thrown (dissoc failed :ns)}
      (let [plan (mapv (fn [{:keys [name] :as t}]
                         (let [n (namespace (symbol name))]
                           (merge t {:needs (needs n)} (if-let [f (failure n)] {:result {:passed? false :failed f}} (test-of opts t)))))
                       tests)]
        (write-out! opts out (distinct (concat sources (mapcat :sources (vals by-space)))))
        {:plan plan}))))

(defn- helpers
  "The names of what tells of a value in Node, when `text` is evaluated."
  [text pattern]
  (cond-> [] text (conj "robertluo.clodolt.runtime.loader.tell") pattern (conj "robertluo.clodolt.runtime.loader.pull")))

(defn- answer
  "Compiles namespaces `nses`, and `text`, when there is one, in `ns`, to directory
  `out`: {:compiled nses :js :pull}, or {:failed}, {:refused} or {:thrown}. `ours` are the
  namespaces of the project. With `tests` it compiles those (`tests-compiled`)."
  [{:keys [nses ns text pattern ours out tests] :as request}]
  (let [opts (closure/add-implicit-options {:output-dir out :optimizations :none :target :nodejs :source-map true
                                            ;; of libraries only: those in jars
                                            :cache-analysis true :aot-cache true})
        nses (distinct (concat nses (when text (rules/mentioned ours (str text " " pattern)))))]
    (env/with-compiler-env (env/default-compiler-env opts)
      (binding [ana/*cljs-warning-handlers* [warn]]
        (if tests
          (tests-compiled opts request)
          (let [done (mapv (partial compiled opts) nses)
                failed (into (into [] (keep :failed) done) (rules/unresolved ours @warned))]
            (reset! warned [])
            (if (seq failed)
              {:failed failed}
              (let [r (if text (try (emitted opts (symbol ns) text pattern) (catch Throwable t {:thrown (told t)})) {:js []})]
                (write-out! opts out (distinct (mapcat :sources (concat done (map (partial compiled opts) (helpers text pattern))))))
                (or (some-> (first (rules/unresolved [ns] @warned)) (dissoc :ns) (->> (hash-map :thrown)))
                    (assoc r :compiled (mapv (comp str munge) nses)))))))))))

(defn -main
  "Answers the request in file `from`, EDN, in file `to`."
  [from to]
  (let [a (answer (edn/read-string (slurp from)))]
    (spit (io/file to) (binding [*print-namespace-maps* false *print-length* nil *print-level* nil] (pr-str a)))
    (System/exit 0)))
