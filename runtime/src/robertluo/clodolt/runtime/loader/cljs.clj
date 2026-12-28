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
    (swap! warned conj (rules/warning type (ana/error-message type extra) (str (-> env :ns :name)) (str ana/*cljs-file*) (:line env)))))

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

(defn- emitted
  "`text`, in namespace `ns`, as {:js}, a form each; or {:refused}."
  [opts ns text]
  (binding [ana/*cljs-ns* ns, ana/*cljs-file* nil]
    (let [env (space ns)
          ;; by the name reader conditionals are allowed
          forms (doall (api/forms-seq (StringReader. text) "eval.cljc"))]
      (if-let [d (some (partial rules/definition-in (partial var-of env) (partial expanded env)) forms)]
        (rules/refused d)
        {:js (mapv #(compiler/emit-str (ana/analyze env % nil opts)) forms)}))))

(defn- write-out!
  "What Node loads the `sources` by, in directory `out`."
  [opts out sources]
  (doseq [[from to] {"cljs/bootstrap_nodejs.js" "goog/bootstrap/nodejs.js" "goog/base.js" "goog/base.js" "goog/deps.js" "goog/deps.js"}
          :let [f (io/file out to)]]
    (io/make-parents f)
    (spit f (slurp (io/resource from))))
  (spit (io/file out "clodolt_deps.js") (closure/deps-file opts sources)))

(defn- answer
  "Compiles namespaces `nses`, and `text`, when there is one, in `ns`, to directory
  `out`: {:compiled nses :js}, or {:failed}, {:refused} or {:thrown}. `ours` are the
  namespaces of the project."
  [{:keys [nses ns text ours out]}]
  (let [opts (closure/add-implicit-options {:output-dir out :optimizations :none :target :nodejs :source-map true
                                            ;; of libraries only: those in jars
                                            :cache-analysis true :aot-cache true})
        nses (distinct (concat nses (when text (rules/mentioned ours text))))]
    (env/with-compiler-env (env/default-compiler-env opts)
      (binding [ana/*cljs-warning-handlers* [warn]]
        (let [done (mapv (partial compiled opts) nses)
              failed (into (into [] (keep :failed) done) (rules/unresolved ours @warned))]
          (reset! warned [])
          (if (seq failed)
            {:failed failed}
            (let [r (if text (try (emitted opts (symbol ns) text) (catch Throwable t {:thrown (told t)})) {:js []})]
              (write-out! opts out (distinct (mapcat :sources done)))
              (or (some-> (first (rules/unresolved [ns] @warned)) (dissoc :ns) (->> (hash-map :thrown)))
                  (assoc r :compiled (mapv (comp str munge) nses))))))))))

(defn -main
  "Answers the request in file `from`, EDN, in file `to`."
  [from to]
  (let [a (answer (edn/read-string (slurp from)))]
    (spit (io/file to) (binding [*print-namespace-maps* false *print-length* nil *print-level* nil] (pr-str a)))
    (System/exit 0)))
