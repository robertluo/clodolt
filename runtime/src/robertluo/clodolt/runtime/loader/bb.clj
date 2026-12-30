(ns robertluo.clodolt.runtime.loader.bb
  "The process that runs a change's code in babashka (see
  `robertluo.clodolt.runtime.babashka`): it loads namespaces from the files there
  are, as babashka does, evaluates code in one, and ends. Depends on what babashka
  has built in, and runs under another name. What it goes by is `loader.rules`'."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :as test]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [robertluo.clodolt.runtime.loader.pull :as pull]
            [robertluo.clodolt.runtime.loader.rules :as rules]
            [robertluo.clodolt.runtime.loader.tell :as tell]
            [sci.core :as sci])
  (:import (java.io PushbackReader StringReader StringWriter)))

(defn- told
  "What there is to tell of `t`, frames as [file line top?], `top?` of what is in
  no function."
  [t]
  (let [cause (last (take-while some? (iterate ex-cause t)))
        data (ex-data cause)
        frames (sci/stacktrace t)]
    (cond-> {:message (or (ex-message cause) (str (class cause))) :type (.getName (class cause))
             :frames (into [] (comp (filter :file) (map (juxt (comp str :file) :line (comp nil? :name)))) frames)}
      (and (seq data) (not= :sci/error (:type data))) (assoc :data (tell/printed data)))))

(defn- tried "`(f)`, or {:thrown}." [f]
  (try (f) (catch ^:sci/error Throwable t {:thrown (told t)})))

(defn- load-all
  "Requires `nses`. Answers those that failed. What is `there`, which counts as
  loaded from the start, is loaded all the same: `user`, which a project may have too."
  [there nses]
  (into [] (keep (fn [n] (some-> (:thrown (tried #(do (apply require (symbol n) (when (there n) [:reload])) nil))) (assoc :ns n)))) nses))

(defn- read-all [text]
  (let [r (PushbackReader. (StringReader. text)), end (Object.)]
    ;; as it reads files: `read` alone knows of no :bb
    (into [] (take-while #(not (identical? end %))) (repeatedly #(read {:read-cond :allow :features #{:bb :clj} :eof end} r)))))

(defn- var-of [sym] (let [v (try (resolve sym) (catch Throwable _ nil))] (when (var? v) (symbol v))))
(defn- expanded [form] (try (macroexpand-1 form) (catch Throwable _ form)))

(defn- told-of
  "What is told of `value`: it, or what `pattern`, [form], takes of it, no longer than `most`."
  [value [form :as pattern] most]
  (if (seq pattern)
    (pull/pulled form {:resolve resolve :eval-fn eval} most value)
    (tell/answered value most)))

(defn- evaluate [there ns text pattern most ours]
  (binding [*ns* (find-ns (symbol ns))]
    (let [forms (read-all text)
          pattern (rules/one-pattern (some-> pattern read-all))
          failed (load-all there (rules/named-namespaces ours (concat forms pattern)))]
      (if (seq failed)
        {:failed failed}
        (if-let [d (some (partial rules/definition-in var-of expanded) (concat forms pattern))]
          (rules/refused d)
          (told-of (reduce (fn [_ f] (eval f)) nil forms) pattern most))))))

;; ---------------------------------------------------------------------------
;; Tests

(defn- contents [x]
  (cond (instance? clojure.lang.IAtom x) [@x #(reset! x %)]
        (instance? clojure.lang.Volatile x) [@x #(vreset! x %)]))

(defn- keeping-state
  "Calls `f`, then puts back what the vars of namespaces `ours` hold, and the atoms they
  hold: the next test is to find what loading left."
  [ours f]
  (let [saved (doall (for [n ours, :let [n (find-ns (symbol n))] :when n, v (vals (ns-interns n)) :when (bound? v)
                           :let [root @v, [held put] (contents root)]]
                       [v root held put]))]
    (try (f)
         (finally
           (doseq [[v root held put] saved]
             (when-not (identical? root @v) (alter-var-root v (constantly root)))
             (when (and put (not (identical? held (first (contents root))))) (put held)))))))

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
  "What test `name` comes to: a `deftest`, or the `examples?` of what it names. A
  `:line` is [[file line]], for who asks to tell."
  [ours {:keys [name examples?]}]
  (let [out (StringWriter.), v (find-var (symbol name))
        run (cond (nil? v) (constantly {:passed? false :absent true})
                  examples? #(examples/result
                              (if (:macro (meta v)) (partial @v nil nil) @v) told (:examples (meta v)))
                  :else #(tell/told told (comp vector (juxt :file :line)) (reported v)))
        r (binding [*out* out, *err* out, test/*test-out* out] (keeping-state ours run))]
    (cond-> r (seq (str out)) (assoc :out (tell/cut (str out) 20000)))))

(defn- run-tests
  "What `tests`, [{:name :examples?}], come to, in order: one of a namespace that does
  not load has `:failed`, one not over after `limit` ms is `:late`, and the last."
  [there ours tests limit]
  (let [space (comp namespace symbol :name)
        failed (into {} (map (juxt :ns identity)) (load-all there (distinct (map space tests))))]
    (rules/up-to-late #(if-let [f (failed (space %))]
                         {:passed? false :failed f}
                         (deref (future (run-test ours %)) limit {:passed? false :late limit}))
                      tests)))

(defn- answer
  "Loads namespaces `nses`, and evaluates `text`, when there is one, in `ns`, `pattern`
  saying what to tell of its value, or runs
  `tests`; `ours` are the namespaces of the project."
  [{:keys [nses ns text pattern most ours tests limit]}]
  (let [out (StringWriter.), there (into #{} (map str) (loaded-libs))
        r (binding [*out* out, *err* out, test/*test-out* out]
            (let [failed (load-all there nses)]
              (cond (seq failed) {:failed failed}
                    tests {:results (run-tests there ours tests limit)}
                    text (tried #(evaluate there ns text pattern most (into {} (map (fn [n] [n {:ns n}])) ours)))
                    :else {})))]
    (assoc (tell/with-out r (str out) most)
           :loaded (into [] (comp (map str) (filter (set ours)) (remove #(and (there %) (not (some #{%} nses))))) (sort (loaded-libs))))))

(defn -main
  "Answers the request in file `from`, EDN, in file `to`."
  [from to]
  (spit (io/file to) (binding [*print-namespace-maps* false] (pr-str (answer (edn/read-string (slurp from))))))
  (System/exit 0))
