(ns robertluo.clodolt.clojure.traced
  "Whether tests run anything that `reach` does not say they reach: they are run
  with every function telling when it is called."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :as test]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.reach :as reach]))

(defn- project [dirs]
  (graph/build (for [dir dirs, f (file-seq (io/file dir)) :when (re-find #"\.cljc?$" (str f))] {:path (str f) :text (slurp f)})))

(defn- functions
  "The vars holding functions of the project's namespaces, by name; not tests."
  []
  (into {} (for [n (all-ns) :when (str/starts-with? (str n) "robertluo.clodolt"), [s v] (ns-interns n)
                 :when (and (bound? v) (fn? @v) (not (:macro (meta v))) (not (:test (meta v))))]
             [(str n "/" s) v])))

(defn- calls
  "The names of `functions` called while each of `tests`, by name, runs."
  [functions tests]
  (let [called (atom #{})
        were (update-vals functions deref)]
    (try
      (doseq [[nm v] functions] (alter-var-root v (fn [f] (with-meta (fn [& args] (swap! called conj nm) (apply f args)) (meta f)))))
      (into {} (for [[nm v] tests]
                 [nm (do (reset! called #{})
                         (binding [test/*test-out* (java.io.StringWriter.), test/*report-counters* (ref test/*initial-report-counters*)] (test/test-vars [v]))
                         @called)]))
      (finally (doseq [[nm v] functions] (alter-var-root v (constantly (were nm))))))))

(defn traced
  "Runs the tests of `namespaces`, their code being in `dirs`: {:untold {test
  names} :calls n}, `:untold` being what ran and was not said to be reached."
  [dirs namespaces]
  (run! require namespaces)
  (let [reaches (into {} (map (juxt :name :reaches)) (reach/tests (project dirs)))
        tests (for [n namespaces, [s v] (ns-publics n) :when (:test (meta v))] [(str n "/" s) v])
        ;; a record's constructor is its record
        of (fn [nm] (str/replace nm #"/(map)?->" "/"))
        ran (calls (functions) tests)]
    {:untold (into {} (for [[t called] ran :let [more (set/difference (into #{} (map of) called) (into #{} (map of) (reaches t)))] :when (seq more)] [t more]))
     :calls (reduce + (map count (vals ran)))}))
