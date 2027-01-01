(ns robertluo.clodolt.reach-traced-test
  "That tests run nothing `robertluo.clodolt.reach` does not say they reach: this
  project's own are run with every function of core, and of the clojure component
  it is built on, telling when it is called.
  A result kept for code that is not all of what ran would be wrong unseen."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :as test :refer [deftest is]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.reach :as reach]))

(def ^:private traced
  '[robertluo.clodolt.affected-test robertluo.clodolt.api.edits-test robertluo.clodolt.api.reads-test robertluo.clodolt.api.views-test
    robertluo.clodolt.changes-test robertluo.clodolt.checkout-test robertluo.clodolt.exchange-test robertluo.clodolt.findings-test
    robertluo.clodolt.layout-test robertluo.clodolt.merge-test robertluo.clodolt.move-test robertluo.clodolt.roles-test
    robertluo.clodolt.rules-test robertluo.clodolt.things-test robertluo.clodolt.writes-test])

(defn- project []
  (graph/build (for [dir ["src" "test" "../clojure/src" "../clojure/samples"], f (file-seq (io/file dir)) :when (re-find #"\.cljc?$" (str f))] {:path (str f) :text (slurp f)})))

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

(deftest nothing-runs-that-is-not-reached
  (run! require traced)
  (let [reaches (into {} (map (juxt :name :reaches)) (reach/tests (project)))
        tests (for [n traced, [s v] (ns-publics n) :when (:test (meta v))] [(str n "/" s) v])
        ;; a record's constructor is its record
        of (fn [nm] (str/replace nm #"/(map)?->" "/"))
        ran (calls (functions) tests)]
    (is (= {} (into {} (for [[t called] ran :let [more (set/difference (into #{} (map of) called) (into #{} (map of) (reaches t)))] :when (seq more)] [t more]))))
    (is (< 1000 (reduce + (map count (vals ran)))) "they did run")))
