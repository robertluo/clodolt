(ns robertluo.clodolt.runtime.loader.node-tests
  "Runs one test of a project in Node, for `loader/node.js`: compiled with the
  project's code, by its ClojureScript, under another name."
  (:require [cljs.test :as test]
            [goog.object :as gobj]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [robertluo.clodolt.runtime.loader.tell :as tell]))

(defn- space "The object that has what namespace `n` defines, nil for none." [n] (js/goog.getObjectByName (munge (str n))))

(defn- contents [x]
  (cond (instance? Atom x) [@x #(reset! x %)]
        (instance? Volatile x) [@x #(vreset! x %)]))

(defn- state
  "What namespaces `ours` define, and the atoms among that hold."
  [ours]
  (doall (for [o (keep space ours), k (js-keys o) :let [root (gobj/get o k), [held put] (contents root)]] [o k root held put])))

(defn- put-back! "The next test is to find what loading left." [saved]
  (doseq [[o k root held put] saved]
    (when-not (identical? root (gobj/get o k)) (gobj/set o k root))
    (when (and put (not (identical? held (first (contents root))))) (put held))))

(defn- reported
  "A promise of what cljs.test reports of the test that var `v` is, its fixtures around
  it; of what fails with the `:frames` it was reported through, by `frames`."
  [v frames]
  (js/Promise.
   (fn [resolve _]
     (let [events (atom []), n (:ns (meta v))
           fixtures (fn [k] (some-> (space n) (gobj/get (str "cljs_test_" k "_fixtures"))))]
       (set! test/report (fn [m]
                           (swap! events conj (cond-> (assoc m :about (:testing-contexts (test/get-current-env)))
                                                (= :fail (:type m)) (assoc :frames (js->clj (frames (.-stack (js/Error.)))))))))
       (test/set-env! (cond-> (test/empty-env)
                        (fixtures "once") (assoc-in [:once-fixtures n] (fixtures "once"))
                        (fixtures "each") (assoc-in [:each-fixtures n] (fixtures "each"))))
       (try (test/run-block (concat (test/test-vars-block [v]) [(fn [] (resolve @events) nil)]))
            (catch :default t (resolve (conj @events (tell/by-fixture t)))))))))

(defn run
  "A promise of what a test comes to, EDN: `it` is its var, or [function examples] when
  it is `examples?`. `told` and `frames` tell of what was thrown and of a stack, `out`
  answers what was printed."
  [ours it examples? told frames out]
  (let [saved (state ours)
        told #(into {} (filter (comp some? val)) (js->clj (told %) :keywordize-keys true))]
    (-> (if examples?
          (js/Promise.resolve (examples/result (first it) told (second it)))
          (.then (reported it frames) #(tell/told told :frames %)))
        (.then (fn [r]
                 (put-back! saved)
                 (let [printed (out)]
                   (pr-str (cond-> r (seq printed) (assoc :out (tell/cut printed 20000))))))))))
