(ns robertluo.clodolt.clojure.sync-meaning-test
  "Code that reads as it did, and means something else for what is around it: it
  refers to what it means now."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.view :as view]))

(defn- synced [g files] (:graph (sync/reconcile g (graphs/graph files))))

(defn- uses
  "The names of what `nm` of namespace `ns` uses in graph `g`, of the project or not."
  [g ns nm]
  (let [full (fn [v] (let [{:keys [ns name]} (get-in g [:vars v])] (str (get-in g [:namespaces ns :name]) "/" name)))
        id (graphs/var-id g ns nm)]
    (set (for [n (mapcat #(tree-seq :children :children %) (:items (get-in g [:units (get-in g [:vars id :unit])])))
               :when (= :reference (:role n)), v (graph/named n)
               :let [nm (full v)] :when (not (re-find #"^clojure\.core/" nm))]
           nm))))

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(deftest a-namespace-cut-in-two-with-a-helper-in-each
  (let [refuse "(defn refuse [m] (throw (ex-info m {})))\n"
        code (fn [nm & forms] (str "(ns " nm ")\n" (apply str (map #(str "\n" %) forms))))
        put "(defn put [x] (when-not x (refuse \"put\")))\n", cut "(defn cut [x] (when-not x (refuse \"cut\")))\n"
        g (graphs/graph {"a/edit.clj" (code "a.edit" refuse put cut)
                         "a/use.clj" "(ns a.use\n  (:require [a.edit :as e]))\n\n(defn f [] (e/refuse 1))\n"})
        files {"a/edit.clj" (code "a.edit" refuse cut) "b/edit.clj" (code "b.edit" "(defn refuse [m] (throw (ex-info m {:b 1})))\n" put)
               "a/use.clj" "(ns a.use\n  (:require [b.edit :as e]))\n\n(defn f [] (e/refuse 1))\n"}
        after (synced g files)]
    (is (= #{"b.edit/refuse"} (uses after "b.edit" "put")) "what moved uses the one beside it")
    (is (= #{"b.edit/refuse"} (uses after "a.use" "f")) "an alias for another namespace is that")
    (is (= #{"a.edit/refuse"} (uses after "a.edit" "cut")) "what stayed, the one it did")
    (is (= (texts (graphs/graph files)) (texts after)) "and it is printed as it was written")
    (is (= (graph/canonical (graphs/graph files)) (graph/canonical after)))
    (is (= after (synced after files)) "once is enough")))

(deftest an-alias-for-a-library-now
  (let [core (fn [lib] (str "(ns a.core\n  (:require [" lib " :as u]))\n\n(defn f [x] (u/trim x))\n\n(defn k [] ::u/k)\n"))
        util "(ns a.util)\n\n(defn trim [x] x)\n"
        of-util (graphs/graph {"a/util.clj" util "a/core.clj" (core "a.util")})
        of-lib (graphs/graph {"a/util.clj" util "a/core.clj" (core "lib.text")})]
    (is (= #{"lib.text/trim"} (uses (synced of-util {"a/util.clj" util "a/core.clj" (core "lib.text")}) "a.core" "f")))
    (is (= #{"a.util/trim"} (uses (synced of-lib {"a/util.clj" util "a/core.clj" (core "a.util")}) "a.core" "f")))
    (is (= (core "lib.text") ((texts (synced of-util {"a/util.clj" util "a/core.clj" (core "lib.text")})) "a/core.clj")))))

(deftest what-gave-a-name-is-no-longer-required
  (let [code (fn [reqs & [more]] (str "(ns a.core\n  (:require [lib.a :as a]" reqs "))\n\n(comment (m/check 1) (trim 2)" more ")\n"))
        g (graphs/graph {"a/core.clj" (code "\n            [lib.m :as m]\n            [lib.t :refer [trim]]")})]
    (doseq [more [nil " 3"], :let [files {"a/core.clj" (code "" more)}, after (synced g files)]]
      (is (= (graph/canonical (graphs/graph files)) (graph/canonical after)) "it is the text it reads as")
      (is (= (texts (graphs/graph files)) (texts after))))))

(deftest what-was-renamed-is-followed-still
  (let [util "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
        core "(ns a.core\n  (:require [a.util :as u]))\n\n(defn f [x] (u/helper x))\n\n(defn k [] ::u/k)\n"
        g (graphs/graph {"a/util.clj" util "a/core.clj" core})]
    (testing "a var, by who was not edited"
      (is (= #{"a.util/assist"} (uses (synced g {"a/util.clj" "(ns a.util)\n\n(defn assist [x] (inc x))\n\n(defn other [x] (assist x))\n" "a/core.clj" core}) "a.core" "f"))))
    (testing "unless another has its name now, which the text says"
      (is (= #{"a.util/helper"} (uses (synced g {"a/util.clj" "(ns a.util)\n\n(defn assist [x] (inc x))\n\n(defn other [x] (assist x))\n\n(defn helper [x] [x])\n" "a/core.clj" core}) "a.core" "f"))))))
