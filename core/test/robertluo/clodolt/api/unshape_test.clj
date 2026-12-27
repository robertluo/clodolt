(ns robertluo.clodolt.api.unshape-test
  "Entities back to a graph: what it prints is what the graph printed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.sync :as sync]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.view :as view]))

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(defn- strip [es] (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs))))

(deftest printing-what-the-graph-printed
  (testing "this project's own code"
    (let [g (graph/build (corpus/project-sources))
          es (shape/entities "c" g)
          back (unshape/graph es)
          before (texts g)
          after (texts back)]
      (is (= (set (keys before)) (set (keys after))))
      (doseq [[path text] before]
        (is (= text (get after path)) path))
      (testing "and its entities again"
        (is (= (update-vals (strip es) set) (update-vals (strip (shape/entities "c" back)) set)))))))

(defn- build [files] (graph/build (for [[p t] files] {:path p :text t})))

(defn- edit [g path from to]
  (:graph (sync/reconcile g (build (update (texts g) path str/replace from to)))))

(deftest printing-doc-links
  (let [g (build {"src/a/u.clj" "(ns a.u)\n\n(defn helper \"Helps. See [[helper]] and [[clojure.string/join]].\" [x] x)\n"})]
    (is (= (texts g) (texts (unshape/graph (shape/entities "c" g)))))))

(deftest printing-what-stands-inside-a-prefixed-form
  (doseq [form ["[1 #_#_ 2 3 4]" "{:a 1 #_#_ :b 2}" "[1 #_ #_ #_ 2 3 4 5]" "[' ;; why\n b]"
                "[^:a ;; why\n b]" "[^:a #_x b]" "[@ #_x b]" "[#_ ;; why\n a b]" "[#inst #_x \"2020\"]"
                "[\"a\tb\"]"]]
    (testing form
      (let [text (str "(ns a.b)\n\n(def x (quote " form "))\n")
            g (build {"src/a/b.clj" text})
            [printed] (vals (texts (unshape/graph (shape/entities "c" g))))
            forms (fn [s] (binding [*print-meta* true] (pr-str (read-string (str "[" s "\n]")))))]
        (is (= (forms text) (forms printed)) "Clojure reads the same")
        (is (= (texts g) {"src/a/b.clj" printed}))))))

(deftest printing-conflicts
  (let [base (build {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
                     "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})
        {g :graph} (merge/merge3 base
                                 (-> (edit base "src/a/util.clj" "(inc x)" "(+ x 1)")
                                     (edit "src/a/util.clj" "(defn other" "(defn another"))
                                 (-> (edit base "src/a/util.clj" "(inc x)" "(+ x 2)")
                                     (edit "src/a/util.clj" "(defn other" "(defn second-one"))
                                 {:labels {:ours "main" :theirs "feature"}})
        back (unshape/graph (shape/entities "c" g))]
    (is (= #{:unit :rename} (set (map :kind (vals (:conflicts g))))))
    (is (= (texts g) (texts back)) "a unit's sides and a rename, between their markers")))
