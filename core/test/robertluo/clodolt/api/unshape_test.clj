(ns robertluo.clodolt.api.unshape-test
  "Entities back to a graph: what it prints is what the graph printed."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.corpus :as corpus]
            [robertluo.clodolt.clojure.view :as view]))

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(defn- strip [es] (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs))))

(deftest printing-what-the-graph-printed
  (let [g @corpus/graph
        es (shape/entities "c" g)
        back (unshape/graph es)]
    (is (= (texts g) (texts back)))
    (testing "and its entities again"
      (is (= (update-vals (strip es) set)
             (update-vals (strip (shape/entities "c" back)) set))))))

(defn- build [files] (graph/build (for [[p t] files] {:path p :text t})))

(defn- edit [g path from to]
  (:graph (sync/reconcile g (build (update (texts g) path str/replace from to)))))

(deftest printing-doc-links
  (let [g (build {"src/a/u.clj" "(ns a.u)\n\n(defn helper \"Helps. See [[helper]] and [[clojure.string/join]].\" [x] x)\n"})]
    (is (= (texts g) (texts (unshape/graph (shape/entities "c" g)))))))

(deftest printing-links-in-comments
  (let [text "(ns a.u)\n\n;; Like [[clojure.string/join]].\n(defn helper\n  [x]\n  ;; see [[helper]]\n  x) ; not [[nope]], [[helper]]\n"
        g (build {"src/a/u.clj" text})]
    (is (= {"src/a/u.clj" text} (texts g) (texts (unshape/graph (shape/entities "c" g)))))))

(deftest printing-the-options-of-requires
  (doseq [r ["[b.c :refer-macros [d e]]" "[b.c :as b :refer [f] :include-macros true]" "[\"react\" :as r :default D]" "[b.c :refer [d] :rename {d e}]"
             "#?(:clj [clojure.test :refer :all] :cljs [cljs.test :refer-macros [is]])" "[b.c #?(:clj :refer :cljs :refer-macros) [d]]"]]
    (testing r
      (let [g (build {"src/a/b.cljc" (str "(ns a.b\n  (:require " r "))\n\n(def x 1)\n")}), es (shape/entities "c" g)]
        (is (= (texts g) (texts (unshape/graph es))))
        (is (every? (partial m/validate (schema/schema ::schema/namespace)) (:namespaces es)))))))

(deftest printing-the-marks-of-a-namespace
  (doseq [marks ["^:a" "^:a ^:b" "^{:x 1} ^:b ^String ^{:c [1]}"]]
    (testing marks
      (let [g (build {"src/a/b.clj" (str "(ns " marks " a.b \"D\")\n\n(def x 1)\n")}), es (shape/entities "c" g)]
        (is (str/includes? (get (texts g) "src/a/b.clj") marks))
        (is (= (texts g) (texts (unshape/graph es))))
        (is (every? (partial m/validate (schema/schema ::schema/namespace)) (:namespaces es)))))))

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
