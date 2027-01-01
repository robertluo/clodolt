(ns robertluo.clodolt.api.shape-test
  "Every shape fits the schema."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.corpus :as corpus]
            [robertluo.clodolt.clojure.graph :as graph]))

(def ^:private shapes
  {:namespaces ::schema/namespace :vars ::schema/var :definitions ::schema/definition
   :methods ::schema/method :extensions ::schema/extension :files ::schema/file
   :assets ::schema/asset :decisions ::schema/decision :platforms ::schema/platform :kinds ::schema/kind :entities ::schema/own
   :conflicts ::schema/conflict})

(defn- invalid
  "The entities of graph `g` that do not fit the schema, with why."
  [g]
  (for [[k es] (shape/entities "kchange" g)
        :let [s (schema/schema (shapes k))]
        e es
        :when (not (m/validate s e))]
    {:collection k :entity e :why (me/humanize (m/explain s e))}))

(def ^:private sample "(ns ^:no-doc a.util
  \"Utils, see [[clojure.string/join]].\"
  (:require [clojure.string :as s :refer [join]]
            [clojure.set :as-alias cs])
  (:import (java.io File)))

(set! *warn-on-reflection* true)

;; lead
;; as [[helper]]
(defn helper \"Helps. See [[other]].\" [x]
  (s/join [x ::s/k ::k :a/b #::s{:a 1} #:x{:b 2} #?(:clj 1 :cljs 2) #?@(:clj [3])
           #inst \"2020-01-01\" 0x10 \\a #\"re\" true nil #_ y ^:m z #^:old w
           'q `(sq ~x ~@[x]) #'join @(atom 1) #(inc %) #{1}])) ; tr

(defmulti m :k)
(defmethod m :a [x] x)

(defprotocol P (pm [this]))
(extend-protocol P String (pm [this] this))

(defrecord R [a])
")

(deftest every-shape-fits-the-schema
  (testing "every kind of node and entity"
    (let [g (graph/build [{:path "src/a/util.clj" :text sample}])
          es (shape/entities "kchange" g)]
      (is (empty? (invalid g)))
      (is (= 1 (count (:methods es))))
      (is (= 1 (count (:extensions es))))
      (let [ns (some #(when (= "a.util" (:ns/name %)) %) (:namespaces es))]
        (is (= {:node/kind :keyword :keyword/name "no-doc"} (:ns/meta ns))
            "the name's metadata, as written")
        (is (= ["s" nil] (map :require/as (:ns/requires ns))))
        (is (= ["cs"] (keep :require/as-alias (:ns/requires ns))))
        (is (= 1 (count (:ns/after ns))) "set! is attached to the ns form"))
      (let [helper (some #(when (= "helper" (:var/name %)) %) (:vars es))
            d (some #(when (= (:var/definition helper) (:definition/id %)) %) (:definitions es))]
        (is (= {:node/kind :comment :comment/text ";; lead"} (first (:definition/before d))))
        (is (= {:node/kind :name :name/var (:var/id helper)} (get-in d [:definition/form :node/items 1])))
        (is (= :doc (get-in d [:definition/form :node/items 2 :node/kind]))))
      (let [r (some #(when (= "R" (:var/name %)) %) (:vars es))
            d (some #(when (= (:var/definition r) (:definition/id %)) %)
                    (:definitions es))]
        (is (< 1 (count (:definition/vars d)))
            "a defrecord defines its constructors too"))))
  (testing "what others write" (is (empty? (invalid @corpus/graph)))))

(deftest nodes-go-both-ways
  (let [said (fn said [n] (cond-> (dissoc n :derived) (:children n) (update :children (partial mapv said))))
        back (comp shape/open-node shape/node)]
    (doseq [g [@corpus/graph (graph/build [{:path "a/util.cljc" :text sample}])]]
      (is (= [] (for [u (vals (:units g)) :when (not= :ns (:kind u)), i (:items u) :when (not= (said i) (back i))] [(said i) (back i)]))
          "a record's constructors are all the API does not say")
      (is (= [] (for [n (vals (:namespaces g)) :when (not (:external? n))
                      [item r] (map vector (get-in g [:requires (:id n)]) (:ns/requires (shape/namespace-entity "c" g n)))
                      :let [item (if (:edge item) (assoc-in item [:edge :origin] :explicit) item)]
                      :when (not= item (shape/open-require r))]
                  [item (shape/open-require r)]))))))

(deftest what-is-open
  (is (= {:tag :symbol :role :reference :ref-name "a.b/f" :spelling :alias} (shape/open-node {:node/kind :ref :ref/name "a.b/f" :ref/spelling :alias})))
  (is (= {:tag :symbol :role :reference :ns-name "a.b" :spelling nil} (shape/open-node {:node/kind :ns-ref :ref/ns-name "a.b"})))
  (is (= {:tag :symbol :role :definition :new "f"} (shape/open-node {:node/kind :name :name/new "f"})))
  (is (= {:edge {:origin :explicit :target-name "a.b" :alias "b" :alias-kind :as}} (shape/open-require {:require/name "a.b" :require/as "b"})))
  (let [refused (fn [f x] (try (f x) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))]
    (doseq [bad [{:node/kind :what} {:node/kind :ref} {:node/kind :ns-ref} {:node/kind :name} {:node/kind :comment} {:node/kind :list :node/items [{:node/kind :ref}]}]]
      (is (= :invalid-mutation (refused shape/open-node bad)) (pr-str bad)))
    (doseq [bad [{} {:require/name "a" :require/unless [:clj]} {:require/name "a" :require/on :clj :require/unless [:clj]} {:require/name "a" :require/options [{:node/kind :nil}]}]]
      (is (= :invalid-mutation (refused shape/open-require bad)) (pr-str bad)))))
