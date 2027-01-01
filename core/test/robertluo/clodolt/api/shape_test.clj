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
