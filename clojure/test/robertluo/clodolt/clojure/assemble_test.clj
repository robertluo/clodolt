(ns robertluo.clodolt.clojure.assemble-test
  "A graph put together of open nodes."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.assemble :as assemble]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.view :as view]))

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(defn- told
  "Graph `g` as `assemble` takes it."
  [g]
  (let [path #(get-in g [:files (:file %) :path]), of-ns (into {} (for [u (vals (:units g)) :when (= :ns (:kind u))] [(:id u) (:ns u)]))
        cut (fn [{:keys [items anchor]}] (if anchor [(take anchor items) (nth items anchor) (drop (inc anchor) items)] [items nil []]))
        head? #(= :head (:kind (get-in g [:units %])))]
    {:namespaces (:namespaces g) :vars (:vars g) :requires (:requires g)
     :forms (into {} (for [ns (vals of-ns)] [ns (definition/ns-form g ns)]))
     :units (for [u (vals (:units g)) :when (not (#{:ns :head} (:kind u))) :let [[before form after] (cut u)]]
              (assoc (select-keys u [:id :kind :macros :var]) :file (path u) :before before :form form :after after :vars (definition/defined-vars u)))
     :files (for [{:keys [path dialect ns units]} (vals (:files g))]
              {:path path :dialect dialect :ns ns :head (mapcat #(get-in g [:units % :items]) (filter head? units))
               :order (map #(of-ns % %) (remove head? units))})}))

(deftest told-it-is-the-same
  (let [files {"src/a/u.clj" (str ";; First\n\n(ns ^:x a.u\n  \"U.\"\n"
                                  "  (:require [clojure.string :as str])\n"
                                  "  (:import (java.io File)))\n"
                                  "\n(defrecord R [a])\n"
                                  "\n;; Trims\n(defn f [x] (str/trim x))\n")
               "src/a/v.cljc" (str "(ns a.v\n  (:require [a.u :as u]))\n"
                                   "\n(defn g [x] (u/f (u/->R x)))\n"
                                   "\n(defmulti m :k)\n\n(defmethod m 1 [_] g)\n")
               "d.edn" "{:a 1}\n"}
        g (graphs/graph files), back (assemble/assemble (told g))]
    (is (= (texts g) (texts back)))
    (is (= (graph/canonical g) (graph/canonical back)))
    (is (= (:requires g) (:requires back)))))

(deftest an-ns-form
  (let [g (graphs/graph {"a.clj" (str ";; A\n(ns a\n  \"Doc.\"\n"
                                           "  (:require [b])\n  (:gen-class))\n"
                                           "\n(def x 1)\n") "b.edn" "1\n"})
        form (fn [nm] (definition/ns-form g (some #(when (= nm (:name %)) (:id %)) (vals (:namespaces g)))))]
    (is (= [1 :doc 1 0] ((juxt (comp count :before) (comp :tag :doc) (comp count :clauses) (comp count :after)) (form "a"))))
    (is (nil? (form "b")) "one that is a library's has none")))
