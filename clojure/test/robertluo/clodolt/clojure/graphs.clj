(ns robertluo.clodolt.clojure.graphs
  "Graphs of code written in a test, and what is in them. Of libraries only
  clojure.core is known."
  (:require [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.view :as view]))

(defn graph
  "The graph of `files`, {path text}, those that are no code among its assets."
  [files]
  (let [code? (comp (partial re-find #"\.(clj|cljs|cljc|cljd|bb|edn)$") key)]
    (assoc (graph/build (for [[path text] (filter code? files)] {:path path :text text}))
           :assets (into {} (for [[path ^String text] (remove code? files)]
                              [path {:path path :content (.getBytes text "UTF-8") :executable? false}])))))

(defn var-id [g ns nm]
  (some (fn [[id v]] (when (and (= nm (:name v)) (= ns (get-in g [:namespaces (:ns v) :name]))) id)) (:vars g)))

(defn unit-id [g ns nm] (get-in g [:vars (var-id g ns nm) :unit]))

(defn text [g path] (some (fn [[id f]] (when (= path (:path f)) (view/render g id))) (:files g)))
