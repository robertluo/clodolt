(ns robertluo.clodolt.runtime.graphs-test
  "Graphs for tests of pure logic, made of text: nothing is stored or run."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.redo :as redo]
            [robertluo.clodolt.clojure.view :as view]))

(defn graph
  "The graph of `files`, {path text}: what is no Clojure or EDN file is an asset."
  [files]
  (:graph (layout/read-in (constantly {})
                          (update-vals (into {} (map (juxt key identity)) files)
                                       (fn [[path text]] (if (layout/graph-file? path) {:text text} {:content (.getBytes ^String text "UTF-8") :executable? (str/ends-with? path ".sh")})))
                          {})))

(defn sources [g] (code/by-path ["src"] (view/sources g (partial code/wanted? :clj ["src"]))))
(defn facts [g] (redo/facts g (sources g)))

(defn unit
  "The id of the unit that defines the var called `nm`."
  [g nm]
  (some #(when (= nm (:name %)) (:unit %)) (vals (:vars g))))

(defn edit "`g`, the definition of `nm` being `text`, or gone." [g nm text]
  (edits/edited :definitions g {:definition/id (unit g nm)} (when text {:definition/code text}) (unit g nm)))

(deftest an-edit-is-of-one-definition
  (let [g (graph {"src/a.clj" "(ns a)\n\n(defn f [] 1)\n\n(defn g [] 2)\n"})
        texts (fn [g] (map :text (:units (get (sources g) "/a"))))
        [ns-form f g'] (texts g)]
    (is (= [ns-form (texts (edit g "g" nil))] [(first (texts g)) [ns-form f]]))
    (is (= [ns-form g'] ((juxt first last) (texts (edit g "f" "(defn f [] 3)")))))
    (is (not= f (second (texts (edit g "f" "(defn f [] 3)")))))))
