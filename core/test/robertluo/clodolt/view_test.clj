(ns robertluo.clodolt.view-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.unit :as unit]
            [robertluo.clodolt.view :as view]))

(defn- syntax-view [text]
  (view/render-units (unit/group (syntax/parse text) (constantly nil))))

(deftest syntax-roundtrip
  (doseq [[name text] (corpus/all-sources)]
    (testing name
      (let [nodes (syntax/parse text)
            rendered (syntax-view text)]
        (is (= nodes (syntax/parse rendered)) "parse -> print -> parse is the identity")
        (is (= rendered (syntax-view rendered)) "printing is idempotent")))))

(deftest graph-roundtrip
  (let [sources (map (fn [[path text]] {:path path :text text}) (corpus/all-sources))
        g (graph/build sources)
        file-ids (into {} (map (fn [[id f]] [(:path f) id])) (:files g))
        views (for [{:keys [path]} sources] {:path path :text (view/render g (file-ids path))})
        g2 (graph/build views)
        [c1 c2] (map graph/canonical [g g2])
        source-text (into {} (map (juxt :path :text)) sources)]
    (is (< 100 (count sources)) "corpus found")
    (doseq [k [:namespaces :vars :requires]]
      (is (= (k c1) (k c2)) (str k " survive graph -> view -> graph")))
    (doseq [{:keys [path text]} views]
      (testing path
        (is (= (get-in c1 [:files path]) (get-in c2 [:files path])) "graph -> view -> graph is the identity")
        (is (= (corpus/without-requires (syntax/parse (source-text path))) (corpus/without-requires (syntax/parse text)))
            "the view says what the source said, :require aside")))))

(deftest element-order-is-kept
  (doseq [text ["{:b 1 :a 2 :c {:z 1 :y 2}}\n"
                "#{:b :a :c}\n"
                "(ns a.b)\n\n(def m {:b 1 :a 2})\n\n(def s #{3 1 2})\n"]]
    (is (= (syntax/parse text) (syntax/parse (syntax-view text))))))

(deftest tabs-are-kept
  (let [text "(defn f\n  \"a\tb\n\tc\"\n  [x]\n  (re-find #\"p\tq\" x))\n"]
    (is (= (syntax/parse text) (syntax/parse (syntax-view text))))))
