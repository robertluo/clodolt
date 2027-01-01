(ns robertluo.clodolt.clojure.view-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.corpus :as corpus]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.unit :as unit]
            [robertluo.clodolt.clojure.view :as view]))

(defn- syntax-view [text]
  (view/render-units (unit/group (syntax/parse text) (constantly nil))))

(deftest syntax-roundtrip
  ;; files have nothing to do with each other, and printing one takes long
  (doseq [[name same? again?] (pmap (fn [[name text]]
                                      (let [rendered (syntax-view text)]
                                        [name (= (syntax/parse text) (syntax/parse rendered)) (= rendered (syntax-view rendered))]))
                                    (corpus/all-sources))]
    (testing name
      (is same? "parse -> print -> parse is the identity")
      (is again? "printing is idempotent"))))

(deftest graph-roundtrip
  (let [sources (map (fn [[path text]] {:path path :text text}) (corpus/all-sources))
        g (graph/build sources)
        file-ids (into {} (map (fn [[id f]] [(:path f) id])) (:files g))
        views (doall (pmap (fn [{:keys [path]}] {:path path :text (view/render g (file-ids path))}) sources))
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
            "the view says what the source said, :require aside")
        (doseq [features [#{:clj} #{:cljs} #{:bb :clj}]]
          (let [[was now] (map #(corpus/ns-on features %) [(source-text path) text])]
            (is (= (dissoc was :empty?) (dissoc now :empty?)) (str "and to " features " its ns form says the same"))
            (is (or (:empty? was) (not (:empty? now)) (= #{:cljs} features)) (str features " still reads it"))))))))

(deftest element-order-is-kept
  (doseq [text ["{:b 1 :a 2 :c {:z 1 :y 2}}\n"
                "#{:b :a :c}\n"
                "(ns a.b)\n\n(def m {:b 1 :a 2})\n\n(def s #{3 1 2})\n"]]
    (is (= (syntax/parse text) (syntax/parse (syntax-view text))))))

(deftest tabs-are-kept
  (let [text "(defn f\n  \"a\tb\n\tc\"\n  [x]\n  (re-find #\"p\tq\" x))\n"]
    (is (= (syntax/parse text) (syntax/parse (syntax-view text))))))
