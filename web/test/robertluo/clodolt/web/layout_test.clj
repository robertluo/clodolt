(ns robertluo.clodolt.web.layout-test
  "Laying code out for the browser, over this repo's code: every node
  appears once, the text is the code's, lines keep to the width."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.layout :as layout]))

(def ^:private root
  "This repository, found from this file."
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/web/layout_test.clj"))) 6))

(defn- repo-entities []
  (let [files (for [component ["clojure" "core" "git-interop" "web" "cli"], dir ["src" "test"]
                    f (file-seq (io/file root component dir))
                    :when (re-matches #".*\.clj[cs]?$" (.getName f))]
                {:path (str f) :text (slurp f)})]
    (shape/entities "kchange" (graph/build files))))

(def ^:private es (delay (repo-entities)))

(defn- node-paths
  "Every node's path in `node`, from `path`."
  [node path]
  (cons path (mapcat #(node-paths (get-in node %) (into path %)) (code/children node))))

(defn- squeeze [s] (str/replace (str/trim s) #"\s+" " "))

(deftest the-marks-of-a-namespace
  (let [text "(ns ^:a ^{:b 1} ^:c x.y \"D\")", es (shape/entities "c" (graph/build [{:path "x/y.clj" :text text}])), ns (some #(when (= "x.y" (:ns/name %)) %) (:namespaces es))]
    (is (= text (squeeze (layout/text (layout/layout (code/ns-form ns) {:ix (code/index es) :ns ns})))))))

(deftest laying-out-the-repo
  (let [{:keys [definitions]} @es
        ix (code/index @es)
        ns-of (fn [d] (get-in ix [:ns-by-id (:file/ns (get-in ix [:file-by-path (:definition/file d)]))]))
        laid (for [d definitions
                   :let [form (:definition/form d)
                         e (layout/layout form {:ix ix :ns (ns-of d)})]]
               {:form form :e e :text (layout/text e) :ns (ns-of d)})]
    (is (< 500 (count laid)))
    (testing "every node is one element, at its path"
      (doseq [{:keys [form e]} laid]
        (is (= (node-paths form []) (layout/paths e)))))
    (testing "the text is the code's, whitespace aside"
      (doseq [{:keys [form text ns]} laid]
        (is (= (squeeze (code/flat-text ix ns form)) (squeeze text)))))
    (testing "lines keep to the width, but for what cannot"
      (let [lines (mapcat #(str/split-lines (:text %)) laid)
            over (filter #(> (count %) layout/default-width) lines)]
        (is (< (count over) (* 0.02 (count lines))) (str (count over) " of " (count lines) " lines over: " (vec (take 5 over))))))
    (testing "short forms stay on one line"
      (is (some #(= "(def ^:private es (delay (repo-entities)))" (:text %))
                (for [{:keys [text] :as x} laid] (assoc x :text text)))
          "not this file, but forms like it")
      (is (every? #(not (str/includes? (:text %) "\n")) (filter #(< (count (code/flat-text ix (:ns %) (:form %))) 40) laid))))))
