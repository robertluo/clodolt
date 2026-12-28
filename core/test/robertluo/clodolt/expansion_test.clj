(ns robertluo.clodolt.expansion-test
  "Macro expansion on a small project, in an ephemeral JVM."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.expander :as expander]
            [robertluo.clodolt.expansion :as expansion]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.view :as view])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private files
  {"deps.edn" "{:paths [\"src\"]}\n"
   "src/m/macros.clj" "(ns m.macros)

(defmacro my-when [c & body] `(if ~c (do ~@body)))

(defmacro defthing [n v] `(def ~n ~v))

(defmacro quoting [x] `(quote ~x))
"
   "src/m/core.clj" "(ns m.core
  (:require [clojure.string :as str]
            [m.macros :refer [my-when defthing quoting]]))

(defn helper [] 1)

(defn f [x] (my-when (pos? x) (helper) (str/join [x])))

(defthing answer 42)

(defn g [] answer)

(defn h [] (quoting helper))

(defn k [helper] (my-when true helper))
"
   "src/m/bad.clj" "(ns m.bad
  (:require [m.macros :refer [my-when]]))

(throw (ex-info \"boom\" {}))

(defn z [] (my-when true (inc 1)))
"})

(def ^:dynamic *root* nil)
(def ^:dynamic *expansion* nil)

(use-fixtures :once
  (fn [run]
    (let [root (str (Files/createTempDirectory "clodolt-project" (make-array FileAttribute 0)))]
      (doseq [[path text] files]
        (io/make-parents (io/file root path))
        (spit (io/file root path) text))
      (let [{:keys [sources]} (layout/sources-and-assets (project/read-files root (project/project-files root)))]
        (binding [*root* root
                  *expansion* (project/expansion root (project/classpath root) sources)]
          (run))))))

(defn- build [expansion]
  (let [{:keys [sources]} (layout/sources-and-assets (project/read-files *root* (project/project-files *root*)))]
    (graph/build sources (assoc ((project/known *root*) sources false) :expansion expansion))))

(defn- unit-of
  "The canonical unit of `path` defining var `v`."
  [c path v]
  (some #(when (= v (get-in % [:identity :var])) %) (get-in c [:files path :units])))

(defn- leaves [unit] (remove :children (mapcat #(tree-seq :children :children %) (:items unit))))

(defn- edges-to [unit v] (filter #(= v (:target-var %)) (leaves unit)))

(deftest the-expander-in-process
  (testing "forms rebuilt from the syntax tree read as the reader reads them"
    (binding [*ns* (the-ns 'robertluo.clodolt.expansion-test)]
      (doseq [text ["(a [b] {:c #{d}})" "'(x y)" "#(+ % %2 %&)" "@a" "#'a" "^:private x"
                    "#:foo{:a 1 :_/b 2}" "#?(:clj 1 :cljs 2)" "[#?@(:clj [1 2])]" "#\"re\"" "\\c"]]
        (let [f (expander/form (expansion/spec (first (syntax/parse text))))]
          (cond
            (re-find #"^#\(" text) (is (= 'fn* (first f)))
            ;; a Pattern equals only itself
            (re-find #"^#\"" text) (is (= (pr-str (read-string text)) (pr-str f)))
            :else (is (= (read-string {:read-cond :allow} text) f) text)))))))

(deftest expansion-resolves-unknown-macros
  (let [c (graph/canonical (build *expansion*))
        c0 (graph/canonical (build nil))
        core "src/m/core.clj"]
    (testing "without expansion, the arguments of my-when stay literal"
      (is (empty? (edges-to (unit-of c0 core "m.core/f") "m.core/helper"))))
    (testing "with it, they are references, marked as found by expansion"
      (let [f (unit-of c core "m.core/f")]
        (is (= [{:tag :symbol :role :reference :target-var "m.core/helper" :spelling :same-ns :resolved-by :expansion}]
               (edges-to f "m.core/helper")))
        (is (= [:alias] (map :spelling (edges-to f "clojure.string/join"))))
        (is (= 1 (count (edges-to f "clojure.core/pos?"))))
        (is (= #{"m.macros/my-when"} (get-in f [:identity :macros])) "the unit records the macro")))
    (testing "a var defined by a macro is a var, with its own unit"
      (is (contains? (:vars c) "m.core/answer"))
      (is (nil? (get-in c0 [:vars "m.core/answer"])))
      (is (= 1 (count (edges-to (unit-of c core "m.core/answer") "m.core/answer"))))
      (is (= 1 (count (edges-to (unit-of c core "m.core/g") "m.core/answer"))) "and its uses reach it"))
    (testing "what a macro quotes, and a local shadowing a var, stay literal"
      (is (empty? (edges-to (unit-of c core "m.core/h") "m.core/helper")))
      (is (empty? (edges-to (unit-of c core "m.core/k") "m.core/helper"))))
    (testing "a namespace that does not load keeps the static rules"
      (is (seq (get-in *expansion* ["src/m/bad.clj" :errors])))
      (is (empty? (edges-to (unit-of c "src/m/bad.clj" "m.bad/z") "clojure.core/inc"))))
    (testing "the view is unchanged by expansion"
      (let [g (build *expansion*)
            id (some (fn [[id f]] (when (= core (:path f)) id)) (:files g))]
        (is (= (syntax/parse (get files core)) (syntax/parse (view/render g id))))))))

(deftest expanded-graph-stored
  (db/drop! "clodolt_expansion_test")
  (let [conn (ops/open "clodolt_expansion_test")
        g (build *expansion*)
        root (:snapshot (ops/commit conn (get (ops/heads conn) "main")))
        id (db/with-lock "clodolt_expansion_test" #(let [[s id] (store/hold (ops/value conn) root g)] (store/write-held! conn s id)))
        stored (store/graph-of conn id)]
    (is (= (dissoc g :assets) (dissoc stored :assets)) "how edges were resolved and the macros used survive")
    (is (some #(= :expansion (:resolved-by %))
              (mapcat #(tree-seq :children :children %) (mapcat :items (vals (:units stored))))))))
