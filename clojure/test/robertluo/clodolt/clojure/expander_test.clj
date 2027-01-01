(ns robertluo.clodolt.clojure.expander-test
  "What the expander is given reads as the code it was made of."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.expander :as expander]
            [robertluo.clodolt.clojure.expansion :as expansion]
            [robertluo.clodolt.clojure.syntax :as syntax]))

(deftest the-expander-in-process
  (testing "forms rebuilt from the syntax tree read as the reader reads them"
    (binding [*ns* (the-ns 'robertluo.clodolt.clojure.expander-test)]
      (doseq [text ["(a [b] {:c #{d}})" "'(x y)" "#(+ % %2 %&)" "@a" "#'a" "^:private x"
                    "#:foo{:a 1 :_/b 2}" "#?(:clj 1 :cljs 2)" "[#?@(:clj [1 2])]" "#\"re\"" "\\c"]]
        (let [f (expander/form (expansion/spec (first (syntax/parse text))))]
          (cond
            (re-find #"^#\(" text) (is (= 'fn* (first f)))
            ;; a Pattern equals only itself
            (re-find #"^#\"" text) (is (= (pr-str (read-string text)) (pr-str f)))
            :else (is (= (read-string {:read-cond :allow} text) f) text)))))))
