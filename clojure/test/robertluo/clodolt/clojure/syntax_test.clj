(ns robertluo.clodolt.clojure.syntax-test
  (:require [clojure.test :refer [deftest is are testing]]
            [robertluo.clodolt.clojure.syntax :as syntax]))

(defn- roundtrip [s] (syntax/node->str (first (syntax/parse s))))

(deftest drops-layout
  (is (= [{:tag :vector :children [{:tag :number :value "1"} {:tag :number :value "2"}]}]
         (syntax/parse "[1 ,\n  2]"))))

(deftest keeps-spelling
  (are [s] (= s (roundtrip s))
    "0x10" "\\u0041" "\"a\\nb\"" "\"a\nb\"" "##Inf" ":k" "::k" "#\"re\""
    "'x" "`(a ~b ~@c)" "#'x" "@x" "#=(+ 1)" "#(inc %)" "#{1}"
    "^:p x" "#^:p x" "^{:a 1} x" "#_x"
    "#:a{:b 1}" "#::{:b 1}" "#::s{:b 1}"
    "#?(:clj 1 :cljs 2)" "#?@(:clj [1])" "#inst \"2020\""))

(defn- leaf [s] (dissoc (first (syntax/parse s)) :value))

(deftest classifies-leaves
  (are [s node] (= node (leaf s))
    "foo" {:tag :symbol :name "foo"}
    "s/join" {:tag :symbol :ns "s" :name "join"}
    "/" {:tag :symbol :name "/"}
    "clojure.core//" {:tag :symbol :ns "clojure.core" :name "/"}
    "String." {:tag :symbol :name "String."}
    "%1" {:tag :symbol :name "%1"}
    ":k" {:tag :keyword :name "k"}
    ":a/k" {:tag :keyword :ns "a" :name "k"}
    "::k" {:tag :keyword :name "k" :auto-resolved? true}
    "::al/k" {:tag :keyword :ns "al" :name "k" :auto-resolved? true}
    "\"s\"" {:tag :string}
    "\"a\nb\"" {:tag :string}
    "0x10" {:tag :number}
    "1/2" {:tag :number}
    "1.5M" {:tag :number}
    "##NaN" {:tag :number}
    "\\a" {:tag :char}
    "\\newline" {:tag :char}
    "true" {:tag :boolean}
    "nil" {:tag :nil}
    "#\"re\"" {:tag :regex})
  (are [s qualifier] (= qualifier (dissoc (first (:children (first (syntax/parse s)))) :value))
    "#:a{:b 1}" {:tag :map-qualifier :ns "a"}
    "#::{:b 1}" {:tag :map-qualifier :auto-resolved? true}
    "#::s{:b 1}" {:tag :map-qualifier :ns "s" :auto-resolved? true}))

(deftest comments
  (testing "trailing vs standalone"
    (is (= [{:tag :symbol :value "a" :name "a"}
            {:tag :comment :value "; t" :trailing? true}
            {:tag :comment :value ";; s"}
            {:tag :symbol :value "b" :name "b"}]
           (:children (first (syntax/parse "(a ; t\n ;; s\n b)"))))))
  (testing "a line comment always ends its line when printed"
    (is (= "(a ; t\n\n;; s\n b)" (roundtrip "(a ; t\n ;; s\n b)")))
    (is (= [:list] (map :tag (syntax/parse (roundtrip "(a ; t\n b)")))))))

(deftest asides-stand-before-what-takes-a-fixed-number-of-forms
  (are [s printed] (= printed (syntax/children->str (syntax/parse s)))
    "#_#_ a b" "#_a #_b"
    "#_ #_ #_ a b c" "#_a #_b #_c"
    "#_ #_a b" "#_a #_b"
    "' ;; why\n b" ";; why\n 'b"
    "^:a ;; why\n b" ";; why\n ^:a b"
    "^:a #_x b" "#_x ^:a b"
    "@ #_x b" "#_x @b"
    "#inst #_x \"2020\"" "#_x #inst \"2020\""))
