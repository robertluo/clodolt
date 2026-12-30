(ns robertluo.clodolt.runtime-test
  "That code runs from the graph, in processes of its own, and is offered by a
  server: how it is all connected. What is to be run again, and what is told, is
  tested without a process beside this. Makes anew databases
  clodolt_runtime_test, clodolt_offered_test and its registry."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.runtime :as runtime])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- project
  "Database `dbname`, made anew, holding `files`, {path text}: the connection to it."
  [dbname files]
  (let [root (str (Files/createTempDirectory "clodolt-test"
                                             (make-array FileAttribute 0)))
        conn (do (db/drop! dbname) (clodolt/connect {:database dbname}))]
    (doseq [[path text] (dissoc files "deps.edn")]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    ;; read with it, but not there: importing would ask `clojure` for the
    ;; classpath, which takes seconds, and is asked again to run the code
    (let [dir (cond-> (clodolt/db (clodolt/connect {:directory root}))
                (files "deps.edn") (assoc-in [:files "deps.edn"]
                                     {:text (files "deps.edn")}))]
      (clodolt/transact conn (clodolt/edits dir (clodolt/db conn))))
    conn))

(def ^:private sources
  {"deps.edn"
     "{:paths [\"src\" \"res\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "res/greeting.txt" "hello"
   "res/data_readers.clj" "{my/twice a.read/twice}\n"
   "src/a/read.clj"
     "(ns a.read)\n\n(set! *unchecked-math* true)\n\n(defn over [^long x] (+ x Long/MAX_VALUE))\n\n(defn twice [x] (* 2 x))\n"
   "src/a/util.clj"
     (str
       "(ns a.util\n  (:require [clojure.java.io :as io] [clojure.string :as s]))\n\n(declare later)\n\n"
       "(defn helper [x] (later (inc x)))\n\n(defn- later [x] x)\n\n(defn greet [] (s/upper-case (slurp (io/resource \"greeting.txt\"))))\n\n"
       "(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n\n(defmulti kind :k)\n\n(defmethod kind :a [_] ::a)\n\n(def seen (atom (helper 3)))\n")
   "src/a/core.cljc"
     "(ns a.core\n  (:require [a.util :as u]))\n\n(defrecord Point [x])\n\n(defn run [x] #?(:clj (u/helper x) :cljs nil))\n\n(defn fails\n  [x]\n  ;; Is thrown through.\n  (inc x)\n  (u/boom x))\n"
   "src/a/view.cljs" "(ns a.view)\n\n(js/alert 1)\n"
   "web/deps.edn" "{:paths [\"in\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "web/in/w/page.clj" "(ns w.page)\n\n(defn title [] \"web\")\n"
   "scripts/build.clj" "(ns build (:require [no.such.lib]))\n"})

(defn- change-of
  [conn]
  (get-in (clodolt/transact conn
                            [[:changes nil
                              {:change/id :x :change/parents ["main"]}]])
          [:tempids :x]))

(deftest running-code
  (let [conn (project "clodolt_runtime_test" sources)
        c (change-of conn)
        db (clodolt/db conn)
        unit (some #(when (= "helper" (:name %)) (:unit %)) (vals (:vars (clodolt/graph db c))))
        edit (fn [text] (:db-after (clodolt/with db [[:definitions {:change/id c :definition/id unit} {:definition/code text}]])))
        ev (fn [db ns code & [opts]] (runtime/eval db c (merge {:ns ns :code code} opts)))
        everything "(println \"hi\") [(run 1) (u/greet) (u/kind {:k :a}) (->Point 1) (a.read/twice 4) #?(:clj 1) (a.read/over 1)]"]
    (testing "a value, printed; resources, methods, full names, records and compiler settings"
      (is (= {:value "[2 \"HELLO\" :a.util/a #a.core.Point{:x 1} 8 1 -9223372036854775808]" :out "hi\n" :loaded ["a.util" "a.core" "a.read"] :again [] :platform :clj}
             (ev db "a.core" everything))))
    (testing "in the process there is, which finds what loading left"
      (is (= ["[5 4]" []] ((juxt :value :loaded) (ev db "a.util" "[(swap! seen inc) #my/twice 2]"))))
      (is (= "5" (:value (ev db "a.util" "(swap! seen inc)")))))
    (is (= [["a.util/boom" 4] ["a.core/fails" 5]] (map (juxt :name :line) (:at (:thrown (ev db "a.core" "(fails 1)"))))))
    (is (:refused (ev db "a.util" "(let [x 1] (defn other [] x))")))
    (is (= ["1" "of a test\n"] ((juxt :value :out) (ev db "a.util" "(clojure.test/with-test-out (println \"of a test\")) 1")))
        "what clojure.test prints is output, not the answer")
    (is (= {:too-big {:value "{:a [:vector 9000 :int]}" :out ":string"}}
           (select-keys (ev db "a.util" "(print (apply str (repeat 30000 1))) {:a (vec (range 9000))}") [:value :out :too-big])) "whole or not at all")
    (is (= [18891 {:value "[:vector 4000 :int]"} {:value "{x [:sequential :int]}"}]
           [(count (:value (ev db "a.util" "(vec (range 4000))" {:most-chars 20000}))) (:too-big (ev db "a.util" "(vec (range 4000))"))
            (:too-big (ev db "a.util" "(vec (range 4000))" {:pattern "[?_ ?x*]"}))]) "unless one asks for as much")
    (is (= "1" (:value (ev db "a.util" "(.join (doto (Thread. #(clojure.test/with-test-out (println \"astray\"))) .start)) 1")))
        "in a thread of its own, too")
    (is (= ["{x 2, more (98 99)}" {:message "Predicate fail" :path "[:xs 0]" :found "0"} true]
           ((juxt (comp :value first) (comp :unmatched second) (comp boolean :refused last))
            (map #(ev db "a.util" "{:n 2 :xs (range 100)}" {:pattern %})
                 ["{:n (?x :when #(= 3 (helper %))) :xs [(?_ :skip 98) ?more*]}" "{:xs [1 ?_*]}" "{:n (?x :when #(def y %))}"])))
        "what a pattern takes of it")
    (is (= "[\"web\" [\"in\"]]" (:value (ev db "w.page" "[(title) (:paths (read-string (slurp \"deps.edn\")))]"))) "by the deps.edn of its directory, and in that")
    (testing "an edit is evaluated there, with what ran it"
      (is (= ["[31 20]" ["a.util/helper" "a.util/seen"] nil]
             ((juxt :value :again :restarted) (ev (edit "(defn helper [x] (* 10 x))") "a.util" "[(swap! seen inc) (helper 2)]")))
          "seen was made by it"))
    (testing "what does not load is told, by definition, and over once it does"
      (is (= [["a.util/helper" unit 4]] (map (juxt :name :id :line) (:failed (runtime/eval (edit "(defn helper\n  [x]\n  ;; Helps.\n  (if x 1 2 3))") c {})))))
      (is (= ["2" nil] ((juxt :value :restarted) (ev db "a.util" "(helper 1)")))))
    (testing "where the process finds that it cannot, a new one is started, which is told"
      (is (= ["3" "What uses a.util/helper is compiled otherwise now"]
             ((juxt :value :restarted) (ev (edit "(defn helper ^long [^long x] (+ 2 x))") "a.util" "(helper 1)")))))
    (is (= "timeout" (:type (:thrown (ev db "a.util" "(Thread/sleep 60000)" {:timeout-ms 5000})))))
    (is (= [:not-found :forbidden]
           (map #(try (%) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))
                [#(ev db "no.such" "1") #(ev (assoc db :role-of (constantly :reader)) "a.util" "1")])))))

(deftest running-in-babashka
  (let [conn (project "clodolt_babashka_test"
                      {"deps.edn" "{:paths [\"none\"]}\n" "bb.edn" "{:paths [\"src\" \"res\"]}\n" "res/greeting.txt" "hello"
                       "src/a/u.cljc" "(ns a.u)\n\n(defn f [x] #?(:bb (/ 6 x) :clj :jvm))\n"
                       "src/a/c.clj" "(ns a.c\n  (:require [a.u :as u]\n            [clojure.java.io :as io]))\n\n(defn g\n  [x]\n  ;; Through.\n  (u/f x))\n\n(defn greet [] (slurp (io/resource \"greeting.txt\")))\n"
                       "src/user.clj" "(ns user)\n\n(def mine 7)\n"
                       "src/a/bad.clj" "(ns a.bad)\n\n(defn h\n  []\n  ;; Is not.\n  (nope 1))\n"})
        c (change-of conn), db (clodolt/db conn)
        ev (fn [ns code & [opts]] (runtime/eval db c (merge {:ns ns :code code :platform :bb} opts)))]
    (is (= {:value "[2 \"hello\" :bb 3]" :out "hi\n" :loaded ["a.c" "a.u"] :again [] :platform :bb}
           (ev "a.c" "(println \"hi\") [(g 3) (greet) #?(:bb :bb :clj :clj) (u/f 2)]")))
    (is (= ["Divide by zero" [["a.u/f" 3] ["a.c/g" 4]]] ((juxt :message (comp (partial map (juxt :name :line)) :at)) (:thrown (ev "a.c" "(g 0)")))))
    (is (= [["a.bad/h" 4]] (map (juxt :name :line) (:failed (runtime/eval db c {:platform :bb})))))
    (is (= ["7" ["user"]] ((juxt :value :loaded) (ev "user" "mine"))) "though there is a user already")
    (is (= {:too-big {:value "[:sequential :int]"}} (select-keys (ev "a.c" "(range)") [:value :too-big])))
    (is (= [{:value "2"} {:value ":int"}] [(select-keys (ev "a.c" "2" {:most-chars 1}) [:value]) (:too-big (ev "a.c" "20" {:most-chars 1}))]))
    (is (= ["{x 4, more (98 99)}" "0"] ((juxt (comp :value first) (comp :found :unmatched second))
                                          (map #(ev "a.c" "{:n 4 :xs (range 100)}" {:pattern %}) ["{:n (?x :when #(= 4 %)) :xs [(?_ :skip 98) ?more*]}" "{:xs [1 ?_*]}"]))))
    (is (:refused (ev "a.c" "(let [x 1] (defn other [] x))")))
    (is (= ["1" "of a test\n"] ((juxt :value :out) (ev "a.c" "(require 'clojure.test) (clojure.test/with-test-out (println \"of a test\")) 1"))))
    (is (= ["timeout" "ended"] (map (comp :type :thrown) [(ev "a.c" "(Thread/sleep 60000)" {:timeout-ms 1500}) (ev "a.c" "(System/exit 0)")])))
    (is (= :not-found (try (ev "no.such" "1") (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))

(deftest testing-in-babashka
  (let [conn (project "clodolt_babashka_tests"
                      {"bb.edn" "{:paths [\"src\"]}\n" "web/bb.edn" "{:paths [\"in\"]}\n"
                       "src/a/h.cljc" "(ns a.h)\n\n(defn half {:examples {[4] 2, [3] ratio?, [\"x\"] #(instance? ClassCastException %)}} [n] (/ n 2))\n\n(defn third {:examples {[3] {:n odd?}, [6] {:n odd?}}} [n] {:n (/ n 3)})\n\n(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n"
                       "src/a/h_test.clj" "(ns a.h-test\n  (:require [a.h :as h]\n            [clojure.test :refer [deftest is testing use-fixtures]]))\n\n(use-fixtures :each (fn [t] (println \"around\") (t)))\n\n(def seen (atom 0))\n\n(deftest first-one (is (= 1 (swap! seen inc))))\n\n(deftest second-one (is (= [1 :bb] [(swap! seen inc) #?(:bb :bb :clj :clj)])))\n\n(deftest bad\n  ;; It is not.\n  (testing \"it\"\n    (is (= 1 (h/half 4)))))\n\n(deftest through (is (= 1 (h/boom 1))))\n\n(deftest forever (while true))\n"
                       "src/a/broken_test.clj" "(ns a.broken-test\n  (:require [clojure.test :refer [deftest is]]))\n\n(deftest lost\n  ;; Is not.\n  (is (nope 1)))\n"
                       "src/a/only_test.cljc" "(ns a.only-test\n  (:require #?(:bb [babashka.fs :as fs])\n            [a.h :as h]\n            [clojure.test :refer [deftest is]]))\n\n#?(:bb (deftest here (is (= [2 \"b\"] [(h/half 4) (fs/file-name \"a/b\")]))))\n\n#?(:cljs nil :bb (deftest wrong (is (= 1 (h/half 4)))))\n"
                       "web/in/w/w_test.clj" "(ns w.w-test\n  (:require [clojure.test :refer [deftest is]]))\n\n(deftest here\n  (is (= 1 2)))\n"
                       "src/a/fixed_test.clj" "(ns a.fixed-test\n  (:require [clojure.test :refer [deftest is use-fixtures]]))\n\n(use-fixtures :each (fn [_] (throw (ex-info \"No\" {}))))\n\n(deftest fixed (is true))\n"})
        c (change-of conn)
        db (:db-after (clodolt/with (clodolt/db conn) [[:platforms nil {:change/id c :platform/name :bb :platform/in ["src" "web"]}]]))
        r (runtime/test-results db c {:limit-ms 1500 :fresh true :impure true})
        by-name (into {} (map (juxt :name identity)) (:tests r))
        failure (comp first :failures by-name)]
    (is (= [#{:bb} []] [(set (map :platform (:tests r))) (:unknown r [])]))
    (is (= {"a.h/half" true "a.h/third" false "a.h-test/first-one" true "a.h-test/second-one" true "a.h-test/bad" false "a.h-test/through" false
            "a.h-test/forever" false "a.broken-test/lost" false "w.w-test/here" false "a.fixed-test/fixed" false "a.only-test/here" true "a.only-test/wrong" false}
           (update-vals by-name :passed?)))
    (is (= {:arguments "[6]" :expected "{:n clojure.core/odd?}" :actual "{:n 2}" :path "[:n]" :found "2"} (failure "a.h/third")))
    (is (= {:message "it" :expected "(= 1 (h/half 4))" :actual "(not (= 1 2))" :line 3} (failure "a.h-test/bad")))
    (is (= "around\n" (:out (by-name "a.h-test/bad"))))
    (is (= [["a.h/boom" 4] ["a.h-test/through" 1]] (map (juxt :name :line) (:at (:thrown (failure "a.h-test/through"))))))
    (is (= ["Thrown by a fixture" "No"] ((juxt :message (comp :message :thrown)) (failure "a.fixed-test/fixed"))))
    (is (= 1500 (:late (by-name "a.h-test/forever"))))
    (is (= ["a.broken-test/lost" 3] ((juxt :name :line) (:failed (by-name "a.broken-test/lost")))))
    (is (= 1 (:line (failure "w.w-test/here"))) "by the bb.edn of its directory")
    (is (= "[1]" (:value (runtime/eval db c {:ns "w.w-test" :code "[1]" :platform :bb}))) "as code evaluated there is")
    (is (= [true true] (map :kept? (:tests (runtime/test-results db c {:only ["a.h/half" "a.h/third"]})))))))

(deftest running-in-node
  (let [conn (project "clodolt_node_test"
                      {"deps.edn" "{:paths [\"src\"] :aliases {:cljs {:extra-deps {org.clojure/clojurescript {:mvn/version \"1.12.145\"}}}}}\n"
                       "src/a/m.clj" "(ns a.m)\n\n(defmacro twice [x] `[~x ~x])\n"
                       "src/a/my_u.cljc" "(ns a.my-u)\n\n(defn f [x] #?(:cljs (js/parseInt x) :clj :jvm))\n\n(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n"
                       "src/a/c.cljs" "(ns a.c\n  (:require [a.my-u :as u]\n            [clojure.string :as str])\n  (:require-macros [a.m :as m]))\n\n(defn- g [x] (m/twice (u/f x)))\n\n(defn through\n  [x]\n  ;; It is.\n  (u/boom x))\n"
                       "src/a/bad.cljs" "(ns a.bad)\n\n(defn h\n  []\n  ;; Is not.\n  (nope 1))\n"
                       "src/a/syntax.cljs" "(ns a.syntax)\n\n(defn h\n  []\n  ;; Is not.\n  (let [x] 1))\n"
                       "src/a/page.cljs" "(ns a.page)\n\n(def title (.-title js/document))\n"})
        c (change-of conn), db (clodolt/db conn)
        ev (fn [ns code & [opts]] (runtime/eval db c (merge {:ns ns :code code :platform :cljs} opts)))
        failed (fn [ns] (map (juxt :name :line) (:failed (runtime/eval db c {:ns ns :platform :cljs}))))
        asked (mapv (fn [f] (future (f)))
                    [#(ev "a.c" "(println \"hi\") [(g \"3\") ::u/x (str/upper-case \"a\") #?(:cljs :cljs :clj :clj)]")
                     #(ev "a.c" "(through 1)") #(failed nil) #(ev "a.c" "(let [x 1] (defn other [] x))")
                     #(ev "a.c" "(js/Promise.resolve 3)") #(ev "a.c" "(nope)") #(ev "a.c" "(while true)" {:timeout-ms 15000})
                     #(ev "a.c" "{:n 4 :t \"6\" :xs (range 200)}" {:pattern "{:n (?n :when even?) :t (?t :when #(= [6 6] (g %))) :xs [(?_ :skip 98) (?x* :take 2) ?_*]}"})
                     #(ev "a.c" "{:n 4}" {:pattern "{:n (?n :when odd?)}"}) #(ev "a.c" "(range)")
                     #(ev "a.c" "(print 123) 20" {:most-chars 2}) #(ev "a.c" "[1 2 3]" {:pattern "?x" :most-chars 5})])
        [value through all refused promise unknown late pulled unmatched endless most-2 most-5] (mapv deref asked)]
    (is (= {:value "[[3 3] :a.my-u/x \"A\" :cljs]" :out "hi\n" :loaded ["a.c" "a.my-u"] :again [] :platform :cljs} value))
    (is (= ["Boom" "{:x 1}" [["a.my-u/boom" 4] ["a.c/through" 4]]] ((juxt :message :data (comp (partial map (juxt :name :line)) :at)) (:thrown through))))
    (is (= #{["a.bad/h" 4] ["a.syntax/h" 4]} (set all)))
    (is (= [["a.page/title" 1]] (failed "a.page")) "there is no page")
    (is (:refused refused))
    (is (= "3" (:value promise)))
    (is (= "undeclared-var" (:type (:thrown unknown))))
    (is (= "timeout" (:type (:thrown late))))
    (is (= "{n 4, x (98 99), t \"6\"}" (:value pulled)) (pr-str pulled))
    (is (= ["[:n]" "4"] ((juxt :path :found) (:unmatched unmatched))) (pr-str unmatched))
    (is (= {:too-big {:value "[:sequential :int]"}} (select-keys endless [:value :too-big])))
    (is (= [["20" {:out ":string"}] [nil {:value "{x [:vector 3 :int]}"}]] (map (juxt :value :too-big) [most-2 most-5])))))

(deftest testing-in-node
  (let [conn (project "clodolt_node_tests"
                      {"deps.edn" "{:paths [\"src\"] :aliases {:cljs {:extra-deps {org.clojure/clojurescript {:mvn/version \"1.12.145\"} org.clojure/test.check {:mvn/version \"1.1.1\"}}}}}\n"
                       "src/a/h.cljc" "(ns a.h)\n\n(defn half {:examples {[4] 2, [\"x\"] js/isNaN}} [n] (/ n 2))\n\n(defn third {:examples {[3] {:n odd?}, [6] {:n odd?}}} [n] {:n (/ n 3)})\n\n(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n\n(defmacro made \"Its body is no ClojureScript.\" [x] (there/made x))\n"
                       "src/a/h_test.cljs" "(ns a.h-test\n  (:require [a.h :as h]\n            [cljs.test :refer-macros [deftest is testing async use-fixtures]]))\n\n(use-fixtures :each {:before #(println \"before\")})\n\n(def seen (atom 0))\n\n(deftest first-one (is (= 1 (swap! seen inc))))\n\n(deftest second-one (is (= 1 (swap! seen inc))))\n\n(deftest bad\n  ;; It is not.\n  (testing \"it\"\n    (is (= 1 (h/half 4)))))\n\n(deftest through (is (= 1 (h/boom 1))))\n\n(deftest later (async done (js/setTimeout (fn [] (is (= 1 2)) (done)) 10)))\n\n(deftest never (async done nil))\n\n(deftest forever (while true))\n\n(deftest ends (js/process.exit 0))\n\n(deftest astray (async done (js/setTimeout (fn [] (h/boom 2)) 10)))\n\n(deftest z-last (is true))\n"
                       "src/a/broken_test.cljs" "(ns a.broken-test\n  (:require [cljs.test :refer [deftest is]]))\n\n(deftest lost\n  ;; Is not.\n  (is (nope 1)))\n"
                       "src/a/page.cljs" "(ns a.page)\n\n(def title (.-title js/document))\n"
                       "src/a/page_test.cljs" "(ns a.page-test\n  (:require [a.page :as p]\n            [cljs.test :refer [deftest is]]))\n\n(deftest titled (is p/title))\n"
                       "src/a/fixed_test.cljs" "(ns a.fixed-test\n  (:require [cljs.test :refer [deftest is use-fixtures]]))\n\n(use-fixtures :each (fn [_] (throw (ex-info \"No\" {}))))\n\n(deftest fixed (is true))\n"
                       "src/a/made_up_test.cljs" "(ns a.made-up-test\n  (:require [clojure.test.check.clojure-test :refer [defspec]]\n            [clojure.test.check.generators :as gen]\n            [clojure.test.check.properties :as prop]))\n\n(defspec small 50\n  (prop/for-all [n gen/nat] (< n 5)))\n"})
        c (change-of conn)
        db (:db-after (clodolt/with (clodolt/db conn) [[:platforms nil {:change/id c :platform/name :cljs}]]))
        r (runtime/test-results db c {:limit-ms 1000 :impure true})
        by-name (into {} (map (juxt :name identity)) (:tests r))
        failure (comp first :failures by-name)]
    (is (= {"a.h/half" true "a.h/third" false "a.h-test/first-one" true "a.h-test/second-one" true "a.h-test/bad" false "a.h-test/through" false "a.h-test/later" false
            "a.h-test/never" false "a.h-test/forever" false "a.h-test/ends" false "a.h-test/astray" false "a.h-test/z-last" true
            "a.broken-test/lost" false "a.page-test/titled" false "a.fixed-test/fixed" false "a.made-up-test/small" false}
           (update-vals by-name :passed?)))
    (is (= {:arguments "[6]" :expected "{:n cljs.core/odd?}" :actual "{:n 2}" :path "[:n]" :found "2"} (failure "a.h/third")))
    (is (= {:message "it" :expected "(= 1 (h/half 4))" :actual "(not (= 1 2))" :line 3} (failure "a.h-test/bad")))
    (is (= "before\n" (:out (by-name "a.h-test/bad"))))
    (is (= [["a.h/boom" 4] ["a.h-test/through" 1]] (map (juxt :name :line) (:at (:thrown (failure "a.h-test/through"))))))
    (is (= "(not (= 1 2))" (:actual (failure "a.h-test/later"))) "waited for")
    (is (= [1000 1000] (map (comp :late by-name) ["a.h-test/never" "a.h-test/forever"])))
    (is (= ["ended" "Boom"] [(:type (:ended (by-name "a.h-test/ends"))) (:message (:ended (by-name "a.h-test/astray")))]))
    (is (= [["a.broken-test/lost" 3] ["a.page/title" 1]] (map (comp (juxt :name :line) :failed by-name) ["a.broken-test/lost" "a.page-test/titled"])))
    (is (= "Thrown by a fixture" (:message (failure "a.fixed-test/fixed"))))
    (is (int? (:seed (by-name "a.made-up-test/small"))))))

(deftest running-tests
  (let [files {"deps.edn" "{:paths [\"src\" \"test\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"} org.clojure/test.check {:mvn/version \"1.1.1\"}}}\n"
               "src/a/half.clj" "(ns a.half)\n\n(defn half\n  {:examples {[4] 2, [3] ratio?, [\"x\"] #(instance? ClassCastException %)}}\n  [n]\n  (/ n 2))\n\n(defn third {:examples {[3] {:n 2}}} [n] {:n (/ n 3)})\n"
               "test/a/half_test.clj" "(ns a.half-test\n  (:require [a.half :as h]\n            [clojure.test :refer [deftest is testing]]))\n\n(deftest good (println \"hi\") (is (= 1 (h/half 2))))\n\n(deftest bad\n  ;; It is not.\n  (testing \"it\"\n    (is (= 1 (h/half 4)))))\n\n(deftest forever (while (h/half 1)))\n\n(deftest world (is (slurp \"no-such-file\")))\n"
               "test/a/apart_test.cljc" "(ns a.apart-test\n  (:require [clojure.test :refer [deftest is]]))\n\n#?(:clj (deftest jvm (is (= 1 1)))\n   :cljs (deftest js (is (= 1 2))))\n"
               "test/a/made_up_test.clj" "(ns a.made-up-test\n  (:require [clojure.test.check.clojure-test :refer [defspec]]\n            [clojure.test.check.generators :as gen]\n            [clojure.test.check.properties :as prop]))\n\n(defspec small 50\n  (prop/for-all [n gen/nat] (< n 5)))\n"
               "test/a/fixed_test.clj" "(ns a.fixed-test\n  (:require [clojure.test :refer [deftest is use-fixtures]]))\n\n(use-fixtures :each (fn [_] (throw (ex-info \"No\" {}))))\n\n(deftest fixed (is true))\n"}
        conn (project "clodolt_runtime_test" files)
        c (change-of conn)
        db (clodolt/db conn)
        by-name (fn [r] (into {} (map (juxt :name #(dissoc % :name :in :file :platform))) (:tests r)))
        r (runtime/test-results db c {:limit-ms 2000 :fresh true})
        kept (fn [r] (update-vals (by-name r) (juxt :kept? :passed?)))]
    (is (= {"a.half/half" {:examples? true :kept? false :passed? true :assertions 3 :failures []}
            "a.half/third" {:examples? true :kept? false :passed? false :assertions 1 :failures [{:arguments "[3]" :expected "{:n 2}" :actual "{:n 1}" :path "[:n]" :found "1"}]}
            "a.half-test/good" {:kept? false :passed? true :assertions 1 :failures [] :out "hi\n"}
            "a.half-test/bad" {:kept? false :passed? false :assertions 1 :failures [{:message "it" :expected "(= 1 (h/half 4))" :actual "(not (= 1 2))" :line 3}]}
            "a.half-test/forever" {:kept? false :passed? false :late 2000}
            "a.made-up-test/small" {:kept? false :passed? false :assertions 1}
            "a.apart-test/jvm" {:kept? false :passed? true :assertions 1 :failures []}
            "a.fixed-test/fixed" {:kept? false :passed? false :assertions 1 :failures "Thrown by a fixture"}}
           (-> (by-name r) (update "a.half/half" dissoc :threw) (update-in ["a.fixed-test/fixed" :failures] (comp :message first)) (update "a.made-up-test/small" select-keys [:kept? :passed? :assertions]))))
    (is (int? (parse-long (str (:seed (get (by-name r) "a.made-up-test/small"))))) "what they were made up from is told")
    (is (= [["[\"x\"]" "java.lang.ClassCastException"]] (map (juxt :arguments :type) (:threw (get (by-name r) "a.half/half")))))
    (is (= ["a.half-test/world"] (map :name (:left r))))
    (is (= [#{:clj} ["a.apart-test/js"]] [(set (map :platform (:tests r))) (map :name (:nowhere r))]) "one for ClojureScript, which the project does not say it is for")
    (testing "is known the next time, for as long as what it reaches is the same"
      (let [only {:only ["a.half/half" "a.half/third" "a.half-test/good" "a.half-test/bad"]}
            unit (some #(when (= "third" (:name %)) (:unit %)) (vals (:vars (clodolt/graph db c))))
            edited (:db-after (clodolt/with db [[:definitions {:change/id c :definition/id unit} ;; no run before this one knows of it: results outlast the databases
                                                                                                           {:definition/code (str "(defn third {:examples {[3] {:n 1}}} [n] {:n (/ n 3) :run \"" (random-uuid) "\"})")}]]))]
        (is (= {"a.half/half" [true true] "a.half/third" [true false] "a.half-test/good" [true true] "a.half-test/bad" [true false]} (kept (runtime/test-results db c only))))
        (is (= {"a.half/half" [true true] "a.half/third" [false true] "a.half-test/good" [true true] "a.half-test/bad" [true false]} (kept (runtime/test-results edited c only))))))
    (is (= {"a.half-test/world" "java.io.FileNotFoundException"}
           (update-vals (by-name (runtime/test-results db c {:only ["a.half-test/world"] :impure true})) (comp :type :thrown first :failures))))))

;; ---------------------------------------------------------------------------
;; Offered by a server
(def ^:private dbname "clodolt_offered_test")

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- server
  "Project t, made anew of these files and `extra` ones, on a server given
  `collections`: ann is its admin, max a member, rita a
  reader. {:project connection :as (fn [user] connection to the server) :reg}."
  ([extra] (server extra runtime/collections))
  ([extra collections]
   (let
     [registry (str dbname "_registry")
      files
        (merge
          {"src/a/util.clj"
             "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
           "src/a/core.clj"
             "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
          extra)
      _ (project dbname files)
      _ (db/drop! registry)
      as (fn [user]
           (clodolt/connect {:registry registry
                             :user (who user)
                             :founder? (= "root" user)
                             :collections collections}))]
     (clodolt/transact
       (as "root")
       [[:registry nil
         {:project/name "t" :project/database dbname :project/admin "ann"}]])
     (let [t (clodolt/connect
               {:registry registry :project "t" :user (who "ann")})]
       (doseq [[user role] {"max" :member "rita" :reader}]
         (clodolt/transact t
                           [[:grants nil {:grant/user user :grant/role role}]]))
       {:as as
        :reg (:reg (as "root"))
        :project t}))))

(defn- puller
  "{role pattern inside the project} -> what it answers."
  [{:keys [as]}]
  (let [conns (into {}
                    (for [[role user]
                            {:admin "ann" :member "max" :reader "rita"}]
                      [role (as user)]))]
    (fn [m]
      (let [[role p] (first m)]
        (clodolt/pull (conns role) {:projects {:t p}})))))

(defn- code-of [r] (:code (first (:errors r))))

(def ^:private util-test
  "(ns a.util-test
  (:require [a.util :refer [helper]]
            [clojure.test :refer [deftest is]]))

(deftest helper-adds-one (is (= 2 (helper 1))))

(deftest helper-fails (is (= 3 (helper 1))))
")

(def ^:private run-command
  ["clojure" "-M" "-e"
   "(require 'clojure.test 'a.util-test) (let [r (clojure.test/run-tests 'a.util-test)] (shutdown-agents) (System/exit (if (clojure.test/successful? r) 0 1)))"])

(deftest offered
  (let [repo (server {"deps.edn" "{:paths [\"src\" \"test\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
                      "test/a/util_test.clj" util-test})
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        run {:change/id main :test/run? true :test/wait-ms 60000}
        ev {:change/id main :eval/ns "a.core" :eval/code "(run 1)"}]
    (testing "a reader runs nothing"
      (is (nil? ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))))
      (is (= [:forbidden :forbidden] (map code-of [(pull {:reader {:test-runs {run '?r}}}) (pull {:reader {:evals {ev '?r}}})]))))
    (registry/add-server-admin! (:reg repo) "ann")
    (is (= run-command (:test-command (clodolt/settings (:db-after (clodolt/transact (:project repo) [[:project {:project/name "t"} {:project/test-command run-command}]]))))))
    (let [tests (future ('r (pull {:member {:test-runs {run '?r}}})))
          r ('r (pull {:member {:evals {ev '?r}}}))]
      (is (m/validate runtime/evaluation r))
      (is (= ["2" main] ((juxt :eval/value :eval/change) r)))
      (is (= "2" (:eval/value ('r (clodolt/pull (clodolt/db (clodolt/connect {:registry ((:as repo) "max") :project "t" :user (who "max")})) {:evals {ev '?r}}))))
          "in process too, of the project itself")
      (is (= ["2" :bb] ((juxt :eval/value :eval/platform) ('r (pull {:member {:evals {(assoc ev :eval/platform :bb) '?r}}})))))
      (is (m/validate runtime/tests-run @tests))
      (is (= [:done false 1 {:tests 2 :assertions 2 :failures 1 :errors 0} ["a.util-test/helper-fails"]]
             ((juxt :test/state :test/passed? :test/exit :test/counts (comp (partial map :test/var) :test/failures)) @tests)))
      (is (= @tests ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))) "the run is kept for the commit"))
    (testing "results by test: to look runs nothing, and a reader may"
      (let [look (fn [role more] ('r (pull {role {:test-results {(merge {:change/id main} more) '?r}}})))
            asked {:result/run? true :result/fresh? true}
            r (look :member asked)]
        (is (m/validate runtime/results r))
        (is (= [false {:passed 1 :failed 1 :kept 0 :unknown 0 :left 0} ["a.util-test/helper-fails"]]
               ((juxt :result/passed? :result/counts (comp (partial map :result/name) :result/failed-tests)) r)))
        (is (= {:passed 1 :failed 1 :kept 2 :unknown 0 :left 0} (:result/counts (look :reader {}))))
        (is (= :forbidden (code-of (pull {:reader {:test-results {(merge {:change/id main} asked) '?r}}}))))))
    (is (= :invalid-mutation (code-of (pull {:member {:evals {{:change/id main :eval/code "1"} '?r}}}))))
    (is (nil? ('r (pull {:member {:evals {{:change/id "ffff"} '?r}}}))))))

(deftest not-offered
  (let [pull (puller (server {} nil))
        main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}})
                     ['c :change/id])]
    (doseq [k [:evals :test-results :test-runs]]
      (is (:errors (pull {:member {k {{:change/id main} '?r}}}))))))
