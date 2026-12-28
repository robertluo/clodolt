(ns robertluo.clodolt.runtime.loader.rules-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [robertluo.clodolt.runtime.loader.rules :as rules]
            [robertluo.clodolt.runtime.loader.tell :as tell]))

(def ^:private unit {:id 1 :name "a/f" :kind :def})
(def ^:private code {"/a" {:ns "a" :units [unit {:id 2 :name "a/g"}]} "/b" {:ns "b" :units []}})

(deftest failures
  (let [cause (ArithmeticException. "Divide") t (ex-info "Syntax" {:clojure.error/line 4} cause)
        f (rules/unit-failure unit t)]
    (is (= {:id 1 :name "a/f" :kind :def :type "java.lang.ArithmeticException" :line 4 :message "Divide"} (rules/failed code "b" f)))
    (is (identical? f (rules/unit-failure {:id 2} (ex-info "Outer" {} f))) "a namespace fails when one it requires does")
    (is (= {:name "b" :message "Divide" :type "java.lang.ArithmeticException"} (dissoc (rules/failed code "b" t) :at)))
    (is (= "class java.lang.Exception" (ex-message (rules/unit-failure unit (Exception.))))))
  (is (= [true false] (map rules/restart? [(rules/restart "Why") (Exception. "No")])))
  (is (nil? (rules/circle ["a" "b"] "c")))
  (is (= ["Namespaces depend on each other in a circle: b -> c -> b" "b"] ((juxt ex-message (comp :name ex-data)) (rules/circle ["a" "b" "c"] "b")))))

(deftest what-was-thrown
  (is (= [{:name "a/f" :id 1 :line 4} {:name "a/g" :id 2 :line 9} {:name "a/f" :id 1 :line 5}]
         (rules/where code [["a/f" 4] ["a/f" 3] ["core.clj" 1] ["a/g" 9] ["a/f" 5]])) "a function once, by its first frame")
  (is (= 20 (count (rules/where code (take 50 (cycle [["a/f" 1] ["a/g" 1]]))))))
  (is (= {:message "M" :type "clojure.lang.ExceptionInfo" :at [] :data "{:x 1}"} (rules/thrown code (RuntimeException. "Outer" (ex-info "M" {:x 1})))))
  (is (= "{:x 1}" (:data (rules/thrown code (ex-info "M" {:x 1 ::rules/failure true})))))
  (is (str/ends-with? (tell/printed (range)) " 199 ...)")))

(deftest what-there-is
  (is (= {:code {"/a" 1 "/c" 3} :loaded [] :failed {} :done [] :broken {} :needs {"a" #{}} :vars {1 2}}
         (rules/asked {:code {"/a" 1 "/b" 2} :loaded ["x"] :failed {"/a" 1} :done [1] :broken {"a" 1} :vars {1 2}} {:code {"/b" nil "/c" 3} :needs {"a" #{}}})))
  (is (= #{"a" "b" "c"} (rules/needed {"a" #{"b"} "b" #{"c" "a"} "d" #{"a"}} "a")))
  (is (= [:t nil] (map (partial rules/broken-in {:broken {"b" :t} :needs {"a" #{"b"}}}) ["a" "c"])))
  (is (= "a" (:ns (rules/space-of code "a")))))

(deftest what-a-unit-defines
  (let [m {:x 1} before {'a m 'b m}]
    (is (= #{'b 'c} (rules/defined before {'a m 'b (hash-map :x 1) 'c m}))))
  (is (= {:vars {1 #{'a 'map}} :shadows {1 '(map)} :settings {1 [true]}}
         (rules/noted {} 1 #{'a 'map} {'a 0 'map 0} {'a {}} [true])) "map stood for another's")
  (is (= {1 nil} (:shadows (rules/noted {} 1 #{'a} {'a 0} nil []))) "a unit that makes the namespace shadows nothing")
  (let [units [{:id 1 :text "(map f)"} {:id 2 :text "(def map 1)"} {:id 3 :text "(map 1)"}]]
    (is (= ['map nil nil] (map (partial rules/shadowed {2 ['map]} units) [#{1} #{2} #{3}])))))

(deftest what-is-otherwise
  (let [v {:arglists '([x])}
        why (fn [m] (rules/otherwise "a" (merge {:before {'f v} :after {'f v} :names {} :had #{'f} :vars #{'f}} m)))
        compiled "What uses a/f is compiled otherwise now", gone "a/f is not defined where it was"]
    (is (nil? (why {})))
    (is (nil? (why {:after {'f {:arglists '([x y]) :doc "D"}}})) "arguments and words are found by the var")
    (are [m] (= compiled (why {:after {'f (merge v m)}}))
      {:macro true} {:dynamic true} {:private true} {:const true} {:tag 'long} {:arglists '([^long x])} {:arglists '(^long [x])} {:inline identity})
    (is (= compiled (why {:before {'f {:const true}} :after {'f {:const true}}})) "a constant is in the code that uses it")
    (is (= "map was something else in a" (why {:names {'map 1} :vars #{'map} :after {'map v}})))
    (is (= gone (why {:vars #{}})))
    (is (= gone (why {:after {'f (assoc v :declared true)}})))
    (is (nil? (why {:before {'f (assoc v :declared true)} :after {'f (assoc v :declared true)}})))
    (is (nil? (why {:vars #{} :after {}})) "one that is no more")))

(deftest an-ns-form-again
  (is (nil? (rules/renamed "a" {'x 1} {'x 1 'y 2} {'l 1} {'m 1})))
  (is (nil? (rules/renamed "a" {'x 1} {} {} {})) "a var no longer referred to")
  (is (= "x is something else in a" (rules/renamed "a" {'x 1} {'x 2} {} {}) (rules/renamed "a" {'x String} {} {} {})))
  (is (= "The alias l is of another namespace in a" (rules/renamed "a" {} {} {'l 1} {'l 2})))
  (is (= ['x] (rules/to-unmap {'x 1 'String String} {'String String})))
  (let [why (fn [ids nm] (rules/kept-elsewhere #{'map} {1 #{'f} 2 #{'g}} [{:id 1} {:id 2}] ids "a" nm))]
    (is (= [nil nil] [(why #{1} "f") (why #{} "h")]))
    (is (= "a/f is not defined where it was" (why #{2} "f")))
    (is (= "a/map is not defined where it was" (why #{} "map")))))

(deftest what-would-define
  (let [defines #(rules/definition-in (fn [s] (let [v (resolve s)] (when (var? v) (symbol v)))) macroexpand-1 %)]
    (are [d form] (= d (defines form))
      nil '(+ 1 2)
      nil ''(def x 1)
      nil '[(inc 1) {:a 1}]
      'def '(def x 1)
      'defn '(let [x 1] (defn f [] x))
      'defmethod '(defmethod kind :b [_] 1)
      'declare '(when true (defrecord R []))
      'intern '{:a [(intern 'a 'b)]}
      'extend-type '(extend-type String Object))))

(defn- told [events] (tell/told (partial rules/thrown code) :line events))

(deftest tests-that-are-run
  (is (= [{:n 1} {:n 2 :late 5}] (rules/up-to-late #(cond-> {:n %} (= 2 %) (assoc :late 5)) [1 2 3])))
  (is (= {:passed? true :assertions 2 :failures []} (told [{:type :begin-test-var} {:type :pass} {:type :pass :message "It"} {:type :end-test-var}])))
  (is (= {:passed? false :assertions 3
          :failures [{:message "outer inner It" :expected "(= 1 2)" :actual "(not (= 1 2))" :line 4}
                     {:expected "x" :thrown {:message "M" :type "java.lang.Exception" :at []}}]}
         (told [{:type :pass} {:type :fail :message "It" :about ["inner" "outer"] :expected '(= 1 2) :actual '(not (= 1 2)) :line 4}
                           {:type :error :expected 'x :actual (doto (Exception. "M") (.setStackTrace (make-array StackTraceElement 0))) :line 9}])))
  (is (= [7 8 nil] (map (comp :seed told list)
                        [{:type :pass :message {:seed 7}} {:type :fail :expected {:result true} :actual {:seed 8}} {:type :pass :message "seed"}]))))

(deftest thrown-around-a-test
  (is (= [false 1 "Thrown by a fixture" "M"]
         ((juxt :passed? :assertions (comp :message first :failures) (comp :message :thrown first :failures)) (told [(tell/by-fixture (Exception. "M"))])))))

(deftest what-defines-by-what-names-stand-for
  (let [expansions '{(defn f [x] x) (def f (fn [x] x)), (mine 1) (let [a 1] (def b a)), (twice (+ 1 2)) (do (+ 1 2) (+ 1 2))}
        in (partial rules/definition-in #(when ('#{defn alter-var-root defmethod map} %) (symbol "clojure.core" (name %))) #(get expansions % %))]
    (is (= '[def defn mine alter-var-root defmethod deftype* def]
           (map in '[(def x 1) (defn f [x] x) (mine 1) (alter-var-root v f) [1 {:a (defmethod m :b [] 1)}] (deftype* T) (do (+ 1 2) (def y 1))]))
        "by the name it was written with")
    (is (= [nil nil nil nil nil nil] (map in '[(+ 1 2) (twice (+ 1 2)) '(def x 1) x (map f xs) {:def def}]))))
  (is (= {:refused "Nothing is defined here (defn): write it to the graph, where eval finds it"} (rules/refused 'defn)))
  (is (= ["b" "a"] (rules/named-namespaces code '[(b/x a/y) [b/z c/d :a/k]]))))

(deftest what-is-not-compiled
  (is (= {:message "M" :type "T" :frames [["/a.cljs" 4 true]]}
         (rules/not-compiled [{:message "failed compiling" :type "E" :data {:file "/b.cljs"}} {:type "E" :data {:clojure.error/source "/a.cljs" :clojure.error/line 4}} {:message "M" :type "T" :data {:x 1}}]))
      "what the innermost says, where one that knows does")
  (is (= {:message "M" :type "T" :frames [["/a.cljs" 4 true]]} (rules/not-compiled [{:message "O" :type "O" :data {:file "/o" :line 1}} {:message "M" :type "T" :data {:file "/a.cljs" :line 4}}])))
  (is (= {:message "T" :type "T" :frames []} (rules/not-compiled [{:type "T" :data {}}])))
  (let [w (fn [type ns & locals] (rules/warning type "M" ns "/a.cljs" 4 (zipmap locals (repeat {}))))]
    (is (= [{:ns "a" :message "M" :type "undeclared-var" :frames [["/a.cljs" 4 true]]}]
           (rules/unresolved ["a" "b"] [(w :undeclared-ns "a" 'x '&form) (w :undeclared-var "a" 'x) (w :fn-arity "a") (w :undeclared-var "lib")])))))
