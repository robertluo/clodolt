(ns robertluo.clodolt.runtime.loader.rules-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [robertluo.clodolt.runtime.loader.rules :as rules]))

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
  (is (= ["abc" "ab…"] [(rules/cut "abc" 3) (rules/cut "abc" 2)]))
  (is (str/ends-with? (rules/printed (range)) " 199 ...)")))

(deftest what-there-is
  (is (= {:code {"/a" 1 "/c" 3} :loaded [] :failed {} :done [] :broken {} :needs {"a" #{}} :vars {1 2}}
         (rules/asked {:code {"/a" 1 "/b" 2} :loaded ["x"] :failed {"/a" 1} :done [1] :broken {"a" 1} :vars {1 2}} {:code {"/b" nil "/c" 3} :needs {"a" #{}}})))
  (is (= ["/x/y" "/a/my_b/y" "/a/y"] [(rules/absolute 'a.b "/x/y") (rules/absolute 'a.my-b.c "y") (rules/absolute 'a.b "y")]))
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
      'extend-type '(extend-type String Object)))
  (is (= {:refused "Nothing is defined here (defn): write it to the graph, where eval finds it"} (rules/refused 'defn)))
  (is (= ["b" "a"] (rules/named-namespaces code '[(b/x a/y) [b/z c/d :a/k]]))))
