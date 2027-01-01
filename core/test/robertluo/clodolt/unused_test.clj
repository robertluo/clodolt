(ns robertluo.clodolt.unused-test
  "What nothing uses."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.unused :as unused]))

(defn- told [xs] (into {} (map (juxt :name #(dissoc % :in :name :file))) xs))
(defn- of
  "What is unused in namespace a.b of `forms`, with `files` beside it."
  [files & forms]
  (told (unused/unused (graphs/graph (assoc files "src/a/b.clj" (str "(ns a.b)\n\n" (str/join "\n\n" forms) "\n"))))))

(deftest what-nothing-uses
  (is (= {"a.b/g" {}} (of {} "(defn f [] 1)" "(defn g [] (f))" "(defn -main [] (f))")))
  (is (= {"a.b/f" {:private? true :by ["a.b/g"]} "a.b/g" {}} (of {} "(defn- f [] 1)" "(defn g [] (f))")) "nor what only that uses")
  (is (= {"a.b/f" {:by ["a.b/g"]} "a.b/g" {:by ["a.b/f"]}} (of {} "(declare g)" "(defn f [] (g))" "(defn g [] (f))")) "or each other")
  (is (= {"a.b/g" {}} (of {} "(defn f [] 1)" "(declare g)" "(defn -main [] (f))" "(defn g [] 1)")) "to declare it is no use, wherever that stands")
  (is (= {"a.b/f" {}} (of {} "(defn f [n] (f (dec n)))" "(comment (f 1))")) "itself, and what never runs, do not count")
  (let [g (graphs/graph {"src/a/b.clj" "(ns a.b)\n\n(defn f [] 1)\n"})]
    (is (= [{:in {:definition/id (graphs/unit-id g "a.b" "f")} :name "a.b/f" :file "src/a/b.clj"}] (unused/unused g))))
  (is (= [] (unused/unused (graphs/graph {})))))

(deftest what-runs-by-itself
  (is (= {"a.b/g" {}} (of {} "(defn f [] 1)" "(defn g [] 2)" "(println (f))")) "a form beside a definition is no use of that")
  (is (= {} (of {"deps.edn" "{:aliases {:x {:exec-fn a.b/f}}}\n"} "(defn f [] 1)")) "data names it")
  (is (= {} (of {} "(defn ^:export f [] 1)")))
  (is (= {"a.b/f" {}} (of {"src/a/c.clj" "(ns a.c (:require [a.b :as b :refer [f]]))\n"} "(defn f [] 1)")) "to refer to it is no use")
  (is (= {} (of {"src/a/c.clj" "(ns a.c (:require [a.b :as b]))\n\n(defn -main [] (requiring-resolve 'a.b/f))\n"} "(defn f [] 1)")) "a name in a quoted form may be one"))

(deftest what-answers-for-another
  (testing "methods are used with their multimethod"
    (is (= {} (of {} "(defn f [] 1)" "(defmulti m :k)" "(defmethod m :a [_] (f))" "(defn -main [] (m {}))")))
    (is (= {"a.b/m" {} "a.b/f" {:by ["a.b/m"]}} (of {} "(defn f [] 1)" "(defmulti m :k)" "(defmethod m :a [_] (f))"))))
  (is (= {} (of {} "(defn f [] 1)" "(defmethod print-method String [_ _] (f))")) "one of a library's is")
  (testing "extensions with their protocol"
    (is (= {} (of {} "(defn f [] 1)" "(defprotocol P (p [x]))" "(extend-type String P (p [_] (f)))" "(defn -main [] (p \"\"))")))
    (is (= #{"a.b/P" "a.b/f"} (set (keys (of {} "(defn f [] 1)" "(defprotocol P (p [x]))" "(extend-type String P (p [_] (f)))")))))
    (is (= {} (of {} "(defn f [] 1)" "(extend-protocol clojure.core.protocols/Datafiable String (datafy [_] (f)))"))))
  (is (= {} (of {} "(defrecord R [])" "(defn -main [] (->R))"))))

(deftest what-only-tests-use
  (let [test-text "(ns a.b-test\n  (:require [a.b :as b]\n            [a.help :as h]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (= (h/used) (b/f))))\n"
        files {"test/a/b_test.clj" test-text "test/a/help.clj" "(ns a.help)\n\n(defn used [] 1)\n\n(defn not-used [] 1)\n"}]
    (is (= {"a.b/f" {:tested? true} "a.b/g" {} "a.help/not-used" {}} (of files "(defn f [] 1)" "(defn g [] 1)")) "and what is there for tests, when they do not")
    (is (= {"a.b/f" {:tested? true}} (dissoc (of {} "(defn f {:examples {[1] 1}} [x] x)") "none")) "its examples are a test")))

(deftest what-a-view-uses
  (let [g (graphs/graph {"src/a/b.clj" "(ns a.b)\n\n(defn draw [data ui] data)\n\n(def asks {})\n"})
        view {:entity/id (random-uuid) :view/name "V" :view/draw {:var/id (graphs/var-id g "a.b" "draw")}}
        with (assoc g :kinds {:views {:name :views :attributes {:view/name {:type :string} :view/draw {:type [:ref :var/id]}}}}
                      :entities {:views {(:entity/id view) view}})]
    (is (= ["a.b/asks" "a.b/draw"] (map :name (unused/unused g))))
    (is (= ["a.b/asks"] (map :name (unused/unused with))))))

(deftest what-was-used-before
  (let [files {"src/a/b.clj" "(ns a.b)\n\n(defn old [] 1)\n\n(defn f [] 1)\n\n(defn -main [] (f))\n"}
        g (graphs/graph files)
        since (fn [from to] (map :name (unused/unused g (:graph (sync/reconcile g (graphs/graph (update files "src/a/b.clj" str/replace from to)))))))]
    (is (= [] (since "[] 1)" "[] 2)")))
    (is (= ["a.b/f"] (since "(f)" "2")) "its last use is gone")
    (is (= ["a.b/new"] (since "(defn f" "(defn new [] 1)\n\n(defn f")))))
