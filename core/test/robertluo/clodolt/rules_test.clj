(ns robertluo.clodolt.rules-test
  "What a rule may be. What one finds is Datalog's: `store-test` asks some."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.rules :as rules]))

(deftest nothing-else-is-called
  (doseq [bad '[[] [(slurp ?unit)] [[(clojure.core/slurp "x") ?unit]] [[(clojure.core/eval ?unit)]] [(uses ?unit)]
                    [[?unit :db/ident ?x]] [(not (uses ?unit ?v))] [[?unit ?a ?x]] [(uses ?u ?v)] [(or)]
                    [(or (uses ?unit ?v) [(eval 1)])] [(uses ?unit ?v) (not [(eval 1)])] [(or-join [?unit] [(eval ?unit)])]
                    [(uses ?unit (slurp "x"))] [(uses ?unit ?v) (and (private ?v))]
                    [(or (and (uses ?unit ?v) [(eval 1)]) (test ?unit))] [(or (uses ?unit ?v) (test ?unit))]]]
    (is (= :invalid-mutation (try (rules/check bad) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))) (pr-str bad)))
  (doseq [good '[[(uses ?unit ?v)] [(or-join [?unit] (and (uses ?unit ?v) (private ?v)) (test ?unit))] [[?ns :ns/name "a"] (not (external ?ns))]]]
    (is (= good (rules/check good))))
  (is (thrown? clojure.lang.ExceptionInfo (rules/found (fn [& _] (throw (Error. "asked"))) {} '[[(slurp ?unit)]])) "nor when one runs: it may come from elsewhere"))

(deftest what-is-asked
  (let [g (graphs/graph {"src/a/util.clj" "(ns a.util)\n(defn helper [x] (inc x))\n(defn- inner [x] x)\n(def ^:private secret 1)\n(def ^{:private true} hidden 2)\n(def ^{:private false} open 3)\n"})
        [asked answer] [(atom nil) #{[:u1 :v1] [:u2 :v2]}]]
    (is (= #{"inner" "secret" "hidden"} (set (map #(get-in g [:vars % :name]) (rules/privates g)))))
    (let [g (graphs/graph {"a/b.cljc" "(ns a.b)\n(defn- f [] 1)\n#?(:clj (defn g [] 1) :cljs (defn- h [] 2))\n#?(:clj (def ^:private i 1))\n"})]
      (is (= #{"f" "h" "i"} (set (map #(get-in g [:vars % :name]) (rules/privates g)))) "in a conditional, each for itself"))
    (is (= [{:unit/id :u1 :var/id :v1} {:unit/id :u2 :var/id :v2}]
           (sort-by :unit/id (rules/found (fn [q rules] (reset! asked [q rules]) answer) g '[(uses ?unit ?var)]))))
    (is (= '[?unit--id ?var--id] (:find (first @asked))))
    (is (some #{'[?unit :unit/pos _]} (:where (first @asked))) "one in a file")))
