(ns robertluo.clodolt.runtime.kept-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.runtime.kept :as kept]))

(defn- p [n & {:as more}] (merge {:process n :home "/h" :base :b :key ["db" "x"] :ns "a"} more))
(def ^:private spec {:home "/h" :base :b :key ["db" "x"] :ns "a"})
(defn- fit [ps & [alive?]] (:process (kept/fit ps (or alive? any?) spec)))

(deftest the-one-that-fits
  (is (= 1 (fit [(p 1) (p 2 :ns "b") (p 3 :key ["db" "y"])])) "for the same change and namespace")
  (is (= 2 (fit [(p 2 :ns "b") (p 3 :key ["db" "y"])])) "for the same change")
  (is (= 3 (fit [(p 1 :key ["db" "z"]) (p 3 :key ["db" "y"])])) "the last used")
  (is (= 1 (fit [(p 1) (p 2)] (comp #{1} :process))) "that is alive")
  (is (nil? (fit [(p 1 :home "/i") (p 2 :base :c) (p 3 :key ["other" "x"])])) "of the same project and what is no namespace of it")
  (is (= [nil 2] [(fit [(p 1 :at "web")]) (:process (kept/fit [(p 1) (p 2 :at "web")] any? (assoc spec :at "web")))]) "and directory in it")
  (is (= [["db" "x"] ["db" "y"]] ((juxt :key :was) (kept/fit [(p 3 :key ["db" "y"])] any? spec))) "it goes on for what is asked"))

(deftest the-only-one-of-its-kind-stays-longest
  (let [out (fn [n & ps] (map :process (kept/surplus (vec ps) n)))]
    (is (= [2] (out 4 (p 1 :base :dear) (p 2) (p 3) (p 4) (p 5))) "after four at once of another kind")
    (is (= [2 3 4] (out 2 (p 1 :base :dear) (p 2) (p 3) (p 4) (p 5))))
    (is (= [2] (out 3 (p 1 :base :dear) (p 2 :key ["db" "x"]) (p 3 :key ["db" "y"]) (p 4 :key ["db" "z"]))) "changes of one kind share")
    (is (= [1] (out 3 (p 1) (p 2 :base :c) (p 3 :at "web") (p 4 :home "/i"))) "all of their own kind: the longest unused")
    (is (= [1 2] (out 2 (p 1) (p 2 :base :c) (p 3 :base :d) (p 4))) "one that is the last of its kind by then is as any other")))

(deftest those-let-go
  (let [ps [(p 1 :used 10) (p 2 :used 50) (p 3 :used 90)] ids (partial map :process)]
    (is (= [2] (ids (kept/without ps [{:process 1} {:process 3}]))))
    (is (= ps (kept/without ps nil)))
    (is (= [1] (ids (kept/unused ps 100 50))))
    (is (= [[1] []] (map ids [(kept/surplus ps 2) (kept/surplus ps 3)])))
    (is (= [[1 2 3 4] 100] ((juxt ids (comp :used last)) (kept/back ps (p 4) 100))))))
