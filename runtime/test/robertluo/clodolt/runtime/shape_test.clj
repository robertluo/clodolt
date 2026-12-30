(ns robertluo.clodolt.runtime.shape-test
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [robertluo.clodolt.runtime.shape :as shape]))

(def ^:private change {:change/id "x" :change/commit "c"})
(def ^:private id (random-uuid))
(defn- told [r] (let [a (shape/evaluated change (assoc r :platform :clj))] (is (m/validate shape/evaluation a)) (dissoc a :eval/change :eval/commit :eval/platform)))

(deftest what-is-asked
  (is (= {:ns "a" :code "1" :fresh nil} (shape/options {:change/id "x" :eval/ns "a" :eval/code "1"})))
  (is (= {:ns nil :code nil :fresh true :timeout-ms 5} (shape/options {:eval/fresh? true :eval/timeout-ms 5})))
  (is (= 9 (:most-chars (shape/options {:eval/most-chars 9}))))
  (is (= :bb (:platform (shape/options {:eval/platform :bb}))))
  (is (= [{:platform :clj} {:ns "a" :code "1" :platform :bb}] (map #(shape/checked % #{:clj :bb}) [{} {:ns "a" :code "1" :platform :bb}])))
  (is (= ["Code is evaluated in a namespace: give :ns" "No platform :cljr: there are :bb, :clj"]
         (map #(try (shape/checked % #{:clj :bb}) (catch clojure.lang.ExceptionInfo e (ex-message e))) [{:code "1"} {:platform :cljr}])))
  (is (= "?x" (:pattern (shape/options {:eval/ns "a" :eval/code "1" :eval/pattern "?x"}))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"give :code" (shape/checked {:pattern "?x"} #{:clj})))
  (is (= [true false false] (map #(m/validate shape/evaluation-asked (merge {:change/id "x"} %)) [{} {:eval/code ""} {:other 1}])))
  (is (= [true false] (map #(m/validate shape/tests-asked (merge {:change/id "x"} %)) [{:test/run? true} {:test/wait-ms -1}]))))

(deftest what-is-answered
  (is (= {:eval/change "x" :eval/commit "c" :eval/value "2" :eval/platform :bb} (shape/evaluated change {:value "2" :platform :bb})))
  (is (= #:eval{:value "2" :out "" :loaded ["a"] :again [] :restarted "Why"} (told {:value "2" :out "" :loaded ["a"] :again [] :restarted "Why"})))
  (is (= #:eval{:too-big #:eval{:value "[:vector 9 :int]" :out ":string"}} (told {:too-big {:value "[:vector 9 :int]" :out ":string"}})))
  (is (= #:eval{:unmatched #:eval{:message "M" :path "[:a]" :found "1"}} (told {:unmatched {:message "M" :path "[:a]" :found "1"}})))
  (is (= #:eval{:failed [#:eval{:name "a/f" :unit id :line 4 :message "M" :type "T"} #:eval{:name "a" :message "N"}]}
         (told {:failed [{:name "a/f" :id id :kind :def :line 4 :message "M" :type "T"} {:name "a" :message "N" :at []}]})))
  (is (= #:eval{:thrown #:eval{:message "M" :type "T" :data "{}" :at [#:eval{:name "a/f" :unit id :line 1}]}}
         (told {:thrown {:message "M" :type "T" :data "{}" :at [{:name "a/f" :id id :line 1}]}}))))

(deftest results-of-tests
  (let [change {:change/id "c" :change/commit "k"}
        id (random-uuid)
        thrown {:message "M" :type "T" :data "{}" :at [{:name "a/g" :id id :line 2}]}
        test-of (fn [nm m] (merge {:in {:definition/id id} :name nm :file "a.clj" :kept? false} m))
        answer {:tests [(test-of "a/f" {:passed? true :examples? true :kept? true :assertions 1 :failures [] :threw [{:arguments "[0]" :type "T" :message "M"}]})
                        (test-of "a/g" {:passed? false :assertions 2 :failures [{:message "It" :expected "1" :thrown thrown} {:arguments "[1]" :expected "1" :actual "{:a 2}" :path "[:a]" :found "2"}] :seed 4 :out "x"})
                        (test-of "a/h" {:passed? false :failed {:id id :name "a/x" :kind :def :line 1 :message "M" :type "T" :data "no"}})
                        (test-of "a/i" {:passed? false :platform :clj :late 5}) (test-of "a/j" {:passed? false :ended thrown}) (test-of "a/k" {:passed? false :absent true :impure [{:name "a/x"}]})]
                :left [(test-of "a/w" {})] :unknown [(test-of "a/u" {})] :nowhere [{:in {:definition/id id} :name "a/n" :file "a.cljs"}] :unpinned ["l/l"]}
        r (shape/resulted change answer)]
    (is (nil? (m/explain shape/results r)))
    (is (= [{:result/in {:definition/id id} :result/name "a/n" :result/file "a.cljs"}] (:result/nowhere r)))
    (is (= [nil nil :clj nil nil] (map :result/platform (:result/failed-tests r)))) 
    (is (= {:passed 1 :failed 5 :kept 1 :unknown 1 :left 1} (:result/counts r)))
    (is (= {:result/in {:definition/id id} :result/name "a/h" :result/file "a.clj" :result/kept? false
            :result/failed {:result/unit id :result/name "a/x" :result/line 1 :result/message "M" :result/type "T"}}
           (second (:result/failed-tests r))))
    (is (= [{:result/name "a/g" :result/unit id :result/line 2}] (get-in r [:result/failed-tests 0 :result/failures 0 :result/thrown :result/at])))
    (is (= [{:result/name "a/f" :result/arguments "[0]" :result/type "T" :result/message "M"}] (:result/threw r)))
    (is (= [false nil true false] (map (comp :result/passed? (partial shape/resulted change))
                                       [answer {:tests [] :unknown [1]} {:tests [{:passed? true}]} {:tests [{:passed? false}] :unknown []}]))))
  (let [change {:change/id "c" :change/commit "k"}, t (fn [p more] (merge {:in {} :name "a/f" :file "a.cljc" :platform p :kept? false :passed? true} more))
        r (shape/resulted change {:tests [(t :clj {:kept? true}) (t :cljs {:passed? false :absent true})] :unknown [(t :bb {})] :left [(t :cljs {})] :ignored [:cljr]})]
    (is (nil? (m/explain shape/results r)))
    (is (= {:clj {:passed 1 :failed 0 :kept 1 :unknown 0 :left 0} :cljs {:passed 0 :failed 1 :kept 0 :unknown 0 :left 1} :bb {:passed 0 :failed 0 :kept 0 :unknown 1 :left 0}} (:result/by-platform r)))
    (is (= [:cljr] (:result/ignored r)))
    (is (not (contains? (shape/resulted change {:tests [(t :clj {})] :unknown [(t :clj {})]}) :result/by-platform)) "nothing more is said of one"))
  (is (= {:run? false :fresh false} (shape/results-options {:change/id "c" :result/fresh? true})) "to look runs nothing")
  (is (= {:run? true :fresh true :only ["a/f"] :limit-ms 5} (shape/results-options {:result/run? true :result/fresh? true :result/only ["a/f"] :result/limit-ms 5})))
  (is (= {:run? true :fresh false :platform :bb} (shape/results-options {:result/run? true :result/platform :bb})))
  (is (= [{} {:platform :bb}] (map shape/results-checked [{} {:platform :bb}])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No platform :jolt: there are :bb, :clj, :cljs" (shape/results-checked {:platform :jolt}))))
