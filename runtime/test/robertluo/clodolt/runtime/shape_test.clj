(ns robertluo.clodolt.runtime.shape-test
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [robertluo.clodolt.runtime.shape :as shape]))

(def ^:private change {:change/id "x" :change/commit "c"})
(def ^:private id (random-uuid))
(defn- told [r] (let [a (shape/evaluated change r)] (is (m/validate shape/evaluation a)) (dissoc a :eval/change :eval/commit)))

(deftest what-is-asked
  (is (= {:ns "a" :code "1" :fresh nil} (shape/options {:change/id "x" :eval/ns "a" :eval/code "1"})))
  (is (= {:ns nil :code nil :fresh true :timeout-ms 5} (shape/options {:eval/fresh? true :eval/timeout-ms 5})))
  (is (= [true false false] (map #(m/validate shape/evaluation-asked (merge {:change/id "x"} %)) [{} {:eval/code ""} {:other 1}])))
  (is (= [true false] (map #(m/validate shape/tests-asked (merge {:change/id "x"} %)) [{:test/run? true} {:test/wait-ms -1}]))))

(deftest what-is-answered
  (is (= {:eval/change "x" :eval/commit "c" :eval/value "2"} (shape/evaluated change {:value "2"})))
  (is (= #:eval{:value "2" :out "" :loaded ["a"] :again [] :restarted "Why"} (told {:value "2" :out "" :loaded ["a"] :again [] :restarted "Why"})))
  (is (= #:eval{:failed [#:eval{:name "a/f" :unit id :line 4 :message "M" :type "T"} #:eval{:name "a" :message "N"}]}
         (told {:failed [{:name "a/f" :id id :kind :def :line 4 :message "M" :type "T"} {:name "a" :message "N" :at []}]})))
  (is (= #:eval{:thrown #:eval{:message "M" :type "T" :data "{}" :at [#:eval{:name "a/f" :unit id :line 1}]}}
         (told {:thrown {:message "M" :type "T" :data "{}" :at [{:name "a/f" :id id :line 1}]}}))))
