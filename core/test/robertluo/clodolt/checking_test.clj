(ns robertluo.clodolt.checking-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.checking :as checking]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.checking)), [args expected] (:examples (meta v))
          :let [is-so (if (fn? expected) expected #(= expected %))]]
    (is (is-so (apply @v args)) (str v " " args))))

(deftest of-too-many-the-failed-go
  (let [jobs (into {:on {:over 1}} (for [i (range 600)] [i {:error "x"}]))]
    (is (= {:on {:over 1} :new {:over 2}} (checking/with-job jobs :new {:over 2})))))
