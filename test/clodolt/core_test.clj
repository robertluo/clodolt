(ns clodolt.core-test
  (:require [clojure.test :refer [deftest is]]
            [clodolt.core :as core]))

(deftest top-level-forms-test
  (is (= ["(ns a.b)" "(defn f [x] (inc x))"]
         (core/top-level-forms "(ns a.b)\n\n(defn f [x] (inc x))\n"))))
