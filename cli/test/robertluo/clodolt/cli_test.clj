(ns robertluo.clodolt.cli-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.cli :as cli]))

(deftest command-line
  (is (= 2 (first (cli/run []))))
  (is (= 2 (first (cli/run ["import"]))))
  (is (= 2 (first (cli/run ["export" "x" "--branch"]))))
  (is (= 2 (first (cli/run ["describe" "x" "-m"]))) "an option without its value")
  (is (= 2 (first (cli/run ["describe" "x"]))) "describe needs -m")
  (is (= 0 (first (cli/run ["op" "log" "--limit" "1"]))) "an option with its value"))
