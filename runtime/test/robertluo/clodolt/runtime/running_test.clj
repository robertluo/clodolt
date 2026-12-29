(ns robertluo.clodolt.runtime.running-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [robertluo.clodolt.runtime.running :as running]))

(deftest examples-hold
  (doseq [v [#'running/begun #'running/ended #'running/to-end]]
    (is (= [] (:failures (examples/result @v (fn [t] {:type "" :message (ex-message t)}) (:examples (meta v))))))))
