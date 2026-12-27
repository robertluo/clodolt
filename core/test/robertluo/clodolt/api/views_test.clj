(ns robertluo.clodolt.api.views-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.api.views :as views]))

(deftest a-view-of-what-is-gone-is-refused
  (let [s {:heads {"main" "c1" "b" "c2"} :commits {"c1" {:commit "c1" :change "k"} "c2" {:commit "c2" :change "k"}}}]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is gone" (views/synced {} s {:change "l"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"divergent" (views/synced {} s {:change "k"})))))
