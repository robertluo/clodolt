(ns robertluo.clodolt.clojure.libraries-test
  "What the examples in `libraries` do not say."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.libraries :as libraries]))

(deftest what-tells-the-classpath
  (is (= ["clojure" "-Spath"] (libraries/classpath-command {})))
  (is (= ["clojure" "-Spath" "-A:dev:test"]
         (libraries/classpath-command {:aliases {:test {:extra-paths ["test"]} :dev {:extra-deps {'x/y {}}} :run {:main-opts []}
                                                 :alone {:extra-paths ["x"] :replace-deps {}} :odd {:extra-paths [:more]}}}))))

(deftest what-cannot-be-told
  (let [failed {:command ["clojure" "-Spath"] :exit 1 :err "No"}]
    (is (thrown-with-msg? Exception #"clojure -Spath failed: No" (libraries/answered [(assoc failed :own? true)] ":")) "the project's own")
    (is (= {:entries [] :unread ["web/deps.edn (clojure -Spath): No"]} (libraries/answered [(assoc failed :dir "web")] ":")) "a part's")))
