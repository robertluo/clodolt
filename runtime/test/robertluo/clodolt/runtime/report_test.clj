(ns robertluo.clodolt.runtime.report-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.report :as report]))

(def ^:private output "
Running tests in #{\"test\"}

Testing a.core-test

FAIL in (adds) (core_test.clj:7)
adding
small numbers
expected: (= 3 (add 1 1))
  actual: (not (= 3 2))

ERROR in (throws) (core_test.clj:12)
expected: (= 1 (boom))
  actual: java.lang.ArithmeticException: Divide by zero
 at a.core$boom.invokeStatic (core.clj:4)

Testing a.util-test

Ran 5 tests containing 9 assertions.
1 failures, 1 errors.
")

(deftest reading-what-clojure-test-printed
  (let [{:test/keys [counts failures]} (report/read-report output)]
    (is (= {:tests 5 :assertions 9 :failures 1 :errors 1} counts))
    (is (= [{:test/var "a.core-test/adds" :test/kind :fail :test/file "core_test.clj" :test/line 7
             :test/message "adding\nsmall numbers" :test/expected "(= 3 (add 1 1))" :test/actual "(not (= 3 2))"}
            {:test/var "a.core-test/throws" :test/kind :error :test/file "core_test.clj" :test/line 12
             :test/expected "(= 1 (boom))"
             :test/actual "java.lang.ArithmeticException: Divide by zero\n at a.core$boom.invokeStatic (core.clj:4)"}]
           failures)))
  (testing "output that is not clojure.test's"
    (is (= {:test/counts nil :test/failures []} (report/read-report "Compiling…\nSyntax error")))))

(deftest the-command-names-the-namespaces
  (is (= ["clojure" "-X:test"] (report/command report/default-command [])))
  (is (= ["clojure" "-X:test" ":nses" "[a.b c.d]"] (report/command report/default-command ["a.b" "c.d"]))))

(deftest what-a-run-came-to
  (let [passed "Ran 1 tests containing 1 assertions.\n0 failures, 0 errors.\n"
        passed? (fn [exit out] (:test/passed? (report/result {:exit exit :output out} 30)))]
    (is (= {:test/exit 0 :test/passed? true :test/failures [] :test/output passed :test/counts {:tests 1 :assertions 1 :failures 0 :errors 0}}
           (report/result {:exit 0 :output passed} 30)))
    (is (= [true false false false] [(passed? 0 "Fine") (passed? 1 "Fine") (passed? 1 passed) (passed? 0 output)]))
    (testing "one that was stopped"
      (is (= {:test/exit -1 :test/passed? false :test/failures [] :test/output "x\nStopped after 30 minutes"} (report/result {:output "x"} 30))))
    (testing "of much output the end is kept"
      (let [o (:test/output (report/result {:exit 0 :output (str (apply str (repeat 30000 "a")) "z")} 30))]
        (is (= [20001 "…a" "az"] [(count o) (subs o 0 2) (subs o 19999)])))))
  (is (= {:test/passed? false :test/error "Bad"} (report/failed (Exception. "Bad"))))
  (is (= {:test/passed? false :test/error "java.lang.Exception"} (report/failed (Exception.)))))

(deftest what-is-told-of-a-run
  (let [change {:change/id "x" :change/commit "c"} at #inst "2026-01-01" then #inst "2026-01-02"
        run {:test/change "x" :test/commit "c" :test/namespaces ["a"] :test/started at}]
    (is (= (assoc run :test/state :running) (report/entity change ["a"] at nil)))
    (is (= (assoc run :test/state :done :test/finished then :test/exit 0) (report/entity change ["a"] at {:finished then :result {:test/exit 0}})))))

(deftest who-may-start-one
  (is (nil? (report/refusal "p" :member "/d")))
  (is (= :forbidden (first (report/refusal "p" :reader "/d"))))
  (let [[type message] (report/refusal "p" :admin nil)]
    (is (= :not-found type))
    (is (str/includes? message "Project p has no directory"))))

(deftest runs-kept
  (is (= {:k 1} (report/with-run {} :k 1) (report/with-run {:k 1} :k 2)) "the first asked for is the one that runs")
  (let [many (zipmap (range 257) (range))]
    (is (= {:k 1} (report/with-run many :k 1)))
    (is (= many (report/with-run many 3 :new)))
    (is (= 257 (count (report/with-run (dissoc many 0) :k 1))))))
