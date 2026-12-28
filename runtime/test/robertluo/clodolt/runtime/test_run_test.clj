(ns robertluo.clodolt.runtime.test-run-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.directory :as directory]
            [robertluo.clodolt.runtime.test-run :as test-run])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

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
  (let [{:test/keys [counts failures]} (test-run/read-report output)]
    (is (= {:tests 5 :assertions 9 :failures 1 :errors 1} counts))
    (is (= [{:test/var "a.core-test/adds" :test/kind :fail :test/file "core_test.clj" :test/line 7
             :test/message "adding\nsmall numbers" :test/expected "(= 3 (add 1 1))" :test/actual "(not (= 3 2))"}
            {:test/var "a.core-test/throws" :test/kind :error :test/file "core_test.clj" :test/line 12
             :test/expected "(= 1 (boom))"
             :test/actual "java.lang.ArithmeticException: Divide by zero\n at a.core$boom.invokeStatic (core.clj:4)"}]
           failures)))
  (testing "output that is not clojure.test's"
    (is (= {:test/counts nil :test/failures []} (test-run/read-report "Compiling…\nSyntax error")))))

(deftest a-run-directory-resolves-deps-as-the-project-does
  (let [dir (.toFile (Files/createTempDirectory "clodolt-run-test" (make-array FileAttribute 0)))
        _ (.mkdirs (io/file dir "modules/inner"))
        text "{:deps {other/lib {:local/root \"../other\"} inner/lib {:local/root \"modules/inner\"} x/y {:mvn/version \"1\"}}}"
        deps (edn/read-string (directory/rewrite-deps text "/home/p/proj" dir))]
    (is (= "/home/p/other" (get-in deps [:deps 'other/lib :local/root])) "what the run lacks: beside the project")
    (is (= "modules/inner" (get-in deps [:deps 'inner/lib :local/root])) "what it holds: its own")
    (is (nil? (directory/rewrite-deps "{:deps {x/y {:mvn/version \"1\"}}}" "/home/p/proj" dir)) "nothing to change")))

(deftest the-command-names-the-namespaces
  (is (= ["clojure" "-X:test"] (test-run/command test-run/default-command [])))
  (is (= ["clojure" "-X:test" ":nses" "[a.b c.d]"] (test-run/command test-run/default-command ["a.b" "c.d"]))))
