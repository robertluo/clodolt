(ns robertluo.clodolt.git-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.git :as git])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest what-git-says
  (is (= ["a b" "c/d"] (git/paths "a b\u0000c/d\u0000")))
  (is (= [] (git/paths ""))))

(deftest what-git-is-to-leave-alone
  (is (= ".clodolt/\n" (git/excluding nil) (git/excluding "")))
  (is (= "/out\n.clodolt/\n" (git/excluding "/out\n") (git/excluding "/out")))
  (is (= "/x.clodolt/\n.clodolt/\n" (git/excluding "/x.clodolt/\n")))
  (is (nil? (git/excluding "/out\n.clodolt/\n")) "once"))

(deftest outside-git
  (let [dir (str (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0)))]
    (is (nil? (git/files dir)))
    (git/exclude-view! dir)
    (is (empty? (.list (io/file dir))) "nothing is written")))
