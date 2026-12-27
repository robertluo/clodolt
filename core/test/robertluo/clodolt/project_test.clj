(ns robertluo.clodolt.project-test
  "What a project is, with nothing but core: no git told about its files.
  Importing and exporting this repository is tested with git-interop."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.project :as project])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest a-folder-nothing-else-keeps
  (let [root (str (Files/createTempDirectory "clodolt-folder" (make-array FileAttribute 0)))]
    (doseq [path ["deps.edn" "src/a/core.clj" "docs/x.md" ".hidden/y.clj" ".env" ".clodolt/base.transit" ".cpcache/1.cp"]]
      (io/make-parents (io/file root path))
      (spit (io/file root path) ""))
    (is (= ["deps.edn" "docs/x.md" "src/a/core.clj"] (project/project-files root)) "all that is not hidden")
    (is (= [".env" "deps.edn" "docs/x.md" "src/a/core.clj"] (project/project-files root #{".env"})))))

(deftest dependencies-are-known
  (let
    [root (str (Files/createTempDirectory "clodolt-deps"
                                          (make-array FileAttribute 0)))
     _ (doseq
         [[path text]
            {"deps.edn"
               "{:paths [\"src\"] :deps {org.clojure/test.check {:mvn/version \"1.1.3\"}}}"
             "src/a/core.clj" "(ns a.core)\n\n(defn run [x] x)\n"}]
         (io/make-parents (io/file root path))
         (spit (io/file root path) text))
     ex (project/externals root)]
    (is (= {:macro? true} (get ex "clojure.test.check.clojure-test/defspec"))
        "a library macro")
    (is (= {:macro? false} (get ex "clojure.test.check/quick-check"))
        "a library function")
    (is (not (contains? ex "a.core/run"))
        "the project's own vars are not external")))
