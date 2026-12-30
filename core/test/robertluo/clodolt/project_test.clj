(ns robertluo.clodolt.project-test
  "What a project is, with nothing but core: no git told about its files.
  Importing and exporting this repository is tested with git-interop."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.analysis :as analysis]
            [robertluo.clodolt.project :as project])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest a-folder-nothing-else-keeps
  (let [root (str (Files/createTempDirectory "clodolt-folder" (make-array FileAttribute 0)))]
    (doseq [path ["deps.edn" "src/a/core.clj" "docs/x.md" ".hidden/y.clj" ".env" ".clodolt/base.transit" ".cpcache/1.cp"]]
      (io/make-parents (io/file root path))
      (spit (io/file root path) ""))
    (is (= ["deps.edn" "docs/x.md" "src/a/core.clj"] (project/project-files root)) "all that is not hidden")
    (is (= [".env" "deps.edn" "docs/x.md" "src/a/core.clj"] (project/project-files root #{".env"} nil)))))

(deftest dependencies-are-known
  (let [root (str (Files/createTempDirectory "clodolt-deps" (make-array FileAttribute 0)))
        files {"deps.edn" "{:paths [\"src\"]}"
               "src/a/core.clj" "(ns a.core)\n\n(defn run [x] x)\n"
               "part/deps.edn" "{:aliases {:build {:deps {org.clojure/test.check {:mvn/version \"1.1.3\"}}}}}"
               "part/build.clj" "(ns build (:require [clojure.test.check :as c] [clojure.test.check.clojure-test :as t]))\n"
               "gone/deps.edn" "{:deps {no.such/library {:local/root \"nowhere\"}}}"}
        _ (doseq [[path text] files] (io/make-parents (io/file root path)) (spit (io/file root path) text))
        {:keys [externals unread]} ((project/known root) (for [[p t] files] {:path p :text t}) false)]
    (is (= {:macro? true} (get externals "clojure.test.check.clojure-test/defspec")) "a library's macro, of an alias of a part")
    (is (= {:macro? false} (get externals "clojure.test.check/quick-check")) "a library's function")
    (is (not (contains? externals "a.core/run")) "the project's own vars are not external")
    (is (= ["gone/deps.edn (clojure -Spath)"] (map #(re-find #"^[^:]+" %) unread)) "what cannot be told is told of")))

(deftest two-versions-of-a-library
  (let [version (fn [text] (let [dir (str (Files/createTempDirectory "clodolt-lib" (make-array FileAttribute 0)))] (spit (io/file dir "l.clj") (str "(ns l)\n" text)) dir))
        [a b] [(version "(defmacro m [x] x)\n(defn f [x] x)") (version "(defn m [x] x)\n(defn f [x] x)")]]
    (is (= {"l/m" {:macro? true} "l/f" {:macro? false}} (analysis/external-vars [a b]) (analysis/external-vars [b a])) "a macro in one is taken for one")))
