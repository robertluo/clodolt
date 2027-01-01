(ns robertluo.clodolt.clojure.analysis-test
  "What libraries define."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.analysis :as analysis])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest two-versions-of-a-library
  (let [version (fn [text] (let [dir (str (Files/createTempDirectory "clodolt-lib" (make-array FileAttribute 0)))] (spit (io/file dir "l.clj") (str "(ns l)\n" text)) dir))
        [a b] [(version "(defmacro m [x] x)\n(defn f [x] x)") (version "(defn m [x] x)\n(defn f [x] x)")]]
    (is (= {"l/m" {:macro? true} "l/f" {:macro? false}} (analysis/external-vars [a b]) (analysis/external-vars [b a])) "a macro in one is taken for one")))
