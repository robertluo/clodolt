(ns robertluo.clodolt.view-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.unit :as unit]
            [robertluo.clodolt.view :as view]))

(defn- check [text]
  (let [units (unit/parse text)
        rendered (view/render units)]
    {:roundtrip (= units (unit/parse rendered))
     :stable (= rendered (view/render (unit/parse rendered)))}))

(deftest corpus-roundtrip
  (let [sources (corpus/sources)
        results (for [[name text] sources]
                  (assoc (try (check text)
                              (catch Exception e {:error (ex-message e)}))
                         :name name))]
    (is (< 100 (count sources)) "corpus found")
    (doseq [{:keys [name roundtrip stable error]} results]
      (testing name
        (is (nil? error))
        (when-not error
          (is roundtrip "parse -> render -> parse yields the same units")
          (is stable "rendering is idempotent"))))))
