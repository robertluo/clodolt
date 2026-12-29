(ns robertluo.clodolt.working-copy-test
  "What a view keeps of what it was taken from: as text and back."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.working-copy :as working-copy]))

(deftest what-is-written-is-what-is-read
  (doseq [[args expected] (:examples (meta #'working-copy/decoded))]
    (is (= expected (apply working-copy/decoded args))))
  (let [x {:a [nil true "é\n" \c :k/w 's/y 1 1.5 2N 3M #uuid "00000000-0000-0000-0000-000000000001" #inst "2026-12-29"]
           :b #{{[1] '(f (g) [x])}} "s" {}}
        back (working-copy/decoded (working-copy/encoded x))]
    (is (= x back))
    (is (list? (first (vals (first (:b back))))) "no lazy seq"))
  (is (= [-1 0 127] (vec (:bytes (working-copy/decoded (working-copy/encoded {:bytes (byte-array [-1 0 127])})))))))
