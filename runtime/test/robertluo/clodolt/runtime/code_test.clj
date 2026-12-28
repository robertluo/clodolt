(ns robertluo.clodolt.runtime.code-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.graphs-test :as graphs]))

(deftest where-code-is-found
  (is (= [true true true false false false false]
         (map (partial code/wanted? :clj ["src" "src/more"]) ["src/a.clj" "src/a.cljc" "src/more/b.clj" "src/a.cljs" "srcs/a.clj" "test/a.clj" "src/a.edn"])))
  (let [u {:id 1 :text "x"}
        by (code/by-path ["src" "src/more"] [{:path "src/a/my_b.clj" :ns "a.my-b" :units [u {:id 2 :conflict? true}]}
                                             {:path "src/a/my_b.cljc" :ns "no" :units []} {:path "src/more/c.cljc" :ns "c" :units []}])]
    (is (= ["/a/my_b" "/c"] (sort (keys by))) "by the nearest root")
    (is (= ["a.my-b" "a/my_b.clj"] ((juxt :ns :file) (by "/a/my_b"))) "the .clj before the .cljc")
    (is (= [nil "It is in conflict: resolve that first"] (map :refused (:units (by "/a/my_b")))))
    (is (= ["a.my-b" "c"] (code/all-in by nil) (code/all-in by "c")))
    (is (= :not-found (try (code/all-in by "d") (catch Exception e (:type (ex-data e))))))))

(deftest what-a-process-is-of
  (let [files {"deps.edn" "{:paths [\"src\"]}" "src/a.clj" "(ns a)\n(def x 1)\n" "conf.edn" "{:run a/x}" "logo" "abc" "go.sh" "abc"}
        base #(code/base (graphs/graph (merge files %)))
        same (base {})]
    (is (= #{"deps.edn" "conf.edn" "logo" "go.sh"} (code/beside same)))
    (is (not= (get-in same [1 "logo"]) (get-in same [1 "go.sh"])) "whether it may be run counts")
    (is (not= same (base {"logo" "abd"})))
    (is (not= same (base {"conf.edn" "{:run a/y}"})))
    (is (= ["/h" #{"deps.edn"}] (update (code/deps-key "/h" same) 1 (comp set keys))))
    (is (= #{"bb.edn" "x/deps.edn"} (set (keys (second (code/deps-key nil [{"bb.edn" 1 "x/deps.edn" 1 "a.edn" 1 "mydeps.edn" 1} {}]))))))))

(deftest a-classpath-in-another-directory
  (let [made (code/anywhere ["/tmp/r1/src" "/private/tmp/r1/res" "/m2/x.jar" "rel"] ["/tmp/r1" "/private/tmp/r1" "/tmp/r1"])]
    (is (= ["<dir>/src" "<dir>/res" "/m2/x.jar" "rel"] made))
    (is (= ["/tmp/r2/src" "/tmp/r2/res" "/m2/x.jar" "rel"] (code/in-place made "/tmp/r2"))))
  (is (= ["src" "a/res"] (code/roots "/t/r" ["/t/r/src" "/t/r" "/m2/x.jar" "/t/r2/src" "/t/r/a/res"])))
  (is (= {1 1 :k 2} (code/remember {1 1} :k 2)))
  (is (= {:k 2} (code/remember (zipmap (range 17) (range)) :k 2))))
