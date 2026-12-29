(ns robertluo.clodolt.prose-test
  "Text that names code."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.prose :as prose]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.prose)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(defn- graph
  "One of these vars, by the full name, the names being ids too; those of `libraries` are no one's."
  [libraries & names]
  (let [parts (map #(str/split % #"/" 2) names)]
    {:namespaces (into {} (for [[n] parts] [n {:id n :name n :external? (contains? libraries n)}]))
     :vars (into {} (for [[n v] parts :when v] [(str n "/" v) {:id (str n "/" v) :ns n :name v}]))}))

(deftest names-are-found-and-written
  (let [g (graph #{"clojure.string"} "a.b.util/helper" "a.b.util//" "c.tool/helper" "d.tool/other" "main/run" "clojure.string/join")
        find (prose/finder g), name-of (prose/namer g)]
    (doseq [[s l] {"a.b.util/helper" {:var/id "a.b.util/helper"}
                   "util/helper" {:var/id "a.b.util/helper" :short 1}
                   "b.util/helper" {:var/id "a.b.util/helper" :short 2}
                   "util//" {:var/id "a.b.util//" :short 1}
                   "main/run" {:var/id "main/run"}
                   "a.b.util" {:ns/id "a.b.util"}}]
      (is (= [l s] [(find s) (name-of l)])))
    (doseq [[s why] {"tool/helper" "two end so" "util" "for short, a namespace is a word" "main" "so is one of one part" "util/nothing" "no such var"
                     "clojure.string/join" "a library's" "string/join" "a library's" "/" "" "a/" "" "/a" "" "helper" "bare" "til/helper" "no part" "a b/c" ""}]
      (is (nil? (find s)) (str s ": " why)))
    (testing "short, unless that names another too"
      (is (= ["b.util/helper" "util/helper"]
             [((prose/namer (graph #{} "a.b.util/helper" "x.util/other")) {:var/id "a.b.util/helper" :short 1})
              ((prose/namer (graph #{"x.util"} "a.b.util/helper" "x.util/other")) {:var/id "a.b.util/helper" :short 1})]))
      (is (= "a.util/helper" ((prose/namer (graph #{} "a.util/helper" "util/other")) {:var/id "a.util/helper" :short 1})))
      (is (nil? ((prose/finder (graph #{} "a.util/helper" "util/other")) "util/helper"))))
    (testing "what is gone has the name it had"
      (is (= ["util/helper" "?"] (map (prose/namer (graph #{} "a.b.util/other") g) [{:var/id "a.b.util/helper" :short 1} {:var/id "never"}]))))))

(deftest a-text-comes-back
  (let [g (graph #{} "a.util/f" "b.util/g" "c.x/h")
        t "# On `x/h`\n\nSee `a.util/f`, ``a `c.x/h` b`` and `util/f`, `c.x`.\n\n```\n`c.x/h`\n```\n\\`c.x/h` and `f`\n"
        linked (prose/linked (prose/finder g) t)]
    (is (= [{:var/id "c.x/h"} {:var/id "a.util/f"} {:ns/id "c.x"}] (prose/links linked)))
    (is (= t (prose/spelled (prose/namer g) linked)))
    (is (= linked (prose/linked (prose/finder g) linked)))
    (is (= linked (prose/made (prose/told (prose/namer g) linked))))))
