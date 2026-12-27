(ns robertluo.clodolt.affected-test
  "What a change affects. Makes anew database clodolt_affected_test."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.files :as files]))

(def ^:private dbname "clodolt_affected_test")

(def ^:private sources
  {"deps.edn" "{:paths [\"src\" \"test\"]}\n"
   "NOTES" "notes\n"
   "src/a/util.clj" "(ns a.util)\n\n(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))\n\n(defn lone [{:keys [a]} & more] [a more])\n\n(defn again [n] (when (pos? n) (again (dec n))))\n"
   "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n\n(defn start [x] (run x))\n\n(defn stop [] nil)\n"
   "src/a/shape.clj" "(ns a.shape)\n\n(defprotocol Shape\n  (area [this])\n  (edge [this]))\n\n(defrecord Square [side]\n  Shape\n  (area [_] (* side side))\n  (edge [_] side))\n\n(defn paint [s] (area s))\n\n(defmulti named :kind)\n\n(defmethod named :a [_] \"a\")\n\n(defn label [x] (named x))\n"
   "test/a/core_test.clj" "(ns a.core-test\n  (:require [a.core :as c]\n            [clojure.test :refer [deftest is]]))\n\n(deftest starts (is (= 2 (c/start 1))))\n"
   "test/a/shape_test.clj" "(ns a.shape-test\n  (:require [a.shape :as s]\n            [clojure.test :refer [deftest is]]))\n\n(defn fixture [f] (s/label {:kind :a}) (f))\n\n(deftest paints (is (= 4 (s/paint (s/->Square 2)))))\n"})

(defn- names [xs] (set (map :name xs)))
(defn- hows [r] (into {} (map (juxt :name :how)) (:changed r)))

(deftest what-a-change-affects
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        main (:change/id (clodolt/change db "main"))
        var-id (fn [ns nm] (:var/id ('v (clodolt/pull db {:vars {{:change/id main :var/ns ns :var/name nm} '?v}}))))
        unit-of (fn [ns nm] (let [v (var-id ns nm)]
                              (:id (some #(when (and (= v (:var %)) (= :def (:kind %))) %) (vals (:units (clodolt/graph db "main")))))))
        ;; what the change made of main by these edits affects: nothing is written
        after (fn [& edits]
                (let [{:keys [db-after tempids]} (clodolt/with db (into [[:changes nil {:change/id :x :change/parents ["main"]}]] edits))]
                  (clodolt/affected db-after (:x tempids))))
        code (fn [ns nm text] [:definitions {:change/id :x :definition/id (unit-of ns nm)} {:definition/code text}])]
    (testing "nothing, when nothing is done"
      (is (= {:changed [] :direct [] :reached [] :tests []} (after))))
    (testing "a body reaches who uses it, and who uses that"
      (let [r (after (code "a.util" "helper" "(defn helper\n  \"Helps.\"\n  [x]\n  (+ 1 x))"))]
        (is (= {"a.util/helper" #{:body}} (hows r)))
        (is (= [["a.core/run" "src/a/core.clj" ["a.util/helper"]]] (map (juxt :name :file :uses) (:direct r))))
        (is (= #{"a.core/start" "a.core-test/starts"} (names (:reached r))))
        (is (= ["a.core-test"] (:tests r)))
        (is (= {:definition/id (unit-of "a.core" "run")} (:in (first (:direct r)))) "`pull` finds it by :in")))
    (testing "arguments are what callers must pass"
      (is (= #{:arguments} (get (hows (after (code "a.util" "helper" "(defn helper [x y] (+ x y))"))) "a.util/helper")))
      (is (= #{:arguments} (get (hows (after (code "a.util" "helper" "(defn helper ([x] (inc x)) ([x y] (+ x y)))"))) "a.util/helper")))
      (is (= #{:body} (get (hows (after (code "a.util" "helper" "(defn helper [n] (inc n))"))) "a.util/helper")) "not what they are called")
      (is (= #{:arguments} (get (hows (after (code "a.util" "lone" "(defn lone [{:keys [b]} & more] [b more])"))) "a.util/lone")))
      (is (= #{:arguments} (get (hows (after (code "a.util" "lone" "(defn lone [{:keys [a]} more] [a more])"))) "a.util/lone")))
      (is (= #{:arguments} (get (hows (after (code "a.shape" "Shape" "(defprotocol Shape\n  (area [this unit])\n  (edge [this]))"))) "a.shape/Shape"))))
    (testing "how it reads, and a name, reach nothing"
      (let [r (after (code "a.util" "helper" ";; Yes.\n(defn helper\n  \"Helps a lot.\"\n  [x]\n  (inc x))"))]
        (is (= {"a.util/helper" #{:text}} (hows r)))
        (is (= [[] [] []] ((juxt :direct :reached :tests) r))))
      (let [r (after [:vars {:change/id :x :var/id (var-id "a.util" "helper")} {:var/name "assist"}])]
        (is (= {"a.util/assist" #{:renamed}} (hows r)))
        (is (= [[] [] []] ((juxt :direct :reached :tests) r)))))
    (testing "what uses only itself is not said to depend on itself"
      (is (= [] (:direct (after (code "a.util" "again" "(defn again [n] (when (pos? n) (again (- n 1))))"))))))
    (testing "what is new, and what is gone, but by who used it"
      (let [r (after [:definitions nil {:definition/id :d :change/id :x :definition/file "src/a/core.clj" :definition/code "(defn other [] (stop))"}]
                     (code "a.core" "start" "(defn start [x] (other) x)")
                     [:definitions {:change/id :x :definition/id (unit-of "a.core" "run")} nil])]
        (is (= {"a.core/other" #{:added} "a.core/start" #{:body} "a.core/run" #{:removed}} (hows r)))
        (is (= #{"a.core-test/starts"} (names (:direct r))))
        (is (= ["a.core-test"] (:tests r)))))
    (testing "a record's method reaches who calls the protocol's"
      (let [r (after (code "a.shape" "Square" "(defrecord Square [side]\n  Shape\n  (area [_] (* 2 side))\n  (edge [_] side))"))]
        (is (= {"a.shape/Square" #{:body}} (hows r)))
        (is (= #{"a.shape/paint" "a.shape-test/paints"} (names (:direct r))))
        (is (= ["a.shape-test"] (:tests r)))))
    (testing "a multimethod's method who calls it; a namespace's fixture its tests"
      (let [method (some #(when (= :method (:kind %)) (:id %)) (vals (:units (clodolt/graph db "main"))))
            r (after [:methods {:change/id :x :method/id method} {:method/code "(defmethod named :a [_] \"A\")"}])]
        (is (= {"a.shape/named" #{:body}} (hows r)))
        (is (= #{"a.shape/label"} (names (:direct r))))
        (is (= #{"a.shape-test/fixture"} (names (:reached r))))
        (is (= ["a.shape-test"] (:tests r)))))
    (testing "another file is told, and nothing said to depend on it"
      (let [r (after [:assets {:change/id :x :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}])]
        (is (= [{:in {:asset/path "NOTES"} :name "NOTES" :file "NOTES" :how #{:body}}] (:changed r)))
        (is (= [] (:direct r)))))
    (testing "the first change adds everything, and tests it"
      (let [r (clodolt/affected db "main")]
        (is (every? #{#{:added}} (map :how (:changed r))))
        (is (= ["a.core-test" "a.shape-test"] (:tests r)))))
    (testing "between any two"
      (let [r (affected/affected (clodolt/graph db "main") (clodolt/graph db "main"))]
        (is (= {:changed [] :direct [] :reached [] :tests []} r (clodolt/affected db "main" "main")))))
    (testing "over the API"
      (let [x (get-in (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]
                                              (code "a.util" "helper" "(defn helper [x y] (+ x y))")]) [:tempids :x])
            now (clodolt/db conn)
            ask (fn [q] ('a (clodolt/pull now {:affected {q '?a}})))
            a (ask {:change/id x})]
        (is (m/validate (schema/schema ::schema/affected) a))
        (is (= [[:arguments]] (map :affected/how (:affected/changed a))))
        (is (= [["a.util/helper"]] (map :affected/uses (:affected/direct a))))
        (is (= ["a.core-test"] (:affected/tests a)))
        (is (= a (ask {:change/id x :diff/base main})))
        (is (nil? (ask {:change/id x :diff/base "kzkzkzkzkz"})))
        (is (some #{[:projects :p :affected {:change/id x}]}
                  (api/changed-paths "p" {:changes [[(str "clodolt/change/" x) nil "c"]]})) "and told when it changes")))))
