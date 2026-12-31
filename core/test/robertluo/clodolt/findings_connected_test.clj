(ns robertluo.clodolt.findings-connected-test
  "That what is told of changes comes from a database, by the API: stale uses,
  what is affected, what decisions are against; and a move. Makes anew database
  clodolt_findings_test."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.graphs :as graphs]))

(deftest told-of-a-project
  (let [conn (files/project "clodolt_findings_test"
                            {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                             "src/a/text.clj" "(ns a.text)\n\n(defn shout [x] (str x \"!\"))\n"
                             "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})
        g (clodolt/graph (clodolt/db conn) "main")
        helper (graphs/unit-id g "a.util" "helper")
        {{:keys [a b m]} :tempids}
        (clodolt/transact conn [[:changes nil {:change/id :a :change/parents ["main"]}]
                                (graphs/code :a helper "(defn helper [x y] (+ x y))")
                                [:changes nil {:change/id :b :change/parents ["main"]}]
                                [:definitions nil {:change/id :b :definition/file "src/a/core.clj" :definition/code "(defn twice [x] (u/helper (u/helper x)))"}]
                                [:decisions nil {:change/id :b :decision/name "r" :decision/why "" :decision/about [{:var/id (graphs/var-id g "a.util" "helper")}]
                                                 :decision/where '[(uses ?unit ?v) (named ?v "helper")]
                                                 :decision/passes '[{"a.clj" [(ns a) (defn helper []) (defn f [] (helper))]}]}]
                                [:changes nil {:change/id :m :change/parents [:a :b]}]])
        db (clodolt/db conn)
        ask (fn [k q] ('x (clodolt/pull db {k {q '?x}})))
        valid? (fn [s x] (m/validate (schema/schema s) x))]
    (testing "stale uses"
      (let [[s :as all] (ask :stale-uses {:change/id m})]
        (is (valid? ::schema/stale-use s))
        (is (= ["a.core/twice" b] ((juxt :stale/name :stale/side) s)))
        (is (= all (ask :stale-uses {:change/id a :change/with b})))
        (is (= [] (ask :stale-uses {:change/id a})))
        (is (= [m] (map :change (clodolt/stale-uses db))))
        (is (= (clodolt/stale-uses db m) (clodolt/stale-uses db a b)))))
    (testing "what is affected"
      (let [r (ask :affected {:change/id a})]
        (is (valid? ::schema/affected r))
        (is (= [["a.util/helper"]] (map :affected/uses (:affected/direct r))))
        (is (= r (ask :affected {:change/id a :diff/base (:change/id (clodolt/change db "main"))})))
        (is (nil? (ask :affected {:change/id a :diff/base "kzkzkzkzkz"})))
        (is (some #{[:projects :p :affected {:change/id a}]} (reads/changed-paths "p" {:changes [[(str "clodolt/change/" a) nil "c"]]})))))
    (testing "what decisions are against"
      (let [[v :as vs] (ask :violations {:change/id b})]
        (is (valid? ::schema/violation v))
        (is (= ["a.core/twice"] (map :violation/item (:violation/found v))))
        (is (= "it finds a/f in example 1 of :passes" (:violation/error v)))
        (is (= vs (ask :violations {:change/id b :diff/base (:change/id (clodolt/change db "main"))})))
        (is (= 2 (count (:violation/found (first (ask :violations {:change/id b :diff/base nil}))))))
        (is (= ["r"] (map :name (clodolt/violations db b)) (map :name (clodolt/violations db nil b))))
        (is (valid? ::schema/decision (ask :decisions {:change/id b :decision/name "r"})))))
    (testing "what its tests reach"
      (is (every? #(and (:key %) (seq (:reaches %))) (clodolt/tests db a)))
      (is (= [] (clodolt/libraries db a))))
    (testing "a move is one write, refused once what it was computed from has changed"
      (let [effects (clodolt/move db a "a.util/helper" "a.text")]
        (is (= [[:definitions {:definition/file "src/a/text.clj"}]] (map (juxt first peek) effects)))
        (is (= (graphs/var-id g "a.util" "helper") (graphs/var-id (clodolt/graph (:db-after (clodolt/with db effects)) a) "a.text" "helper")))
        (clodolt/transact conn [[:changes {:change/id a} {:change/description "Other"}]])
        (is (= :conflict (try (clodolt/transact conn effects) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))
