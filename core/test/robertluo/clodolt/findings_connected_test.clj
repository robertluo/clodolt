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

(deftest a-check-is-asked
  (files/project "clodolt_checks_test" {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"})
  (let [known (atom {})
        names (fn [db c] (set (filter #{"helper" "good"} (map :name (vals (:vars (clodolt/graph db c)))))))
        conn (clodolt/connect {:database "clodolt_checks_test" :checks {:names {:known (fn [db c] (get @known (names db c)))}}})
        put (fn [parent file code & more]
              (get-in (clodolt/transact conn (into [[:changes nil {:change/id :c :change/parents [parent]}]
                                                    [:definitions nil {:change/id :c :definition/file file :definition/code code}]] more))
                      [:tempids :c]))
        c (put "main" "src/a/util.clj" "(defn good [] 1)" [:decisions nil {:change/id :c :decision/name "named" :decision/check :names :decision/enforced? true}])
        move (fn [] (try (clodolt/transact conn [[:branches {:branch/name "main"} {:branch/change c}]]) :moved
                         (catch clojure.lang.ExceptionInfo e (map (juxt :state (comp #(map :name %) :found)) (:violations (ex-data e))))))
        ask (fn [] ('x (clodolt/pull (clodolt/db conn) {:violations {{:change/id c} '?x}})))
        found [{:in {:ticket/id (random-uuid)} :name "a.util/good" :why "No."}]]
    (is (= [[:unknown []]] (move)))
    (is (= [:unknown] (map :violation/state (ask))))
    (swap! known assoc #{"helper" "good"} found #{"helper"} [])
    (is (= [[nil ["a.util/good"]]] (move)) "what it found was not kept from before")
    (is (= [["a.util/good" "No."]] (map (juxt :violation/item :violation/says) (:violation/found (first (ask))))))
    (is (every? #(m/validate (schema/schema ::schema/violation) %) (ask)))
    (swap! known assoc #{"helper" "good"} [])
    (is (= [] (ask)))
    (is (= :moved (move)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"A check is" (clodolt/connect {:database "clodolt_checks_test" :checks {:x {:known identity :find 1}}})))))

(deftest a-check-is-worked-out
  (files/project "clodolt_checks_test" {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"})
  (let [known (atom {}), asked (atom []), gate (atom (promise))
        conn (clodolt/connect {:database "clodolt_checks_test"
                               :checks {:slow {:known (fn [_ c] (@known c))
                                               :find (fn [db c]
                                                       (swap! asked conj c)
                                                       (when (= :fail (deref @gate 10000 :late)) (throw (ex-info "It broke" {})))
                                                       (swap! known assoc c (if (clodolt/graph db c) [{:name "x"}] nil)))}}})
        {{:keys [c]} :tempids} (clodolt/transact conn [[:changes nil {:change/id :c :change/parents ["main"]}]
                                                       [:decisions nil {:change/id :c :decision/name "slow" :decision/check :slow :decision/enforced? true}]])
        db (clodolt/db conn)
        [at-c at-main] (map #(:change/commit (clodolt/change db %)) [c "main"])
        pull (fn [db q] (clodolt/pull db {:violations {(assoc q :change/id c) '?x}}))
        ask (fn [q] (map (juxt :violation/state :violation/error) ('x (pull db q))))
        run {:check/run? true}]
    (is (= [[:unknown nil]] (ask {})) "to look runs nothing")
    (is (= [[:running nil]] (ask run) (ask run) (ask {})))
    (deliver @gate :fail)
    (is (= [[nil "It broke"]] (do (ask (assoc run :check/wait-ms 0)) (loop [n 0] (let [r (ask {})] (if (or (= r [[nil "It broke"]]) (= n 200)) r (do (Thread/sleep 20) (recur (inc n)))))))))
    (is (= [at-c] (distinct @asked)))
    (reset! asked [])
    (reset! gate (doto (promise) (deliver :ok)))
    (is (= [] (ask (assoc run :check/wait-ms 10000))) "what was there before is not told")
    (is (= [at-c at-main] @asked) "where the change is found against it, what it sits on is asked too, each once")
    (is (= [] (ask run)))
    (is (= 2 (count @asked)) "what is known is not asked again")
    (testing "of a change that is not made, only said"
      (let [{after :db-after {:keys [d]} :tempids} (clodolt/with db [[:changes nil {:change/id :d :change/parents [c]}]
                                                                     [:definitions nil {:change/id :d :definition/file "src/a/util.clj" :definition/code "(defn more [] 2)"}]])
            about (fn [q] (map :violation/state ('x (clodolt/pull after {:violations {(assoc q :change/id d) '?x}}))))]
        (is (= [:unknown] (about {})))
        (is (= [] (about (assoc run :check/wait-ms 10000))))
        (is (= 3 (count @asked)))))
    (is (re-find #"reader" (str (pull (assoc db :role-of (constantly :reader)) run))))))
