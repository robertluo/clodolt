(ns robertluo.clodolt.web.tests-test
  "What a change's page shows of its tests, and running them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]))

(defn- server
  "The state of the page of change c1 of project t; `role`, and with `collections` besides."
  [role & collections]
  (let [tree (into [:map [:changes (if (= :reader role) [:map-of :any :any] [:or [:vector :any] [:map-of [:orn [:read :map] [:create :any]] :any]])]] (map #(vector % :any)) collections)
        tree (cond-> tree (= :admin role) (conj [:grants :any]))
        s (assoc state/initial :route {:page :change :project "t" :rev "main"})]
    (-> s
        (state/arrived [:schema] {:schema [:map [:projects [:map [:t tree]]]]})
        (state/arrived [:change "t" "main"] {'b {:change/id "c1" :change/parents []}})
        (state/arrived [:code "t" "c1"] {'ns [] 'vs [] 'fs []}))))

(def ^:private k [:tests "t" "c1"])
(def ^:private some-failed
  {:result/passed? false :result/counts {:passed 3 :failed 1 :kept 2 :unknown 2 :left 1} :result/unpinned ["l/l"]
   :result/failed-tests [{:result/name "a.b/f" :result/examples? true :result/seed 7
                          :result/failures [{:result/arguments "[1]" :result/expected "2" :result/actual "3" :result/path "[:a]" :result/found "x"}
                                            {:result/message "It" :result/line 4 :result/expected "1" :result/thrown {:result/type "T" :result/message "M" :result/at [{:result/name "a.b/g" :result/line 2}]}}]}]})
(defn- shown [s] (pr-str (views/page s)))
(defn- buttons [s] (for [n (tree-seq coll? seq (views/page s)) :when (and (vector? n) (= :button (first n))) :let [[[action]] (vals (:on (second n)))] :when (= :tests/run (first action))] [(last n) (:disabled (second n)) action]))

(deftest what-is-asked-for
  (is (contains? (state/needs (server :admin :test-results)) k))
  (is (not (contains? (state/needs (server :admin)) k)) "a server that runs no code is not asked")
  (is (not (str/includes? (shown (server :admin)) "Tests ")))
  (is (= [:sub {:projects {:t {:test-results {{:change/id "c1"} '?t}}}}] (state/request k))))

(deftest what-is-shown
  (let [s (server :admin :test-results), with (fn [r] (state/arrived s k {'t r})), page (shown (with some-failed))]
    (is (str/includes? (shown s) "Loading"))
    (doseq [text ["3 passed, 1 failed" ", 2 not run yet" "l/l" "/p/t/c/main/v/a.b/f" "[:dt \"called with\"] [:dd [:pre \"[1]\"]]" "[:dt \"expected\"] [:dd [:pre \"2\"]]" "[:dt \"at [:a]\"] [:dd [:pre \"x\"]]" "[:p \"It\" [:span.muted \" (line 4)\"]]" "T: M (a.b/g, line 2)" "seed \" [:code \"7\"]"]]
      (is (str/includes? page text) text))
    (is (not (str/includes? page "JVM")) "of one platform nothing more is said")
    (let [page (shown (with (-> some-failed
                                (assoc :result/by-platform {:clj {:passed 3 :failed 0 :unknown 0} :cljs {:passed 0 :failed 1 :unknown 2}}
                                       :result/ignored [:cljr] :result/nowhere [{:result/name "a.b/n"} {:result/name "a.b/n"}])
                                (assoc-in [:result/failed-tests 0 :result/platform] :cljs))))]
      (doseq [text ["[:span.muted \"JVM\"] \" \" \"3 passed\"]" "[:span.muted \"ClojureScript\"] \" \" \"0 passed, 1 failed, 2 not run yet" "[:span.badge \"ClojureScript\"]" "Nothing runs here on \" \":cljr\"" "[:summary 1 \" not run: the project is for no platform that takes them\"]" "/p/t/c/main/v/a.b/n"]]
        (is (str/includes? page text) text)))
    (is (= [["Run 2 tests" nil [:tests/run "c1"]]] (buttons (with some-failed))))
    (is (= [] (buttons (with {:result/passed? true :result/counts {:passed 3 :failed 0 :kept 3 :unknown 0 :left 0} :result/failed-tests []}))) "all is known")
    (is (= [] (buttons (state/arrived (server :reader :test-results) k {'t some-failed}))) "a reader runs nothing")))

(deftest what-was-compared
  (doseq [[args expected] (:examples (meta #'views/compared))] (is (= expected (apply @#'views/compared args)) (str args))))

(deftest what-is-not-tested
  (let [page (fn [xs] (shown (state/arrived (server :reader) [:untested "t" "c1"] {'u xs})))
        many (for [i (range 32)] {:untested/name (str "a.b/f" i)})]
    (is (= [:sub {:projects {:t {:untested {{:change/id "c1"} '?u}}}}] (state/request [:untested "t" "c1"])))
    (is (contains? (state/needs (server :reader)) [:untested "t" "c1"]) "whatever the server runs")
    (is (not (str/includes? (page []) "Not tested")))
    (is (not (str/includes? (page [{:untested/name "a.b/w" :untested/impure? true}]) "Not tested")))
    (is (= [true false] (map (partial str/includes? (page [{:untested/name "a.b/f"} {:untested/name "a.b/w" :untested/impure? true}])) ["/p/t/c/main/v/a.b/f" "a.b/w"])))
    (is (= [true true false] (map (partial str/includes? (page many)) ["a.b/f29" "and 2 more" "a.b/f30"])))))

(deftest running
  (let [s (state/arrived (server :admin :test-results) k {'t some-failed})
        [on [[kind {:keys [pattern then else]}]]] (actions/act s [:tests/run "c1"])]
    (is (= [:write {:projects {:t {:test-results {{:change/id "c1" :result/run? true} '?t}}}}] [kind pattern]))
    (is (= [["Running…" true [:tests/run "c1"]]] (buttons on)))
    (is (= [] (second (actions/act on [:tests/run "c1"]))) "once at a time")
    (testing "what it came to is shown, or that it failed"
      (let [[done] (actions/act on [:wrote "Run tests" {'t (assoc-in some-failed [:result/counts :unknown] 0)} then])]
        (is (= [0 nil] [(get-in done [:data k :result/counts :unknown]) (:testing (:ui done))])))
      (let [[no] (actions/act on [:write-failed "Run tests" {:reason "No"} else])]
        (is (= [2 nil ["Run tests: No"]] [(get-in no [:data k :result/counts :unknown]) (:testing (:ui no)) (map :message (:toasts no))]))))
    (is (= "c1" (get-in (state/navigate on {:page :log :project "t"}) [:ui :testing])) "it goes on while another page is shown")))
