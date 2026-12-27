(ns robertluo.clodolt.affected-test
  "What a change affects. Makes anew database clodolt_affected_test."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.store :as store]))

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
      (is (= {:changed [] :direct [] :reached [] :tests [] :decisions []} (after))))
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
        (is (= {:changed [] :direct [] :reached [] :tests [] :decisions []} r (clodolt/affected db "main" "main")))))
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

(deftest stale-uses
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        main (:change/id (clodolt/change db "main"))
        unit (fn [ns nm] (:var/definition ('v (clodolt/pull db {:vars {{:change/id main :var/ns ns :var/name nm} '?v}}))))
        code (fn [c ns nm text] [:definitions {:change/id c :definition/id (unit ns nm)} {:definition/code text}])
        add (fn [c text] [:definitions nil {:definition/id :new :change/id c :definition/file "src/a/core.clj" :definition/code text}])
        ;; two changes on main, a edited by `as` and b by `bs`, merged as m, then edited by `ms`
        merged (fn [as bs & ms]
                 (clodolt/with db (concat [[:changes nil {:change/id :a :change/parents ["main"]}]] as
                                          [[:changes nil {:change/id :b :change/parents ["main"]}]] bs
                                          [[:changes nil {:change/id :m :change/parents [:a :b]}]] ms)))
        stale (fn [{:keys [db-after tempids]}]
                (for [{:keys [name side uses]} (clodolt/stale-uses db-after (:m tempids))]
                  [name (some (fn [[k v]] (when (= v side) k)) tempids) (map (juxt :name :how) uses)]))
        takes-two (code :a "a.util" "helper" "(defn helper [x y] (+ x y))")
        twice (add :b "(defn twice [x] (u/helper (u/helper x)))")
        warned [["a.core/twice" :b [["a.util/helper" #{:arguments}]]]]]
    (testing "one side changes what a function takes, the other adds a call to it"
      (let [{:keys [db-after tempids] :as r} (merged [takes-two] [twice])]
        (is (= [] (clodolt/conflicts db-after (:m tempids))) "no conflict")
        (is (= warned (stale r)))
        (testing "known before they are merged"
          (is (= (clodolt/stale-uses db-after (:m tempids)) (clodolt/stale-uses db-after (:a tempids) (:b tempids)))))
        (is (= [] (clodolt/stale-uses db-after (:a tempids))) "a change that is no merge has none")))
    (testing "whichever side is which"
      (is (= [["a.core/twice" :a [["a.util/helper" #{:arguments}]]]]
             (stale (merged [(assoc-in twice [2 :change/id] :a)] [(assoc-in takes-two [1 :change/id] :b)])))))
    (testing "another body is told apart"
      (is (= [["a.core/twice" :b [["a.util/helper" #{:body}]]]]
             (stale (merged [(code :a "a.util" "helper" "(defn helper [x] (dec x))")] [twice])))))
    (testing "a use added where there was one"
      (is (= [["a.core/run" :b [["a.util/helper" #{:arguments}]]]]
             (stale (merged [takes-two] [(code :b "a.core" "run" "(defn run [x] (u/helper (u/helper x)))")])))))
    (testing "not a use that was there, a doc, or a rename"
      (is (= [] (stale (merged [takes-two] [(code :b "a.core" "run" "(defn run [y] (inc (u/helper y)))")]))))
      (is (= [] (stale (merged [(code :a "a.util" "helper" "(defn helper \"More.\" [x] (inc x))")] [twice]))))
      (let [v (:var/id ('v (clodolt/pull db {:vars {{:change/id main :var/ns "a.util" :var/name "helper"} '?v}})))]
        (is (= [] (stale (merged [[:vars {:change/id :a :var/id v} {:var/name "assist"}]] [twice]))))))
    (testing "gone once the use is put right in the merge, or what it uses is"
      (is (= [] (stale (merged [takes-two] [twice]
                               [:definitions {:change/id :m :definition/id :new} {:definition/code "(defn twice [x] (u/helper x x))"}]))))
      (is (= [] (stale (merged [takes-two] [twice] (code :m "a.util" "helper" "(defn helper ([x] (helper x 1)) ([x y] (+ x y)))"))))))
    (testing "still there after another edit"
      (is (= warned (stale (merged [takes-two] [twice] (code :m "a.core" "stop" "(defn stop [] 1)"))))))
    (testing "over the API"
      (let [{:keys [db-after tempids]} (merged [takes-two] [twice])
            ask (fn [q] ('s (clodolt/pull db-after {:stale-uses {q '?s}})))
            [s :as all] (ask {:change/id (:m tempids)})]
        (is (m/validate [:sequential (schema/schema ::schema/stale-use)] all))
        (is (= ["a.core/twice" (:b tempids) [:arguments]]
               [(:stale/name s) (:stale/side s) (:affected/how (first (:stale/uses s)))]))
        (is (= all (ask {:change/id (:a tempids) :change/with (:b tempids)})))
        (is (= [] (ask {:change/id (:a tempids)})))))))

(deftest stale-uses-of-a-rebase
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        main (:change/id (clodolt/change db "main"))
        unit (fn [ns nm] (:var/definition ('v (clodolt/pull db {:vars {{:change/id main :var/ns ns :var/name nm} '?v}}))))
        helper (unit "a.util" "helper")
        code (fn [c id text] [:definitions {:change/id c :definition/id id} {:definition/code text}])
        takes-two "(defn helper [x y] (+ x y))"
        ;; b on a on main; b adds a call to helper
        {:keys [tempids]} (clodolt/transact conn [[:changes nil {:change/id :a :change/parents ["main"]}]
                                                  [:changes nil {:change/id :b :change/parents [:a]}]
                                                  [:definitions nil {:definition/id :new :change/id :b :definition/file "src/a/core.clj"
                                                                     :definition/code "(defn twice [x] (u/helper (u/helper x)))"}]])
        {:keys [a b new]} tempids
        start (clodolt/db conn)
        then (fn [db & effects] (:db-after (clodolt/with db (vec effects))))
        stale (fn [db rev] (for [{:keys [name side uses]} (clodolt/stale-uses db rev)] [name side (map (juxt :name :how) uses)]))
        warned [["a.core/twice" b [["a.util/helper" #{:arguments}]]]]
        rewritten (then start (code a helper takes-two))]
    (testing "a change under it rewritten"
      (is (= [] (stale start b)))
      (is (= warned (stale rewritten b)))
      (is (= [] (stale rewritten a)) "who changed it uses it as it is")
      (is (= [b] (map :change (clodolt/stale-uses rewritten))) "of all changes")
      (is (= [] (clodolt/stale-uses start))))
    (testing "kept through what does not touch it, and more rebases"
      (let [more (then rewritten
                       (code b (unit "a.core" "stop") "(defn stop [] 1)")
                       (code a (unit "a.util" "again") "(defn again [n] n)"))]
        (is (= warned (stale more b)))))
    (testing "gone once put right"
      (is (= [] (stale (then rewritten (code b new "(defn twice [x] (u/helper x x))")) b))))
    (testing "edited since, it was written for what is there now"
      (let [again (then rewritten (code b new "(defn twice [x] (u/helper (inc x)))"))]
        (is (= [] (stale again b)))
        (is (= warned (stale (then again (code a helper "(defn helper [x y z] (+ x y z))")) b)) "until that changes")))
    (testing "moved onto another change, and where the new ground uses what it changed"
      (let [c (then start
                    [:changes nil {:change/id :c :change/parents ["main"]}]
                    (code :c helper takes-two)
                    [:changes {:change/id b} {:change/parents [:c]}])]
        (is (= warned (stale c b))))
      (let [{:keys [db-after tempids]} (clodolt/with start [[:changes nil {:change/id :d :change/parents ["main"]}]
                                                            (code :d helper takes-two)
                                                            [:changes {:change/id :d} {:change/parents [b]}]])]
        (is (= warned (stale db-after (:d tempids))) "the use is under it, and by b")))
    (testing "stored, it is told the same; undone, there is none"
      (clodolt/transact conn [(code a helper takes-two)])
      (is (= warned (stale (clodolt/db conn) b)))
      (is (= [["a.core/twice"]] [(map :stale/name ('s (clodolt/pull (clodolt/db conn) {:stale-uses {{:change/id b} '?s}})))]))
      (clodolt/transact conn [[:operations nil {:op/kind :undo}]])
      (is (= [] (stale (clodolt/db conn) b)) "though a version that sat on the other is there")
      (clodolt/transact conn [(code b (unit "a.core" "stop") "(defn stop [] 2)")])
      (is (= [] (stale (clodolt/db conn) b)) "nor after more work: it was written for this"))))

(deftest units-read-by-themselves
  (let [{:keys [conn] :as repo} (files/project dbname sources)
        snapshot (history/snapshot-of repo (:commit (first (clodolt/log (clodolt/db repo)))))
        units (:units (store/graph-of conn snapshot))
        ids (conj (keys units) (random-uuid))]
    (is (= units (store/units-of conn snapshot ids)) "from the graph at hand")
    (with-redefs [store/cache (atom {})]
      (is (= units (store/units-of conn snapshot ids)) "from the database"))))
