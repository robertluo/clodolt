(ns robertluo.clodolt.findings-test
  "Uses gone stale, and what is against decisions."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.findings :as findings]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.toy :refer [refused]]))

(def ^:private sources
  {"src/a/util.clj" "(ns a.util)\n\n(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))\n\n(defn again [n] (when (pos? n) (again (dec n))))\n"
   "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n\n(defn start [x] (run x))\n\n(defn stop [] nil)\n"
   "src/b/app.clj" "(ns b.app\n  (:require [a.core :as c]))\n\n(defn main [] (c/run 1))\n"})

(defn- in [s rev] (findings/stale-uses-in graphs/env s (graphs/commit-of s rev)))

(deftest stale-uses
  (let [s0 (graphs/start sources), g (graphs/at s0 "main")
        unit (fn [ns nm] (graphs/unit-id g ns nm))
        code (fn [c ns nm text] [:definitions {:change/id c :definition/id (unit ns nm)} {:definition/code text}])
        add (fn [c text] [:definitions nil {:definition/id :new :change/id c :definition/file "src/a/core.clj" :definition/code text}])
        ;; two changes on main, a edited by `as` and b by `bs`, merged as m, then edited by `ms`
        merged (fn [as bs & ms]
                 (graphs/does s0 (concat [[:changes nil {:change/id :a :change/parents ["main"]}]] as
                                          [[:changes nil {:change/id :b :change/parents ["main"]}]] bs
                                          [[:changes nil {:change/id :m :change/parents [:a :b]}]] ms)))
        stale (fn [[s tempids]]
                (for [{:keys [name side uses]} (in s (:m tempids))]
                  [name (some (fn [[k v]] (when (= v side) k)) tempids) (map (juxt :name :how) uses)]))
        takes-two (code :a "a.util" "helper" "(defn helper [x y] (+ x y))")
        twice (add :b "(defn twice [x] (u/helper (u/helper x)))")
        warned [["a.core/twice" :b [["a.util/helper" #{:arguments}]]]]]
    (testing "one side changes what a function takes, the other adds a call to it"
      (let [[after tempids :as r] (merged [takes-two] [twice])]
        (is (empty? (vals (:conflicts (graphs/at after (:m tempids))))) "no conflict")
        (is (= warned (stale r)))
        (testing "known before they are merged"
          (is (= (in after (:m tempids)) (findings/stale-uses graphs/env after (graphs/commit-of after (:a tempids)) (graphs/commit-of after (:b tempids)) nil))))
        (is (= [] (in after (:a tempids))) "a change that is no merge has none")))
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
      (let [v (graphs/var-id g "a.util" "helper")]
        (is (= [] (stale (merged [[:vars {:change/id :a :var/id v} {:var/name "assist"}]] [twice]))))))
    (testing "gone once the use is put right in the merge, or what it uses is"
      (is (= [] (stale (merged [takes-two] [twice]
                               [:definitions {:change/id :m :definition/id :new} {:definition/code "(defn twice [x] (u/helper x x))"}]))))
      (is (= [] (stale (merged [takes-two] [twice] (code :m "a.util" "helper" "(defn helper ([x] (helper x 1)) ([x y] (+ x y)))"))))))
    (testing "still there after another edit"
      (is (= warned (stale (merged [takes-two] [twice] (code :m "a.core" "stop" "(defn stop [] 1)"))))))))

(deftest stale-uses-of-a-rebase
  (let [s0 (graphs/start sources), g (graphs/at s0 "main")
        unit (fn [ns nm] (graphs/unit-id g ns nm))
        helper (unit "a.util" "helper")
        code (fn [c id text] [:definitions {:change/id c :definition/id id} {:definition/code text}])
        takes-two "(defn helper [x y] (+ x y))"
        ;; b on a on main; b adds a call to helper
        [start {:keys [a b new]}]
        (graphs/does s0 [[:changes nil {:change/id :a :change/parents ["main"]}]
                                                  [:changes nil {:change/id :b :change/parents [:a]}]
                                                  [:definitions nil {:definition/id :new :change/id :b :definition/file "src/a/core.clj"
                                                                     :definition/code "(defn twice [x] (u/helper (u/helper x)))"}]])
        then (fn [s & effects] (first (graphs/does s effects)))
        stale (fn [s rev] (for [{:keys [name side uses]} (in s rev)] [name side (map (juxt :name :how) uses)]))
        warned [["a.core/twice" b [["a.util/helper" #{:arguments}]]]]
        rewritten (then start (code a helper takes-two))]
    (testing "a change under it rewritten"
      (is (= [] (stale start b)))
      (is (= warned (stale rewritten b)))
      (is (= [] (stale rewritten a)) "who changed it uses it as it is")
      (is (= [a b] (map #(:change (changes/commit rewritten %)) (findings/open-changes graphs/env rewritten))) "all that may be asked of"))
    (testing "kept through what does not touch it, and more rebases"
      (let [more (then rewritten
                       (code b (unit "a.core" "stop") "(defn stop [] 1)")
                       (code a (unit "a.util" "again") "(defn again [n] n)"))]
        (is (= warned (stale more b)))))
    (testing "as it was then, whatever it became"
      (let [c (graphs/commit-of rewritten b)
            later (then rewritten (code b new "(defn twice [x] (inc x))") (code a helper "(defn helper [x] (inc x))"))]
        (is (= [] (stale later b)))
        (is (= ["a.core/twice"] (map :name (findings/stale-uses-in graphs/env later c))))
        (is (= [] (findings/stale-uses-in graphs/env later (graphs/commit-of start b))))))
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
      (let [[after tempids] (graphs/does start [[:changes nil {:change/id :d :change/parents ["main"]}]
                                                            (code :d helper takes-two)
                                                            [:changes {:change/id :d} {:change/parents [b]}]])]
        (is (= warned (stale after (:d tempids))) "the use is under it, and by b")))
    (testing "undone, there is none"
      (let [undone (assoc rewritten :heads (changes/heads start))]
        (is (= [] (stale undone b)) "though a version that sat on the other is there")
        (is (= [] (stale (then undone (code b (unit "a.core" "stop") "(defn stop [] 2)")) b)) "nor after more work: it was written for this")))))

;; ---------------------------------------------------------------------------
;; Decisions

(def ^:private layers '[(uses-ns ?unit ?ns) (under ?unit "src/b/") (named ?ns "a.util")])

(def ^:private env
  "Its rules find the units of b.app that use a.util, whatever they say; but one
  about macros does not run."
  (graphs/finding
    (fn [g where]
      (assert (seq (:files g)) "nothing to ask of no code")
      (when (= where '[(macro ?var)]) (throw (ex-info "No such rule" {})))
      (let [util (graphs/ns-id g "a.util"), app (graphs/ns-id g "b.app")]
        (set (for [f (vals (:files g)) :when (= app (:ns f))
                   uid (:units f)
                   :when (some #(= util (get-in g [:vars (:target-var %) :ns])) (mapcat (partial tree-seq :children :children) (get-in g [:units uid :items])))]
               {:unit/id uid :ns/id util}))))))

(defn- against [s bases rev]
  (for [{:keys [name found error]} (findings/violations env s (map #(graphs/commit-of s %) bases) (graphs/commit-of s rev))]
    [name (or error (mapv (juxt :name :with) found))]))
(defn- decide [v] (fn [c] [:decisions nil (assoc v :change/id c)]))
(defn- breaks [s] (fn [c] (graphs/code c (graphs/unit-id (graphs/at s "main") "b.app" "main") "(defn main [] (a.util/helper 1))")))

(deftest what-is-against-decisions
  (let [s0 (graphs/start sources)
        [s bad] (graphs/change s0 ["main"] (breaks s0))
        [s c] (graphs/change s [bad] (decide {:decision/name "layers" :decision/why "Small." :decision/where layers}))
        [s y] (graphs/change s [c] (fn [y] [:definitions nil {:change/id y :definition/file "src/b/app.clj" :definition/code "(defn other [] (a.util/helper 1))"}]))]
    (is (= [] (against s [bad] c)) "it was so before the rule")
    (is (= [["layers" [["b.app/main" ["a.util"]]]]] (against s [] c)) "all there is")
    (is (= [["layers" [["b.app/other" ["a.util"]]]]] (against s [c] y)) "only what a change adds")
    (is (= [] (against s [] bad)) "no decision, nothing against it")
    (testing "what holds no code has nothing against it"
      (let [root (first (:parents (changes/commit s (graphs/commit-of s "main"))))]
        (is (= 2 (count (peek (first (against s [root] y))))))))
    (testing "a rule that does not run is told"
      (let [[s z] (graphs/change s ["main"] (decide {:decision/name "r" :decision/where '[(macro ?var)]}))]
        (is (= [["r" "No such rule"]] (against s [] z)))))))

(deftest a-rule-is-as-its-examples-say
  (let [s0 (graphs/start sources)
        code (fn [n] {"a.clj" ['(ns a.util) '(defn helper [x] x)] "b.clj" ['(ns b.app (:require [a.util :as u])) (list 'defn 'main [] (list n 1))]})
        does (fn [s & effects] (first (graphs/does env s effects)))
        [s good] (graphs/change s0 ["main"] (decide {:decision/name "r" :decision/where layers :decision/reports [(code 'u/helper)] :decision/passes [(code 'inc)]}))
        [s bad] (graphs/change s ["main"] (decide {:decision/name "r" :decision/where layers :decision/enforced? true :decision/reports [(code 'inc)] :decision/passes [(code 'u/helper)]}))
        says "it finds nothing in example 1 of :reports; it finds b.app/main in example 1 of :passes"]
    (is (= [] (against s ["main"] good)))
    (is (= [["r" says]] (against s ["main"] bad)))
    (refused #"\"r\" is wrong \(it finds nothing" (does s [:branches {:branch/name "main"} {:branch/change bad}]))
    (let [[s y] (graphs/change s [bad] (breaks s))]
      (is (= [["r" [["b.app/main" ["a.util"]]]]] (against s [bad] y)) "a change is not told what was so before")
      (is (= [["r" says]] (against s [] y))))))

(deftest an-enforced-decision-keeps-main
  (let [s0 (graphs/start sources)
        does (fn [s & effects] (first (graphs/does env s effects)))
        to (fn [branch c] [:branches (when (= branch "main") {:branch/name branch}) (cond-> {:branch/change c} (not= branch "main") (assoc :branch/name branch))])
        [s c] (graphs/change s0 ["main"] (decide {:decision/name "layers" :decision/where layers :decision/enforced? true}))
        s (does s (to "main" c))
        [s bad] (graphs/change s ["main"] (breaks s))
        id (key (first (:decisions (graphs/at s bad))))]
    (refused #"\"layers\" is against" (does s (to "main" bad)))
    (is (some? (does s (to "wip" bad))) "another branch goes anywhere")
    (is (some? (does s [:decisions {:change/id bad :decision/id id} {:decision/enforced? false}] (to "main" bad))) "unless the change says so")
    (let [[s c] (graphs/change s ["main"] (decide {:decision/name "r" :decision/where '[(macro ?var)] :decision/enforced? true}))]
      (refused #"is wrong" (does s (to "main" c))))))

(defn- checking
  "`env`, where check `:proofs` finds what `(answers commit)` says."
  [answers]
  (let [world (assoc env :checks {:proofs (fn [_ c] (answers c))})]
    (assoc world :violations (partial findings/violations world))))

(deftest what-a-check-finds
  (let [s0 (graphs/start sources)
        commit (partial graphs/commit-of)
        decided {:decision/name "proved" :decision/why "Others build on it." :decision/check :proofs :decision/enforced? true}
        [s c] (graphs/change s0 ["main"] (decide decided))
        [s y] (graphs/change s [c] (breaks s0))
        [at-c at-y] (map #(commit s %) [c y])
        f {:in {:var/id 1} :name "a/f" :why "Owed."}, g {:in {:var/id 2} :name "a/g"}
        against (fn [answers bases rev] (mapv #(select-keys % [:state :error :found :check]) (findings/violations (checking answers) s (map #(commit s %) bases) (commit s rev))))
        main-to (fn [env s rev] (first (graphs/does env s [[:branches {:branch/name "main"} {:branch/change rev}]])))]
    (testing "only what a change adds"
      (is (= [] (against {at-y []} [c] y)) "nothing is found, whatever was before")
      (is (= [{:found [g] :check :proofs}] (against {at-c [f] at-y [f g]} [c] y)))
      (is (= [] (against {at-c [(assoc f :why "Other words.")] at-y [f]} [c] y)) "the same thing, told otherwise")
      (is (= [{:found [f g] :check :proofs}] (against {at-y [f g]} [] y)) "all there is"))
    (testing "what is not worked out is said to be so"
      (is (= [{:state :unknown :found [] :check :proofs}] (against {} [c] y) (against {at-y [f]} [c] y))))
    (testing "a check that fails, or is not here"
      (is (= [{:error "Broken" :found [] :check :proofs}] (against (fn [_] (throw (ex-info "Broken" {}))) [c] y)))
      (is (= ["no check :proofs is here"] (map :error (findings/violations env s [] at-y)))))
    (testing "main moves once nothing is found"
      (let [moved (main-to (checking {at-c []}) s c)]
        (is (= at-c (commit moved "main")))
        (is (= at-y (commit (main-to (checking {at-y []}) moved y) "main")))
        (refused #"what \"proved\" finds is not worked out yet, for it or for where main is" (main-to (checking {at-c []}) moved y))
        (refused #"\"proved\" is against a/f" (main-to (checking {at-c [] at-y [f]}) moved y))
        (refused #"\"proved\" cannot be told \(no check :proofs is here\)" (main-to env moved y))))
    (testing "one that is not enforced only tells"
      (let [[s z] (graphs/change s ["main"] (decide (dissoc decided :decision/enforced?)))]
        (is (= (commit s z) (commit (main-to (checking {}) s z) "main")))))))
