(ns robertluo.clodolt.decisions-test
  "Decisions: kept with the code, merged, printed, read back, and what is
  against them. Makes anew databases clodolt_decisions_test, …_2, …_3."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.rules :as rules]))

(def ^:private dbname "clodolt_decisions_test")

(def ^:private sources
  {"conf.edn" "{:paths [\"src\"]}\n"
   "src/a/util.clj"
     "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn- inner [x] x)\n\n(def ^:private secret 1)\n\n(def ^{:private true} hidden 2)\n\n(defn open [] [(inner secret) hidden])\n"
   "src/a/core.clj"
     "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"
   "src/b/app.clj"
     "(ns b.app\n  (:require [a.core :as c]))\n\n(defn main [] (c/run 1))\n"})

(def ^:private layers
  "b may use a.core alone."
  '[(uses-ns ?unit ?ns) (under ?unit "src/b/") (under ?ns "src/a/") (not [?ns :ns/name "a.core"])])

(defn- lookup [db k q] ('x (clodolt/pull db {k {q '?x}})))
(defn- id-of [db rev] (:change/id (clodolt/change db rev)))
(defn- var-id [db rev ns nm] (:var/id (lookup db :vars {:change/id (id-of db rev) :var/ns ns :var/name nm})))
(defn- ns-id [db rev nm] (:ns/id (lookup db :namespaces {:change/id (id-of db rev) :ns/name nm})))
(defn- unit-id [db rev ns nm] (:var/definition (lookup db :vars {:change/id (id-of db rev) :var/ns ns :var/name nm})))
(defn- decisions-at [db rev] (lookup db :decisions {:change/id (id-of db rev)}))
(defn- decision-at [db rev nm] (lookup db :decisions {:change/id (id-of db rev) :decision/name nm}))

(defn- change!
  "A change on `parents` with `edits`, functions of its (temporary) id. Its id."
  [conn parents & edits]
  (:x (:tempids (clodolt/transact conn (into [[:changes nil {:change/id :x :change/parents parents}]] (map #(% :x)) edits)))))

(defn- decide [v] (fn [c] [:decisions nil (assoc v :change/id c)]))
(defn- redecide [id v] (fn [c] [:decisions {:change/id c :decision/id id} v]))
(defn- write [id code] (fn [c] [:definitions {:change/id c :definition/id id} {:definition/code code}]))
(defn- to-main [conn c] (clodolt/transact conn [[:branches {:branch/name "main"} {:branch/change c}]]))
(defn- refusal [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- found [vs] (into {} (for [{:keys [name found]} vs] [name (mapv (juxt :name :with) found)])))

(deftest kept-with-the-code
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        util (ns-id db "main" "a.util")
        helper (var-id db "main" "a.util" "helper")
        c (change! conn ["main"] (decide {:decision/id :d :decision/name "layers" :decision/why "So that a \"b\"\nis small."
                                          :decision/about [{:var/id helper} {:ns/id util}] :decision/where layers}))
        db (clodolt/db conn)
        {id :decision/id :as d} (decision-at db c "layers")]
    (is (= {:change/id c :decision/id id :decision/name "layers" :decision/why "So that a \"b\"\nis small." :decision/where (pr-str layers)}
           (dissoc d :decision/about)))
    (is (= #{{:var/id helper} {:ns/id util}} (set (:decision/about d))))
    (is (m/validate (schema/schema ::schema/decision) d))
    (is (= [[:decisions :added]] (map (juxt :diff/collection :diff/status) (:diff/entries (lookup db :diffs {:change/id c})))))
    (is (= [[decisions/path :added]] (map (juxt :file/path :diff/status) (lookup db :files/diffs {:change/id c}))))
    (testing "written, by a pull too"
      (is (= "Why not." (:decision/why ('decisions ((api/local conn) {:projects {(keyword dbname) {:decisions {[{:change/id c :decision/id id} {:decision/why "Why not."}] '?decisions}}}})))))
      (is (= "[(uses ?unit ?v)]" (:decision/where ('decisions ((api/local conn) {:projects {(keyword dbname) {:decisions {[{:change/id c :decision/id id} {:decision/where "[(uses ?unit ?v)]"}] '?decisions}}}}))))))
    (testing "refused, when it is none"
      (let [try-it (fn [v] (refusal #(clodolt/with (clodolt/db conn) [[:decisions nil (assoc v :change/id c)]])))]
        (is (str/includes? (try-it {:decision/name "layers"}) "exists"))
        (is (str/includes? (try-it {:decision/name "x" :decision/about [{:var/id (random-uuid)}]}) "Nothing"))
        (is (str/includes? (try-it {:decision/name "x" :decision/enforced? true}) "rule"))
        (is (str/includes? (try-it {:decision/name "x" :decision/where '[[(slurp ?unit)]]}) "No predicate"))))
    (testing "what is gone is not what it is about"
      (let [free (write (unit-id (clodolt/db conn) c "a.core" "run") "(defn run [x] x)")
            {:keys [db-after]} (clodolt/with (clodolt/db conn) [(free c) [:definitions {:change/id c :definition/id (unit-id (clodolt/db conn) c "a.util" "helper")} nil]])]
        (is (= [{:ns/id util}] (:decision/about (decision-at db-after c "layers"))))))
    (testing "deleted, there is no trace of it"
      (let [{:keys [db-after]} (clodolt/with (clodolt/db conn) [[:decisions {:change/id c :decision/id id} nil]])]
        (is (= [] (decisions-at db-after c)))
        (is (= (clodolt/graph db "main") (clodolt/graph db-after c)))))))

(deftest what-is-affected-is-read-again
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        c (change! conn ["main"]
                   (decide {:decision/name "one" :decision/about [{:var/id (var-id db "main" "a.util" "helper")}]})
                   (decide {:decision/name "all" :decision/about [{:ns/id (ns-id db "main" "a.util")}]})
                   (decide {:decision/name "other" :decision/about [{:ns/id (ns-id db "main" "b.app")}]}))
        db (clodolt/db conn)
        about (fn [& edits] (let [{:keys [db-after tempids]} (clodolt/with db (into [[:changes nil {:change/id :y :change/parents [c]}]] (map #(% :y)) edits))]
                              [(map (juxt :name :about) (:decisions (clodolt/affected db-after (:y tempids))))
                               (lookup db-after :affected {:change/id (:y tempids)})]))
        helper (unit-id db c "a.util" "helper")]
    (is (= [["all" ["a.util"]] ["one" ["a.util/helper"]]] (first (about (write helper "(defn helper [x] (dec x))")))))
    (is (m/validate (schema/schema ::schema/affected) (second (about (write helper "(defn helper [x] (dec x))")))))
    (is (= [] (first (about (write helper "(defn helper \"Doc.\" [x] (inc x))")))) "how it reads is nothing to it")
    (is (= [["all" ["a.util"]] ["one" ["a.util/helper"]]]
           (first (about (write (unit-id db c "a.core" "run") "(defn run [x] x)")
                         (fn [y] [:definitions {:change/id y :definition/id helper} nil])))) "what is gone")
    (is (= #{["one" #{:body}]} (set (map (juxt :name :how)
                                         (:changed (let [{:keys [db-after tempids]} (clodolt/with db [[:changes nil {:change/id :y :change/parents [c]}]
                                                                                                      [:decisions {:change/id :y :decision/id (:decision/id (decision-at db c "one"))} {:decision/why "!"}]])]
                                                     (clodolt/affected db-after (:y tempids))))))))))

(deftest what-is-against-them
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        main-unit (unit-id db "main" "b.app" "main")
        breaks "(defn main [] (a.util/helper 1))"]
    (testing "only what a change adds"
      (let [bad (change! conn ["main"] (write main-unit breaks))
            c (change! conn [bad] (decide {:decision/name "layers" :decision/why "Small." :decision/where layers}))
            db (clodolt/db conn)]
        (is (= [] (clodolt/violations db c)) "it was so before the rule")
        (is (= {"layers" [["b.app/main" ["a.util"]]]} (found (clodolt/violations db nil c)))
            "all there is")
        (is (= {"layers" [["b.app/other" ["a.util"]]]}
               (found (clodolt/violations (:db-after (clodolt/with db [[:changes nil {:change/id :y :change/parents [c]}]
                                                                       [:definitions nil {:change/id :y :definition/file "src/b/app.clj" :definition/code "(defn other [] (a.util/helper 1))"}]
                                                                       [:branches nil {:branch/name "y" :branch/change :y}]])) "y"))))))
    (testing "written all the same, but an enforced one keeps main where it is"
      (let [c (change! conn ["main"] (decide {:decision/name "layers" :decision/where layers :decision/enforced? true}))
            _ (to-main conn c)
            bad (change! conn ["main"] (write main-unit breaks))
            db (clodolt/db conn)
            vs (lookup db :violations {:change/id bad})]
        (is (= ["layers"] (map :violation/name vs)))
        (is (every? #(m/validate (schema/schema ::schema/violation) %) vs))
        (is (= {:definition/id main-unit} (:violation/in (last (:violation/found (first vs))))))
        (is (= vs (lookup db :violations {:change/id bad :diff/base (id-of db "main")})))
        (is (= (map :decision (clodolt/violations db bad)) (map (comp :decision/id :violation/decision) (lookup db :violations {:change/id bad :diff/base nil}))))
        (is (str/includes? (str (refusal #(to-main conn bad))) "\"layers\" is against"))
        (is (nil? (refusal #(clodolt/transact conn [[:branches nil {:branch/name "wip" :branch/change bad}]]))) "another branch goes anywhere")
        (clodolt/transact conn [[:decisions {:change/id bad :decision/id (:decision/id (decision-at db bad "layers"))} {:decision/enforced? false}]])
        (is (nil? (refusal #(to-main conn bad))) "unless the change says so")))))

(deftest rules-find
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        find' (fn [where] (let [{:keys [db-after]} (clodolt/with db [[:changes nil {:change/id :x :change/parents ["main"]}]
                                                                     [:decisions nil {:change/id :x :decision/name "r" :decision/where where}]
                                                                     [:branches nil {:branch/name "x" :branch/change :x}]])]
                            (first (clodolt/violations db-after nil "x"))))
        names (fn [where] (let [r (find' where)] (is (nil? (:error r))) (sort (map :name (:found r)))))]
    (is (= ["a.util/hidden" "a.util/inner" "a.util/secret"] (names '[(private ?var)])))
    (is (= ["a.util/open"] (names '[(uses ?unit ?v) (private ?v)]) ))
    (is (= ["b.app"] (names '[(in-ns ?v ?ns) (named ?v "main")])))
    (is (= ["a.core/run" "a.util/helper"] (names '[(or (named ?var "run") (named ?var "helper")) (not (macro ?var)) (not (external ?var))])))
    (is (= ["a.util"] (names '[(requires ?a ?ns) (named ?a ?n) [(= ?n "a.core")]])))
    (is (= ["a.util/helper"] (names '[(defines ?unit ?v) (named ?v ?n) [(contains? #{"helper"} ?n)]])))
    (is (= [] (names '[(test ?unit)])))
    (is (= ["a.util/open"] (names '[(or-join [?unit] (and (uses ?unit ?v) (private ?v)) (test ?unit))])))
    (is (= ["a.core/run"] (names '[(uses ?unit ?v) (named ?v "helper") (not-join [?unit] (in-ns ?unit ?n) (requires ?n ?m) (named ?m "a.core"))])))
    (testing "a rule is checked when it runs too: it may come from elsewhere"
      (let [evil '[[?unit :unit/id ?i] [(clojure.core/spit "target/evil" ?i)]]
            c (change! conn ["main"])
            _ (clodolt/transact conn [[:operations nil {:op/kind :sync :op/change c
                                                        :op/entities {:decisions [{:change/id c :decision/id (random-uuid) :decision/name "evil" :decision/why ""
                                                                                   :decision/about [] :decision/where (pr-str evil) :decision/enforced? true}]}}]])
            [{:keys [error found]}] (clodolt/violations (clodolt/db conn) c)]
        (is (str/includes? (str error) "No predicate"))
        (is (= [] found))
        (is (not (.exists (io/file "target/evil"))))
        (is (str/includes? (str (refusal #(to-main conn c))) "does not run"))))
    (testing "nothing else is called"
      (doseq [bad '[[] [(slurp ?unit)] [[(clojure.core/slurp "x") ?unit]] [[(clojure.core/eval ?unit)]] [(uses ?unit)]
                    [[?unit :db/ident ?x]] [(not (uses ?unit ?v))] [[?unit ?a ?x]] [(uses ?u ?v)] [(or)]
                    [(or (uses ?unit ?v) [(eval 1)])] [(uses ?unit ?v) (not [(eval 1)])] [(or-join [?unit] [(eval ?unit)])]
                    [(uses ?unit (slurp "x"))] [(uses ?unit ?v) (and (private ?v))]
                    [(or (and (uses ?unit ?v) [(eval 1)]) (test ?unit))] [(or (uses ?unit ?v) (test ?unit))]]]
        (is (string? (refusal #(rules/check bad))) (pr-str bad))))))

(deftest merged
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        helper {:var/id (var-id db "main" "a.util" "helper")}
        run {:var/id (var-id db "main" "a.core" "run")}
        base (change! conn ["main"] (decide {:decision/name "d" :decision/why "one" :decision/about [helper]}))
        id (:decision/id (decision-at (clodolt/db conn) base "d"))
        both (fn [a b] (change! conn [(change! conn [base] a) (change! conn [base] b)]))]
    (testing "what each side did"
      (let [m (both (redecide id {:decision/why "two"}) (redecide id {:decision/where layers :decision/about [helper run]}))
            db (clodolt/db conn)]
        (is (= [] (clodolt/conflicts db m)))
        (is (= ["two" (pr-str layers) #{helper run}] ((juxt :decision/why :decision/where (comp set :decision/about)) (decision-at db m "d"))))))
    (testing "the same written on both"
      (let [m (both (redecide id {:decision/why "two"}) (redecide id {:decision/why "three"}))
            db (clodolt/db conn)
            [c :as cs] (clodolt/conflicts db m)
            e (lookup db :conflicts {:change/id m :conflict/id (:id c)})
            text (:text/new (first (lookup db :files/diffs {:change/id m :file/path decisions/path})))]
        (is (= [[:decision "d"]] (map (juxt :kind :subject) cs)))
        (is (m/validate (schema/schema ::schema/conflict) e))
        (is (= ["one" "two" "three"] (map #(get-in e [:conflict/sides % :decision/why]) [:base :ours :theirs])))
        (is (= "two" (:decision/why (decision-at db m "d"))))
        (is (str/includes? text (:tag c)))
        (testing "a side may be about what is gone since"
          (let [{:keys [db-after]} (clodolt/with db [((write (unit-id db m "a.core" "run") "(defn run [x] x)") m)
                                                     [:definitions {:change/id m :definition/id (unit-id db m "a.util" "helper")} nil]])]
            (is (str/includes? (:text/new (first (lookup db-after :files/diffs {:change/id m :file/path decisions/path}))) "three"))
            (is (= [] (:decision/about (decision-at (:db-after (clodolt/with db-after [[:conflicts {:change/id m :conflict/id (:id c)} {:conflict/take :theirs}]])) m "d"))))))
        (testing "resolved by a side"
          (let [{:keys [db-after]} (clodolt/with db [[:conflicts {:change/id m :conflict/id (:id c)} {:conflict/take :theirs}]])]
            (is (= [[] "three" [helper]] [(clodolt/conflicts db-after m) (:decision/why (decision-at db-after m "d")) (:decision/about (decision-at db-after m "d"))]))))
        (testing "or in a directory"
          (let [dir (files/new-dir)
                f (io/file dir decisions/path)]
            (files/export conn m dir)
            (is (= [] (:tx-data (clodolt/edits (clodolt/db (clodolt/connect {:directory dir})) (clodolt/db conn)))) "a view is what it shows")
            (spit f (str/join "\n" (remove #(str/includes? % (:tag c)) (str/split-lines (slurp f)))))
            (is (= [] (:open (files/sync-dir conn dir))))
            (is (= "two" (:decision/why (decision-at (clodolt/db conn) m "d"))))))))
    (testing "deleted on one side, written on the other, it stays"
      (let [m (both (fn [c] [:decisions {:change/id c :decision/id id} nil]) (redecide id {:decision/why "two"}))]
        (is (= "two" (:decision/why (decision-at (clodolt/db conn) m "d"))))))
    (testing "one name for two"
      (let [m (both (decide {:decision/name "n" :decision/why "a"}) (decide {:decision/name "n" :decision/why "b"}))]
        (is (= #{"d" "n" "n-2"} (set (map :decision/name (decisions-at (clodolt/db conn) m)))))))))

(deftest in-a-directory
  (let [conn (files/project dbname sources)
        db (clodolt/db conn)
        c (change! conn ["main"] (decide {:decision/name "layers" :decision/why "Says \"a\\b\"\nand more." :decision/where layers
                                          :decision/about [{:var/id (var-id db "main" "a.util" "helper")} {:ns/id (ns-id db "main" "a.core")}]})
                   (decide {:decision/name "plain" :decision/why "Because."}))
        dir (files/new-dir)
        f (io/file dir decisions/path)
        edit (fn [path from to] (let [f (io/file dir path) s (slurp f)] (assert (str/includes? s from)) (spit f (str/replace s from to))))
        ids (fn [] (into {} (map (juxt :decision/name :decision/id)) (decisions-at (clodolt/db conn) c)))
        before (ids)]
    (files/export conn c dir)
    (is (nil? (:commit (files/sync-dir conn dir))) "a view is what it shows")
    (testing "edited there"
      (edit decisions/path "Because." "Because of it.")
      (is (some? (:commit (files/sync-dir conn dir))))
      (is (= "Because of it." (:decision/why (decision-at (clodolt/db conn) c "plain"))))
      (is (= before (ids))))
    (testing "renamed, it is the same one"
      (edit decisions/path "\"plain\"" "\"simple\"")
      (files/sync-dir conn dir)
      (is (= (before "plain") ((ids) "simple"))))
    (testing "what it is about, renamed in the code and not in the file"
      (doseq [p ["src/a/util.clj" "src/a/core.clj"]] (edit p "helper" "assist"))
      (files/sync-dir conn dir)
      (is (= #{{:var/id (var-id (clodolt/db conn) c "a.util" "assist")} {:ns/id (ns-id db "main" "a.core")}}
             (set (:decision/about (decision-at (clodolt/db conn) c "layers")))))
      (is (str/includes? (slurp f) "a.util/assist") "and then in the file"))
    (testing "what is no decision is refused"
      (let [s (slurp f)]
        (doseq [[bad says] [["[{:name 1}]" ":name"] ["[{:name \"x\" :about [no/thing]}]" "no/thing"] ["[" "does not read"]
                            ["[{:name \"x\" :where [[(slurp ?unit)]]}]" "slurp"]]]
          (spit f bad)
          (is (str/includes? (str (refusal #(files/sync-dir conn dir))) says)))
        (spit f s)))
    (testing "read into another project"
      (let [other (files/project (str dbname "_2") (into {} (for [p ["src/a/util.clj" "src/a/core.clj" "src/b/app.clj" decisions/path]] [p (slurp (io/file dir p))])))
            plain (fn [db rev] (set (map (juxt :decision/name :decision/why :decision/where (comp count :decision/about)) (decisions-at db rev))))]
        (is (= (plain (clodolt/db conn) c) (plain (clodolt/db other) "main")))
        (is (= 2 (count (plain (clodolt/db other) "main"))))))
    (testing "no file, no decision"
      (io/delete-file f)
      (files/sync-dir conn dir)
      (is (= [] (decisions-at (clodolt/db conn) c))))
    (testing "the file is not to be written as one"
      (is (str/includes? (str (refusal #(clodolt/with (clodolt/db conn) [[:files nil {:change/id c :file/path decisions/path}]]))) ":decisions")))))

(deftest between-machines
  (let [where (conj layers '[(contains? #{"x" "a" "b"} "a")])
        conn (files/project dbname sources)
        c (change! conn ["main"] (decide {:decision/name "layers" :decision/where where :decision/about [{:ns/id (ns-id (clodolt/db conn) "main" "a.core")}]}))
        _ (to-main conn c)
        _ (db/drop! (str dbname "_3"))
        there (clodolt/connect {:url "http://in.process" :project dbname :pull (api/local conn)})
        here (clodolt/connect {:database (str dbname "_3")})]
    (clodolt/transact here (clodolt/incoming (clodolt/db here) (clodolt/db there)))
    (is (= where (edn/read-string (:decision/where (decision-at (clodolt/db here) "main" "layers")))))
    (is (= (:commit/id (clodolt/change (clodolt/db conn) "main")) (:commit/id (clodolt/change (clodolt/db here) "main"))))
    (is (= (:decisions (clodolt/graph (clodolt/db conn) "main")) (:decisions (clodolt/graph (clodolt/db here) "main"))))
    (testing "written in a view of the project elsewhere"
      (let [dir (files/new-dir)
            d (clodolt/connect {:directory dir})
            f (io/file dir decisions/path)]
        (clodolt/transact d (clodolt/view (clodolt/db d) there "main"))
        (spit f (str/replace (slurp f) "(under ?unit \"src/b/\")" "(under ?unit \"src/c/\")"))
        (let [{:keys [operation]} (clodolt/transact there (clodolt/edits (clodolt/db d) there))]
          (is (str/includes? (:decision/where (decision-at (clodolt/db conn) (:op/change operation) "layers")) "src/c/")))))
    (testing "an enforced one is kept to by a push"
      (let [id (:decision/id (decision-at (clodolt/db conn) "main" "layers"))]
        (to-main conn (change! conn ["main"] (redecide id {:decision/enforced? true})))
        (clodolt/transact here (clodolt/incoming (clodolt/db here) (clodolt/db there)))
        (let [db (clodolt/db here)
              bad (change! here ["main"] (write (unit-id db "main" "b.app" "main") "(defn main [] (a.util/helper 1))"))
              open (clodolt/connect {:database (str dbname "_3") :immutable #{}})]
          (clodolt/transact open [[:branches {:branch/name "main"} {:branch/change bad}]])
          (is (str/includes? (str (refusal #(clodolt/transact there (clodolt/outgoing (clodolt/db open) (clodolt/db there))))) "is against")))))))
