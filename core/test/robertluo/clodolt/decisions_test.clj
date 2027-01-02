(ns robertluo.clodolt.decisions-test
  "Decisions: kept with the code, merged, printed and read back. What is against
  them is in `findings-test`."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.toy :refer [refused]]
            [robertluo.clodolt.clojure.view :as view]))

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

(def ^:private s0 (graphs/start sources))
(def ^:private g0 (graphs/at s0 "main"))
(def ^:private helper {:var/id (graphs/var-id g0 "a.util" "helper")})
(def ^:private run {:var/id (graphs/var-id g0 "a.core" "run")})
(def ^:private util {:ns/id (graphs/ns-id g0 "a.util")})
(def ^:private core {:ns/id (graphs/ns-id g0 "a.core")})

(defn- at [s rev] (into {} (map (juxt :decision/name identity)) (graphs/entities s rev :decisions)))
(defn- text [g] (decisions/text g view/conflict-tag))
(defn- decide [v] (fn [c] [:decisions nil (assoc v :change/id c)]))
(defn- redecide [id v] (fn [c] [:decisions {:change/id c :decision/id id} v]))
(defn- write [ns nm code] (fn [c] (graphs/code c (graphs/unit-id g0 ns nm) code)))
(defn- remove-helper [c] [:definitions {:change/id c :definition/id (graphs/unit-id g0 "a.util" "helper")} nil])
(def ^:private unused (write "a.core" "run" "(defn run [x] x)"))
(defn- does [s & effects] (first (graphs/does s effects)))

(deftest kept-with-the-code
  (let [[s c] (graphs/change s0 ["main"] (decide {:decision/id :d :decision/name "layers" :decision/why "So that a \"b\"\nis small."
                                                  :decision/about [helper util] :decision/where layers}))
        {id :decision/id :as d} (get (at s c) "layers")
        try-it (fn [v] (does s ((decide v) c)))]
    (is (= {:change/id c :decision/id id :decision/name "layers" :decision/why "So that a \"b\"\nis small."} (dissoc d :decision/about :decision/where)))
    (is (= layers (edn/read-string (:decision/where d))))
    (is (= #{helper util} (set (:decision/about d))))
    (is (= "[(uses ?unit ?v)]" (:decision/where (get (at (does s ((redecide id {:decision/where "[(uses ?unit ?v)]"}) c)) c) "layers"))) "written as text too")
    (refused #"exists" (try-it {:decision/name "layers"}))
    (refused #"Nothing" (try-it {:decision/name "x" :decision/about [{:var/id (random-uuid)}]}))
    (refused #"rule" (try-it {:decision/name "x" :decision/enforced? true}))
    (refused #"No predicate" (try-it {:decision/name "x" :decision/where '[[(slurp ?unit)]]}))
    (refused #":decisions" (does s [:files nil {:change/id c :file/path decisions/path}]))
    (is (= [util] (:decision/about (get (at (does s (unused c) (remove-helper c)) c) "layers"))) "what is gone is not what it is about")
    (is (= g0 (graphs/at (does s ((redecide id nil) c)) c)) "deleted, there is no trace of it")))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.decisions)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private reports '[{"src/b/app.clj" [(ns b.app (:require [a.util :as u])) (def ^:private x (u/f))] "src/a/util.clj" [(ns a.util) (defn f [])]}])
(def ^:private reports-text
  "[{\"src/a/util.clj\" [(ns a.util)\n                    (defn f [])]\n  \"src/b/app.clj\" [(ns b.app (:require [a.util :as u]))\n                   (def ^{:private true} x (u/f))]}]")

(deftest examples-of-a-rule
  (let [[s c] (graphs/change s0 ["main"] (decide {:decision/name "layers" :decision/where layers :decision/reports reports :decision/passes '[{"a.clj" [(ns a)]}]}))
        id (:decision/id (get (at s c) "layers"))
        now (fn [v] (select-keys (get (at (does s ((redecide id v) c)) c) "layers") [:decision/where :decision/reports :decision/passes]))
        passes {:decision/passes "[{\"a.clj\" [(ns a)]}]"}]
    (is (= (assoc passes :decision/reports reports-text :decision/where (pr-str layers)) (now {})) "they are data, and told as text")
    (is (= (now {}) (now {:decision/reports reports-text})) "which may be written")
    (is (= (assoc passes :decision/where (pr-str layers)) (now {:decision/reports nil})))
    (is (= {} (now {:decision/where nil})) "none without a rule")
    (testing "what are none"
      (doseq [[bad says] [["[]" #"not \[\]"] ['[{}] #"not"] ['[{"a.txt" [(ns a)]}] #"a.txt"] ['[{"a.clj" "(ns a)"}] #"vector of forms"] ['[{"a.clj" [a]}] #"lists"] ["[{" #"do not read"]]]
        (refused says (now {:decision/reports bad})))
      (refused #"has examples" (does s ((decide {:decision/name "x" :decision/reports reports}) c))))
    (testing "in a directory"
      (let [d (graphs/shown graphs/empty-directory s c)
            typed (fn [from to] (let [text (get-in d [:files decisions/path :text])]
                                  (assert (str/includes? text from))
                                  (get (at (does s (first (graphs/typed (assoc-in d [:files decisions/path :text] (str/replace text from to))))) c) "layers")))]
        (is (= [] (graphs/typed d)) "a view is what it shows")
        (is (str/includes? (:decision/reports (typed "(def ^{:private true} x" "(def x")) "(def x (u/f))") "metadata is part of it")
        (is (= [id nil] ((juxt :decision/id :decision/passes) (typed ":passes [{\"a.clj\" [(ns a)]}]" ""))))))
    (testing "merged, each as its own"
      (let [[s a] (graphs/change s [c] (redecide id {:decision/reports nil})), [s b] (graphs/change s [c] (redecide id {:decision/passes '[{"b.clj" [(ns b)]}]}))
            [s m] (graphs/change s [a b])]
        (is (= {:decision/passes "[{\"b.clj\" [(ns b)]}]"} (select-keys (get (at s m) "layers") [:decision/reports :decision/passes])))))))

(deftest what-is-affected-is-read-again
  (let [[s c] (graphs/change s0 ["main"] (decide {:decision/name "one" :decision/about [helper]}) (decide {:decision/name "all" :decision/about [util]})
                             (decide {:decision/name "other" :decision/about [{:ns/id (graphs/ns-id g0 "b.app")}]}))
        about (fn [& edits] (let [[s y] (apply graphs/change s [c] edits)] (affected/affected (graphs/at s c) (graphs/at s y))))
        told (fn [r] (map (juxt :name :about) (:decisions r)))]
    (is (= [["all" ["a.util"]] ["one" ["a.util/helper"]]] (told (about (write "a.util" "helper" "(defn helper [x] (dec x))")))))
    (is (= [] (told (about (write "a.util" "helper" "(defn helper \"Doc.\" [x] (inc x))")))) "how it reads is nothing to it")
    (is (= [["all" ["a.util"]] ["one" ["a.util/helper"]]] (told (about unused remove-helper))) "what is gone")
    (is (= [["one" #{:body}]] (map (juxt :name :how) (:changed (about (redecide (:decision/id (get (at s c) "one")) {:decision/why "!"}))))))))

(deftest merged
  (let [[s base] (graphs/change s0 ["main"] (decide {:decision/name "d" :decision/why "one" :decision/about [helper]}))
        id (:decision/id (get (at s base) "d"))
        both (fn [a b] (let [[s a] (graphs/change s [base] a), [s b] (graphs/change s [base] b)] (graphs/change s [a b])))
        conflicts (fn [s m] (graphs/entities s m :conflicts))]
    (testing "what each side did"
      (let [[s m] (both (redecide id {:decision/why "two"}) (redecide id {:decision/where layers :decision/about [helper run]}))
            d (get (at s m) "d")]
        (is (empty? (conflicts s m)))
        (is (= ["two" layers #{helper run}] [(:decision/why d) (edn/read-string (:decision/where d)) (set (:decision/about d))]))))
    (testing "the same written on both"
      (let [[s m] (both (redecide id {:decision/why "two"}) (redecide id {:decision/why "three"}))
            [c :as cs] (conflicts s m)
            theirs [:conflicts {:change/id m :conflict/id (:conflict/id c)} {:conflict/take :theirs}]
            tag (view/conflict-tag (:conflict/id c))]
        (is (= 1 (count cs)))
        (is (= ["one" "two" "three"] (map #(get-in c [:conflict/sides % :decision/why]) [:base :ours :theirs])))
        (is (= "two" (:decision/why (get (at s m) "d"))))
        (is (str/includes? (text (graphs/at s m)) tag))
        (testing "a side may be about what is gone since"
          (let [s (does s (unused m) (remove-helper m))]
            (is (str/includes? (text (graphs/at s m)) "three"))
            (is (= [] (:decision/about (get (at (does s theirs) m) "d"))))))
        (testing "resolved by a side"
          (let [s (does s theirs), d (get (at s m) "d")]
            (is (= [true "three" [helper]] [(empty? (conflicts s m)) (:decision/why d) (:decision/about d)]))))
        (testing "or in a directory"
          (let [d (graphs/shown graphs/empty-directory s m)
                s (does s (first (graphs/typed (update-in d [:files decisions/path :text] #(str/join "\n" (remove (fn [l] (str/includes? l tag)) (str/split-lines %)))))))]
            (is (= [] (graphs/typed d)) "a view is what it shows")
            (is (= [true "two"] [(empty? (conflicts s m)) (:decision/why (get (at s m) "d"))]))))))
    (testing "deleted on one side, written on the other, it stays"
      (let [[s m] (both (redecide id nil) (redecide id {:decision/why "two"}))]
        (is (= "two" (:decision/why (get (at s m) "d"))))))
    (testing "one name for two"
      (let [[s m] (both (decide {:decision/name "n" :decision/why "a"}) (decide {:decision/name "n" :decision/why "b"}))]
        (is (= #{"d" "n" "n-2"} (set (keys (at s m)))))))))

(deftest in-a-directory
  (let [[s c] (graphs/change s0 ["main"] (decide {:decision/name "layers" :decision/why "Says \"a\\b\"\nand more." :decision/where layers :decision/about [helper core]})
                             (decide {:decision/name "plain" :decision/why "Because."}))
        d (graphs/shown graphs/empty-directory s c)
        edit (fn [d path from to] (assert (str/includes? (get-in d [:files path :text]) from)) (update-in d [:files path :text] str/replace from to))
        synced (fn [d] (does s (first (graphs/typed d))))
        ids (fn [s] (update-vals (at s c) :decision/id))]
    (is (= [] (graphs/typed d)) "a view is what it shows")
    (let [s2 (synced (edit d decisions/path "Because." "Because of it."))]
      (is (= "Because of it." (:decision/why (get (at s2 c) "plain"))))
      (is (= (ids s) (ids s2))))
    (is (= (get (ids s) "plain") (get (ids (synced (edit d decisions/path "\"plain\"" "\"simple\""))) "simple")) "renamed, it is the same one")
    (testing "what it is about, renamed in the code and not in the file"
      (let [s2 (synced (-> d (edit "src/a/util.clj" "helper" "assist") (edit "src/a/core.clj" "helper" "assist")))]
        (is (= #{{:var/id (graphs/var-id (graphs/at s2 c) "a.util" "assist")} core} (set (:decision/about (get (at s2 c) "layers")))))
        (is (str/includes? (text (graphs/at s2 c)) "a.util/assist") "and then in the file")))
    (doseq [[bad says] [["[{:name 1}]" #":name"] ["[{:name \"x\" :about [no/thing]}]" #"no/thing"] ["[" #"does not read"]
                        ["[{:name \"x\" :where [[(slurp ?unit)]]}]" #"slurp"]]]
      (refused says (synced (assoc-in d [:files decisions/path :text] bad))))
    (testing "read into another project"
      (let [plain (fn [g] (set (map (juxt :name :why :where (comp count :about)) (vals (:decisions g)))))]
        (is (= (plain (graphs/at s c)) (plain (:graph (layout/read-in graphs/known (:files d) {})))))))
    (is (= {} (at (synced (update d :files dissoc decisions/path)) c)) "no file, no decision")))

(deftest a-check-in-the-place-of-a-rule
  (let [[s c] (graphs/change s0 ["main"] (decide {:decision/id :d :decision/name "proved" :decision/why "So." :decision/check :proofs :decision/enforced? true}))
        now (fn [s c] (select-keys (get (at s c) "proved") [:decision/check :decision/where :decision/enforced?]))
        id (:decision/id (get (at s c) "proved"))
        write (fn [v] (now (does s ((redecide id v) c)) c))
        both (fn [a b] (let [[s a] (graphs/change s [c] (redecide id a)), [s b] (graphs/change s [c] (redecide id b)), [s m] (graphs/change s [a b])]
                         [(now s m) (count (graphs/entities s m :conflicts))]))]
    (is (= {:decision/check :proofs :decision/enforced? true} (now s c)))
    (is (= {} (write {:decision/check nil})) "nothing to keep to")
    (is (= {:decision/where (pr-str layers) :decision/enforced? true} (write {:decision/check nil :decision/where layers :decision/enforced? true})))
    (refused #"not both" (write {:decision/where layers}))
    (refused #"examples" (write {:decision/reports reports}))
    (testing "in a directory"
      (let [d (graphs/shown graphs/empty-directory s c)
            s2 (does s (first (graphs/typed (update-in d [:files decisions/path :text] str/replace ":proofs" ":tests"))))]
        (is (= [] (graphs/typed d)) "a view is what it shows")
        (is (= :tests (:decision/check (now s2 c))))
        (refused #"is \{:name" (graphs/typed (update-in d [:files decisions/path :text] str/replace ":proofs" "\"proofs\"")))))
    (testing "merged"
      (is (= [{:decision/check :tests :decision/enforced? true} 0] (both {:decision/check :tests} {:decision/why "Two."})))
      (is (= [{:decision/check :tests :decision/enforced? true} 1] (both {:decision/check :tests} {:decision/check :other}))))
    (testing "a rule on one side and a check on the other: ours, and a conflict"
      (let [[s c] (graphs/change s0 ["main"] (decide {:decision/name "proved"}))
            id (:decision/id (get (at s c) "proved"))
            [s a] (graphs/change s [c] (redecide id {:decision/where layers})), [s b] (graphs/change s [c] (redecide id {:decision/check :proofs}))
            [s m] (graphs/change s [a b]), [s n] (graphs/change s [b a])]
        (is (= [{:decision/where (pr-str layers)} 1] [(now s m) (count (graphs/entities s m :conflicts))]))
        (is (= [{:decision/check :proofs} 1] [(now s n) (count (graphs/entities s n :conflicts))]))))))
