(ns robertluo.clodolt.clojure.affected-test
  "What a change affects."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.affected :as affected]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]))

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
  (let [g (graphs/graph sources)
        unit-of (fn [ns nm] (graphs/unit-id g ns nm))
        ;; `edits` are [path from to]
        after (fn [& edits]
                (let [files (reduce (fn [files [path from to]] (assert (str/includes? (files path) from)) (update files path str/replace from to)) sources edits)]
                  (affected/affected g (:graph (sync/reconcile g (graphs/graph files))))))
        [util core shape] ["src/a/util.clj" "src/a/core.clj" "src/a/shape.clj"]]
    (testing "nothing, when nothing is done"
      (is (= {:changed [] :direct [] :reached [] :tests [] :touched #{}} (after))))
    (testing "a body reaches who uses it, and who uses that"
      (let [r (after [util "(inc x)" "(+ 1 x)"])]
        (is (= {"a.util/helper" #{:body}} (hows r)))
        (is (= [["a.core/run" "src/a/core.clj" ["a.util/helper"]]] (map (juxt :name :file :uses) (:direct r))))
        (is (= #{"a.core/start" "a.core-test/starts"} (names (:reached r))))
        (is (= ["a.core-test"] (:tests r)))
        (is (= {:definition/id (unit-of "a.core" "run")} (:in (first (:direct r)))) "`pull` finds it by :in")))
    (testing "arguments are what callers must pass"
      (is (= #{:arguments} (get (hows (after [util "(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))" "(defn helper [x y] (+ x y))"])) "a.util/helper")))
      (is (= #{:arguments} (get (hows (after [util "(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))" "(defn helper ([x] (inc x)) ([x y] (+ x y)))"])) "a.util/helper")))
      (is (= #{:body} (get (hows (after [util "(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))" "(defn helper [n] (inc n))"])) "a.util/helper")) "not what they are called")
      (is (= #{:arguments} (get (hows (after [util "(defn lone [{:keys [a]} & more] [a more])" "(defn lone [{:keys [b]} & more] [b more])"])) "a.util/lone")))
      (is (= #{:arguments} (get (hows (after [util "(defn lone [{:keys [a]} & more] [a more])" "(defn lone [{:keys [a]} more] [a more])"])) "a.util/lone")))
      (is (= #{:arguments} (get (hows (after [shape "(area [this])" "(area [this unit])"])) "a.shape/Shape"))))
    (testing "how it reads, and a name, reach nothing"
      (let [r (after [util "(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))" ";; Yes.\n(defn helper\n  \"Helps a lot.\"\n  [x]\n  (inc x))"])]
        (is (= {"a.util/helper" #{:text}} (hows r)))
        (is (= [[] [] []] ((juxt :direct :reached :tests) r))))
      (let [r (after [util "defn helper" "defn assist"] [core "u/helper" "u/assist"])]
        (is (= {"a.util/assist" #{:renamed}} (hows r)))
        (is (= [[] [] []] ((juxt :direct :reached :tests) r)))))
    (testing "what uses only itself is not said to depend on itself"
      (is (= [] (:direct (after [util "(dec n)" "(- n 1)"])))))
    (testing "what is new, and what is gone, but by who used it"
      (let [r (after [core "\n  (:require [a.util :as u])" ""]
                     [core "(defn run [x] (u/helper x))\n\n" ""]
                     [core "(defn start [x] (run x))" "(defn other [] (stop))\n\n(defn start [x] (other) x)"])]
        (is (= {"a.core/other" #{:added} "a.core/start" #{:body} "a.core/run" #{:removed}} (hows r)))
        (is (= #{"a.core-test/starts"} (names (:direct r))))
        (is (= ["a.core-test"] (:tests r)))))
    (testing "a record's method reaches who calls the protocol's"
      (let [r (after [shape "(* side side)" "(* 2 side)"])]
        (is (= {"a.shape/Square" #{:body}} (hows r)))
        (is (= #{"a.shape/paint" "a.shape-test/paints"} (names (:direct r))))
        (is (= ["a.shape-test"] (:tests r)))))
    (testing "a multimethod's method who calls it; a namespace's fixture its tests"
      (let [r (after [shape "\"a\")" "\"A\")"])]
        (is (= {"a.shape/named" #{:body}} (hows r)))
        (is (= #{"a.shape/label"} (names (:direct r))))
        (is (= #{"a.shape-test/fixture"} (names (:reached r))))
        (is (= ["a.shape-test"] (:tests r)))))
    (testing "another file is told, and nothing said to depend on it"
      (let [r (after ["NOTES" "notes" "more"])]
        (is (= [{:in {:asset/path "NOTES"} :name "NOTES" :file "NOTES" :how #{:body}}] (:changed r)))
        (is (= [] (:direct r)))))
    (testing "the first change adds everything, and tests it"
      (let [r (affected/affected {} g)]
        (is (every? #{#{:added}} (map :how (:changed r))))
        (is (= ["a.core-test" "a.shape-test"] (:tests r)))))
    (testing "what names something that does otherwise, for what tells of it"
      (is (= #{[:var (graphs/var-id g "a.util" "helper")] [:ns (get-in g [:files (:file (get-in g [:units (unit-of "a.util" "helper")])) :ns])]}
             (:touched (after [util "(inc x)" "(+ 1 x)"]))))
      (is (= #{} (:touched (after [util "Helps." "Helps a lot."]))) "not how it reads"))))

(deftest examples
  (let [code (fn [f-examples helper] (graphs/graph {"src/a/b.clj" (str "(ns a.b)\n\n(defn helper [x] " helper ")\n\n(defn made [x] (helper x))\n\n(defn f\n  " f-examples "\n  [x]\n  x)\n\n(defn g [] (f 1))\n")}))
        by-name (fn [r] (update-vals (select-keys r [:changed :direct :reached]) names))
        ;; the graph of other text, its units those of the first
        after (fn [g other] (:graph (sync/reconcile g other)))
        g (code "{:examples {[1] 1}}" "x")]
    (let [r (affected/affected g (after g (code "{:examples {[1] 2}}" "x")))]
      (is (= {"a.b/f" #{:examples}} (hows r)))
      (is (= {:changed #{"a.b/f"} :direct #{} :reached #{}} (by-name r)) "no one depends on them"))
    (is (= #{:examples} (get (hows (affected/affected g (after g (code "" "x")))) "a.b/f")))
    (let [g (code "{:examples {[(helper 1)] 1}}" "x")]
      (is (= {:changed #{"a.b/helper"} :direct #{"a.b/f" "a.b/made"} :reached #{}} (by-name (affected/affected g (after g (code "{:examples {[(helper 1)] 1}}" "(inc x)")))))
          "they depend on what they use, and who uses what they are of does not"))
    (let [g (code "{:examples {[(made 1)] 1}}" "x")]
      (is (= {:changed #{"a.b/helper"} :direct #{"a.b/made"} :reached #{"a.b/f"}} (by-name (affected/affected g (after g (code "{:examples {[(made 1)] 1}}" "(inc x)")))))))))

(deftest parameters-in-conditionals
  (let [how (fn [was is] (let [g (graphs/graph {"a/b.cljc" (str "(ns a.b)\n" was "\n")})]
                           (map :how (:changed (affected/affected g (:graph (sync/reconcile g (graphs/graph {"a/b.cljc" (str "(ns a.b)\n" is "\n")}))))))))]
    (is (= [#{:arguments}] (how "#?(:clj (defn f [x] x))" "#?(:clj (defn f [x y] x))")))
    (is (= [#{:arguments}] (how "#?(:clj (defn f [x] x) :cljs (defn f [x] 1))" "#?(:clj (defn f [x] x) :cljs (defn f [] 1))")) "on one platform")
    (is (= [#{:body}] (how "#?(:clj (defn f [x] x))" "#?(:clj (defn f [x] 1))")))))

(deftest tests-in-conditionals
  (let [files {"a/b.cljc" "(ns a.b (:require [clojure.test :refer [deftest is]]))\n#?(:clj (deftest t (is true)))\n"
               "a/c.cljc" "(ns a.c (:require [clojure.test :refer [deftest is]]))\n#?(:cljs (deftest t (is true)))\n"
               "a/d.cljc" "(ns a.d (:require [clojure.test :refer [deftest is]]))\n#?(:bb (deftest t (is true)))\n"
               "a/e.cljc" "(ns a.e (:require [clojure.test :refer [deftest is]]))\n#?(:cljr (deftest t (is true)))\n"
               "a/f.cljs" "(ns a.f (:require [cljs.test :refer [deftest is]]))\n(deftest t (is true))\n"
               "a/g.clj" "(ns a.g (:require [clojure.test :refer [deftest is]]))\n(deftest t (is true))\n"}
        g (graphs/graph files)
        after (:graph (sync/reconcile g (graphs/graph (update-vals files #(str/replace % "true" "1")))))
        told (fn [& names] (:tests (affected/affected g (cond-> after names (assoc :platforms (into {} (map (fn [n] [n {:name n}])) names))))))]
    (is (= ["a.b" "a.f" "a.g"] (told)) "nothing declared: the JVM's, and files of ClojureScript")
    (is (= ["a.b" "a.c" "a.f" "a.g"] (told :clj :cljs)))
    (is (= ["a.b" "a.d" "a.f" "a.g"] (told :bb)) "babashka reads what is for the JVM")
    (is (= ["a.c" "a.f"] (told :cljs)) "for ClojureScript alone")
    (is (= ["a.f"] (told :cljr)) "nothing runs there")
    (is (= ["a.c" "a.f"] (:tests (affected/affected g (assoc after :platforms {:clj {:name :clj :in #{"b"}} :cljs {:name :cljs :in #{"a"}}})))) "each by its directories")))

(deftest names-resolved-to-nothing
  (let [files {"a/b.clj" "(ns a.b)\n\n(defn f {:examples {[1] 1}} [x] (+ x 1))\n\n(defn g [x] (+ x 2))\n\n(defn h [] (comment (g 1)))\n"
               "a/laws.clj" "(ns a.laws\n  (:require [a.b :as b]\n            [lib.check :as check]\n            [clojure.test :refer [deftest is]]))\n\n(deftest law (is (check/for-all [x 1] (b/g x))))\n"
               "a/made.clj" "(ns a.made\n  (:require [a.b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest examples (doseq [v (vals (ns-interns 'a.b)), [in out] (:examples (meta v))] (is (= out (apply @v in)))))\n"
               "a/dead.clj" "(ns a.dead\n  (:require [a.b :as b]\n            [lib.check :as check]\n            [clojure.test :refer [deftest is]]))\n\n(deftest law (is true) (comment (check/for-all [x 1] (b/g x))))\n"}
        g (graphs/graph files)
        tests (fn [from to] (:tests (affected/affected g (:graph (sync/reconcile g (graphs/graph (update files "a/b.clj" str/replace from to)))))))]
    (is (= ["a.laws"] (tests "(+ x 2)" "(+ 2 x)")) "in a macro not known; not where it never runs")
    (is (= ["a.made"] (tests "(+ x 1)" "(+ 1 x)")) "by the examples of a namespace")))

(deftest what-is-another-elsewhere-counts
  (let [files {"j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n"
               "c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n"
               "x.cljc" "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn f [x] (s/go x))\n"}
        g (graphs/graph files)]
    (is (= ["x/f"] (map :name (:direct (affected/affected g (:graph (sync/reconcile g (graphs/graph (assoc files "c/s.cljs" "(ns c.s)\n\n(defn go [x] [x])\n")))))))))))
