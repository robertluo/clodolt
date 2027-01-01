(ns robertluo.clodolt.clojure.reach-test
  "What tests reach, their keys, and whether they ask the world. That they run
  nothing else is checked on this project's own in `reach-traced-test`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.reach :as reach]
            [robertluo.clodolt.clojure.sync :as sync]))

(def ^:private util "(ns a.util)\n\n(defn helper\n  \"Helps.\"\n  [x]\n  (inc x))\n\n(defn other [x] (dec x))\n")
(def ^:private util-test "(ns a.util-test\n  (:require [a.util :as u]\n            [clojure.test :refer [deftest is]]))\n\n(deftest helps (is (= 2 (u/helper 1))))\n\n(deftest others (is (= 0 (u/other 1))))\n")
(def ^:private files {"deps.edn" "{:paths [\"src\" \"test\"]}\n" "src/a/util.clj" util "test/a/util_test.clj" util-test})

(defn- tests [files] (into {} (map (juxt :name identity)) (reach/tests (graphs/graph files))))
(defn- keys-of [files] (update-vals (tests files) :key))
(defn- same
  "The tests whose key is the same with file `path` edited."
  [path from to]
  (assert (str/includes? (files path) from))
  (let [before (keys-of files), after (keys-of (update files path str/replace from to))]
    (set (for [[n k] before :when (= k (after n))] n))))

(deftest keys-follow-the-code-reached
  (let [all #{"a.util-test/helps" "a.util-test/others"}]
    (is (= all (set (keys (tests files)))))
    (is (= (keys-of files) (keys-of files)) "whatever ids things have")
    (is (= #{"a.util-test/others"} (same "src/a/util.clj" "(inc x)" "(+ 1 x)")))
    (is (= #{"a.util-test/others"} (same "test/a/util_test.clj" "(= 2 " "(= 3 ")) "its own code")
    (is (= all (same "src/a/util.clj" "Helps." "Helps a lot.") (same "src/a/util.clj" "(defn other" ";; Yes.\n(defn other")) "not how it reads")
    (is (= #{} (same "deps.edn" "\"src\"" "\"src\" \"more\"")) "how all is loaded")
    (is (= ["a.util-test/helps" "a.util/helper"] (vec (:reaches ((tests files) "a.util-test/helps")))))))

(defn- reaches
  "What test t reaches of a.b, both of these forms, but for itself."
  [code test]
  (let [r ((tests {"src/a/b.clj" (str "(ns a.b)\n\n" code "\n")
                   "test/a/b_test.clj" (str "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.string :as str]\n            [clojure.test :refer [deftest is use-fixtures]]))\n\n" test "\n")})
           "a.b-test/t")]
    (disj (into #{} (map #(str/replace % #"^a\.b/" "")) (:reaches r)) "a.b-test/t")))

(deftest what-is-reached
  (testing "through others"
    (is (= #{"f" "g"} (reaches "(defn g [] 1)\n(defn f [] (g))\n(defn h [] 1)" "(deftest t (is (b/f)))"))))
  (testing "by dispatch"
    (is (= #{"f" "m" "g"} (reaches "(defmulti m :k)\n(defn g [] 1)\n(defmethod m :a [_] (g))\n(defn f [] (m {}))\n(defn h [] 1)" "(deftest t (is (b/f)))")))
    (is (= #{"P" "p" "R" "g"} (disj (reaches "(defprotocol P (p [_]))\n(defn g [] 1)\n(defrecord R [] P (p [_] (g)))" "(deftest t (is (b/p nil)))") "->R" "map->R"))))
  (testing "a method for a library's multimethod, once anything beside it is"
    (is (contains? (reaches "(defn shown [] 1)\n(defn f [] 1)\n(defmethod print-method Long [_ _] (shown))" "(deftest t (is (b/f)))") "shown")))
  (testing "where names are not resolved"
    (is (= #{"f"} (reaches "(defn f [] 1)" "(deftest t (is (thrown? Exception (b/f))))")))
    (is (= #{"f"} (reaches "(defn f [] 1)" "(deftest t (is (thrown-with-msg? Exception #\"\" (b/f))))")))
    (is (= #{"a.b-test/own"} (reaches "(defn own [] 1)" "(defn own [] 1)\n(deftest t (is (thrown? Exception (own))))")))
    (is (contains? (reaches "(defmacro twice [x] `(do ~x ~x))\n(defn f [] 1)" "(deftest t (b/twice (is (b/f))))") "f"))
    (is (= #{"a.b-test/own" "f"} (reaches "(defn f [] 1)" "(defn own [] 1)\n(deftest t (is (str/unheard-of (own) (b/f))))")) "in a call to what may be a macro")
    (is (contains? (reaches "(defrecord R [])" "(deftest t (is (b/->R)))") "R")))
  (testing "a local is no use of what has its name"
    (is (= #{} (reaches "(defn f [] 1)" "(defn own [] 1)\n(deftest t (let [own 1, {:keys [f]} {}] (is own)))")))
    (is (contains? (reaches "(defmacro twice [x] `(do ~x ~x))" "(defn own [] 1)\n(deftest t (let [own 1] (b/twice (own))))") "a.b-test/own") "but where that is not certain: in a macro's call")
    (is (contains? (reaches "(def x 1)" "(defn own [] 1)\n(deftest t (let [own 1] (str/unheard-of (own))))") "a.b-test/own") "in a library's")
    (is (contains? (reaches "(defrecord R [f] Runnable (run [_] (f)))\n(defn f [] 1)" "(deftest t (is (b/->R 1)))") "f") "in a method"))
  (testing "what a fixture runs"
    (is (contains? (reaches "(defn f [] 1)" "(use-fixtures :each (fn [t] (b/f) (t)))\n\n(deftest t (is true))") "f"))))

(defn- why
  "What a test of function f, defined among `code`, asks of the world: {name asks}."
  [code & [require]]
  (->> ((tests {"src/a/b.clj" (str "(ns a.b" require ")\n\n" code "\n")
                "test/a/b_test.clj" "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (b/f)))\n"})
        "a.b-test/t")
       :impure (into {} (map (juxt :name :asks)))))

(deftest what-asks-the-world
  (is (= {} (why "(defn f [] (map inc [1]))")))
  (doseq [[call asks] {"(slurp \"x\")" "clojure.core/slurp", "(rand-int 3)" "clojure.core/rand-int", "(requiring-resolve 'a/b)" "clojure.core/requiring-resolve"
                       "(System/getenv \"A\")" "System/getenv", "(java.time.Instant/now)" "java.time.Instant/now", "(.exists x)" ".exists"
                       "(java.util.Date.)" "java.util.Date.", "(Random.)" "Random.", "(ProcessBuilder. x)" "ProcessBuilder."}]
    (is (= {"a.b/g" [asks]} (why (str "(defn g [x] " call ")\n(defn f [] (g 1))"))) call))
  (doseq [call ["(java.util.Date. 1)" "(Random. 1)" "(random-uuid)" "(.getName x)" "(System/identityHashCode x)" "(let [a (atom 1)] @a)"]]
    (is (= {} (why (str "(defn f [x] " call ")"))) call))
  (let [io "\n  (:require [clojure.java.io :as io])"]
    (is (= {"a.b/f" ["clojure.java.io/reader"]} (why "(defn f [x] (io/reader (io/file x)))" io)))
    (is (= {} (why "(defn f [x] (io/file x))" io)) "a path is no file"))
  (is (= {"a.b/f" ["com.mjdowney.rich-comment-tests.test-runner/run-tests-in-file-tree!"]}
         (why "(defn f [] (rct/run-tests-in-file-tree! :dirs #{\"src\"}))" "\n  (:require [com.mjdowney.rich-comment-tests.test-runner :as rct])"))
      "what runs tests it reads in files goes by what is in them")
  (is (= {"a.b/seen" ["state"]} (why "(def seen (atom {}))\n(defn f [] (swap! seen assoc 1 1))")))
  (is (= {"a.b/seen" ["state"]} (why "(defonce ^:private seen (atom {}))\n(defn f [] @seen)"))))

(deftest what-never-runs
  (let [reaches (fn [src] (set (:reaches ((tests {"src/a/b.clj" (str "(ns a.b)\n\n" src "\n") "test/a/b_test.clj" "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (b/f)))\n"}) "a.b-test/t"))))]
    (doseq [never ["(comment (slurp \"x\") (g))" "^:rct/test (comment (require 'a.b) (g))" "#_(do (slurp \"x\") (g))"]
            src [(str "(defn g [] 1)\n(defn f [] 1)\n" never) (str "(defn g [] 1)\n(defn f [] " never " 1)")]]
      (is (= {} (why src)) src)
      (is (= (reaches "(defn g [] 1)\n(defn f [] 1)") (reaches src)) src))
    (is (= {"a.b/f" ["clojure.core/slurp"]} (why "(defn f [] 1)\n(comment (rand))\n(slurp \"x\")")) "but what stands with it does")
    (is (= {"a.b/f" ["clojure.core/slurp"]} (why "(defn comment-of [x] x)\n(defn f [] (comment-of (slurp \"x\")))")))))

(deftest libraries-called
  (let [called (fn [mark] (reach/libraries (graphs/graph {"src/a/b.clj" (str "(ns a.b\n  (:require [lib.core :as l]\n            [clojure.string :as str]))\n\n(defn " mark " f [x] (l/go (str/trim x)))\n")})))]
    (is (= [["lib.core" ["a.b/f"]]] (map (juxt :name (comp #(map :name %) :by)) (called ""))) "Clojure's own are known")
    (is (= [] (called "^:impure") (called "^{:impure false}")) "a mark says it")))

(deftest marks
  (testing "what cannot be seen to"
    (doseq [f ["(defn ^:impure g [] 1)" "(defn ^{:impure \"It sends.\"} g [] 1)" "(defn- ^:impure ^String g [] 1)" "(defn g \"Doc.\" {:impure true} [] 1)" "(def ^:impure g 1)"]]
      (is (= {"a.b/g" []} (why (str f "\n(defn f [] (g))"))) f)))
  (testing "what does not count"
    (doseq [f ["(defn ^{:impure false} g [] (h))" "(defn g {:impure false} [] (h))"]]
      (is (= {} (why (str "(defn h [] (slurp \"x\"))\n" f "\n(defn f [] (g))"))) f)
      (is (= {"a.b/h" ["clojure.core/slurp"]} (why (str "(defn h [] (slurp \"x\"))\n" f "\n(defn f [] (g) (h))"))) "but reached in another way")))
  (is (= {} (why "(defn ^{:impure false} f [] (slurp \"x\"))")) "nor what it asks itself")
  (testing "a mark is none in what a function takes or does"
    (is (= {} (why "(defn g [{:keys [impure]}] {:impure true})\n(defn f [] (g {:impure true}))")))
    (is (= {} (why "(def g {:impure true})\n(defn f [] g)"))))
  (testing "what is under one that does not count is code all the same"
    (let [key-of (fn [h] (:key ((tests {"src/a/b.clj" (str "(ns a.b)\n\n(defn h [] " h ")\n(defn ^{:impure false} f [] (h))\n")
                                        "test/a/b_test.clj" "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (b/f)))\n"}) "a.b-test/t")))]
      (is (not= (key-of "(slurp \"x\")") (key-of "(slurp \"y\")"))))))

(deftest examples-are-tests
  (let [code (fn [examples & [body]] (str "(ns a.b)\n\n(defn odd [r] (odd? r))\n\n(defn made [] 1)\n\n(defn f\n  \"Doc.\"\n  {:examples " examples "}\n  [x]\n  " (or body "x") ")\n\n(defn g [] (f 1))\n"))
        in (fn [text] (tests {"src/a/b.clj" text "test/a/b_test.clj" "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (b/g)))\n"}))
        now (in (code "{[1] 1, [(made)] odd}"))
        same (fn [other] (set (for [[n t] now :when (= (:key t) (:key (other n)))] n)))]
    (is (= {"a.b/f" true "a.b-test/t" nil} (update-vals now :examples?)))
    (is (= #{"a.b/f" "a.b/made" "a.b/odd"} (into #{} (:reaches (now "a.b/f")))) "what makes arguments and what looks at the return, too")
    (is (= #{"a.b/f" "a.b/g" "a.b-test/t"} (into #{} (:reaches (now "a.b-test/t")))) "who uses it does not run them")
    (is (= #{"a.b-test/t"} (same (in (code "{[1] 2, [(made)] odd}")))))
    (is (= (:key (now "a.b-test/t")) (:key ((in (str/replace (code "{}") "  {:examples {}}\n" "")) "a.b-test/t"))) "nor is another for there being any")
    (is (= #{} (same (in (code "{[1] 1, [(made)] odd}" "(dec x)")))))
    (is (= {"a.b/f" [["a.b/f" ["clojure.core/slurp"]]]} (into {} (for [[n t] (in (code "{[(slurp \"x\")] 1}")) :when (:impure t)] [n (map (juxt :name :asks) (:impure t))]))) "they ask the world, not what they are of")
    (is (= ["a.b/f" "a.b-test/t"] (keep (fn [n] (when (:impure ((in (code "{[1] 1}" "(slurp x)")) n)) n)) ["a.b/f" "a.b-test/t"])) "or it does")))

(deftest where-examples-stand
  (doseq [definition ["(defn ^{:examples {[1] 1}} f [x] x)" "(defn- ^:a ^{:examples {[1] 1}} f [x] x)" "(def ^{:examples {[1] 1}} f identity)" "(defn f {:impure false :examples {[1] 1}} [x] x)"
                      "(defmulti f {:examples {[1] 1}} identity)"]]
    (is (= ["a.b/f"] (map :name (filter :examples? (vals (tests {"src/a/b.clj" (str "(ns a.b)\n\n" definition "\n")}))))) definition))
  (doseq [definition ["(defn f [x] {:examples {[1] 1}})" "(def f {:examples {[1] 1}})" "(defn f [{:keys [examples]}] examples)"]]
    (is (= {} (tests {"src/a/b.clj" (str "(ns a.b)\n\n" definition "\n")})) definition)))

(deftest what-stands-beside-examples-is-the-definitions
  (let [key-of (fn [f] (:key ((tests {"src/a/b.clj" (str "(ns a.b)\n\n" f "\n") "test/a/b_test.clj" "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n(deftest t (is (b/f 1)))\n"}) "a.b-test/t")))]
    (is (= (key-of "(defn ^:dynamic f [x] x)") (key-of "(defn ^:dynamic ^{:examples {[1] 1}} f [x] x)") (key-of "(defn ^{:examples {[1] 1}} ^:dynamic f [x] x)")))
    (is (not= (key-of "(defn f [x] x)") (key-of "(defn ^:dynamic ^{:examples {[1] 1}} f [x] x)")))
    (is (= (key-of "(defn f {:tag String} [x] x)") (key-of "(defn f {:tag String :examples {[1] 1}} [x] x)")))))

(deftest what-no-test-reaches
  (let [src "(ns a.b)\n\n(defn- low [x] (inc x))\n\n(defn tested [x] (low x))\n\n(defn shown {:examples {[1] 1}} [x] x)\n\n(defn forgotten [x] (low x))\n\n(defn half [x] (dec x))\n\n(defn world [x] (spit \"f\" (half x)))\n\n(defn alone [] (slurp \"f\"))\n\n(defn ^{:impure false} said [] (slurp \"g\"))\n"
        test-text "(ns a.b-test\n  (:require [a.b :as b]\n            [a.help :as h]\n            [clojure.test :refer [deftest is]]))\n\n(deftest pure (is (= 2 (b/tested 1))))\n\n(deftest connected (is (b/world (h/used))))\n"
        files {"src/a/b.clj" src "src/a/page.cljs" "(ns a.page)\n\n(defn draw [] 1)\n" "test/a/b_test.clj" test-text "test/a/help.clj" "(ns a.help)\n\n(defn used [] 1)\n\n(defn not-used [] 1)\n"}
        told (fn [xs] (into {} (map (juxt :name #(select-keys % [:impure? :connected?]))) xs))
        g (graphs/graph files)]
    (is (= {"a.b/forgotten" {} "a.b/half" {:connected? true} "a.b/world" {:impure? true :connected? true} "a.b/alone" {:impure? true} "a.b/said" {}} (told (reach/untested g))))
    (is (= [{:definition/id (graphs/unit-id g "a.b" "forgotten")} "src/a/b.clj"] ((juxt :in :file) (first (filter #(= "a.b/forgotten" (:name %)) (reach/untested g))))))
    (testing "where tests stand beside the code, only what holds them is theirs"
      (is (= #{"a.b/f" "a.help/used"} (set (keys (told (reach/untested (graphs/graph {"src/a/b.clj" "(ns a.b)\n\n(defn f [] 1)\n" "src/a/help.clj" "(ns a.help)\n\n(defn used [] 1)\n" "src/a/b_test.clj" "(ns a.b-test\n  (:require [clojure.test :refer [deftest is]]))\n\n(deftest t (is true))\n\n(defn mine [] 1)\n"}))))))))
    (testing "since another graph: what is new, does something else, or was tested"
      (let [since (fn [path from to] (assert (str/includes? (files path) from)) (set (keys (told (reach/untested g (:graph (sync/reconcile g (graphs/graph (update files path str/replace from to)))))))))]
        (is (= #{} (since "src/a/b.clj" "(defn half [x]" ";; Half.\n(defn half [x]")))
        (is (= #{"a.b/half"} (since "src/a/b.clj" "(dec x)" "(/ x 2)")))
        (is (= #{"a.b/more"} (since "src/a/b.clj" "(defn half" "(defn more [] 1)\n\n(defn half")))
        (is (= #{} (since "src/a/b.clj" "(inc x)" "(+ x 1)")) "it is tested")
        (is (= #{"a.b/tested" "a.b/low"} (since "test/a/b_test.clj" "(= 2 (b/tested 1))" "true")))))
    (is (= [] (reach/untested (graphs/graph {}))))))

(deftest what-counts-as-tested
  (let [of (fn [src test] (into {} (map (juxt :name #(select-keys % [:impure? :connected?])))
                                (reach/untested (graphs/graph {"src/a/b.clj" (str "(ns a.b)\n\n" src "\n") "test/a/b_test.clj" (str "(ns a.b-test\n  (:require [a.b :as b]\n            [clojure.test :refer [deftest is]]))\n\n" test "\n")}))))]
    (is (= {} (of "(defn low [] (slurp \"f\"))\n\n(defn ^{:impure false} f [] (low))\n\n(defn g [] (f))" "(deftest t (is (b/g)))")) "what is said not to ask the world does not, whatever it uses")
    (is (= {"a.b/f" {:connected? true}} (of "(defn f {:examples {[(slurp \"x\")] 1}} [x] x)" "(deftest t (is true))")) "examples that ask the world are no pure test")
    (is (= {"a.b/f" {:impure? true :connected? true} "a.b/g" {:impure? true :connected? true}} (of "(defn f [] 1)\n\n(defn g [] 2)\n\n(slurp \"x\")" "(deftest t (is (b/f)))")) "nor is one of what does as it is loaded")))

(deftest an-alias-of-several
  (let [files {"src/a/b.cljc" "(ns a.b)\n\n(defn f [] 1)\n" "src/a/c.cljs" "(ns a.c)\n\n(defn f [] 1)\n"
                   "test/a/b_test.cljc" "(ns a.b-test\n  (:require [clojure.test :refer [deftest is]]\n            #?(:clj [a.b :as b] :cljs [a.c :as b])))\n\n(deftest t (is (b/f)))\n"}
        r ((tests files) "a.b-test/t")]
    (is (= (keys-of files) (keys-of files)) "whatever ids things have")
    (is (= #{"a.b/f" "a.c/f" "a.b-test/t"} (set (:reaches r))) "any of them is what it may use")))

(deftest tests-in-conditionals
  (let [of (fn [& forms] (tests {"a/b.cljc" (str "(ns a.b (:require [clojure.test :refer [deftest is]]))\n" (str/join "\n" forms) "\n")}))
        names (fn [& forms] (set (for [[n t] (apply of forms) :when (not (:nowhere? t))] n)))]
    (testing "are told where the JVM reads them, wherever they stand"
      (is (= #{"a.b/t"} (names "#?(:clj (deftest t (is true)))")) "with the ns form")
      (is (= #{"a.b/u" "a.b/t"} (names "(deftest u (is true))" "#?(:clj (deftest t (is true)))")))
      (is (= #{"a.b/t"} (names "#?(:cljs (deftest u (is true)) :default (deftest t (is true)))")))
      (is (= #{"a.b/t" "a.b/u"} (names "#?@(:clj [(deftest t (is true)) (deftest u (is true))])")))
      (is (= #{"a.b/t" "a.b/u"} (names "#?(:clj (do (deftest t (is true)) #?(:clj (deftest u (is true)) :cljs 1)))")))
      (is (= #{"a.b/t"} (names "#?(:clj ;; why\n (deftest t (is true)))")) "a comment in it")
      (is (= #{} (names "#?(:cljs (deftest t (is true)))" "#?(:bb (deftest u (is true)))" "#?(:clj (comment (deftest v (is true))))")) "not where it does not"))
    (testing "each once"
      (is (= ["a.b/t" "a.b/u"]
             (map :name (reach/tests (graphs/graph {"a/b.cljc" "(ns a.b (:require [clojure.test :refer [deftest is]]))\n(deftest t (is true))\n#?(:clj (deftest u (is true)))\n"}))))))
    (testing "and so are examples"
      (is (= [["a.b/f" true]] (map (juxt :name :examples?) (vals (of "#?(:clj (defn f {:examples {[1] 1}} [x] x))"))))))
    (testing "each of its own key, though of one unit"
      (let [key (fn [t & more] (:key ((apply of (concat more ["#?(:clj (do (deftest t (is 1)) (deftest u (is 1))))"])) t)))]
        (is (distinct? (key "a.b/t") (key "a.b/u")))
        (is (= (key "a.b/t") (key "a.b/t")))
        (is (not= (key "a.b/t" "(defn f [] 1)") (key "a.b/t" "(defn f [] 2)")) "what it stands with counts")))))

(deftest what-is-in-a-conditional-asks
  (let [why (fn [beside & [f]] (into {} (map (juxt :name :asks))
                                     (:impure ((tests {"a/b.cljc" (str "(ns a.b (:require [clojure.test :refer [deftest is]]))\n(deftest t (is (f)))\n" (or f "(defn f [] 1)") "\n" beside "\n")}) "a.b/t"))))]
    (is (= {} (why "#?(:clj (defn g [] (slurp \"x\")))")) "a definition of its own is none of f's")
    (is (= {} (why "#?(:clj (do (defn g [] 1)))")))
    (is (= {"a.b/f" ["clojure.core/slurp"]} (why "#?(:clj (do (defn g [] (slurp \"x\"))))")) "it goes with the unit above it")
    (is (= {"a.b/f" []} (why "#?(:clj (do (defn ^:impure g [] 1)))")) "its mark counts")
    (is (= {"a.b/f" ["state"]} (why "#?(:clj (do (def g (atom 1))))")))
    (is (= {} (why "#?(:clj (do (def ^{:impure false} g (atom 1))))")))
    (is (= {} (why "#?(:clj (do (defn ^{:impure false} g [] (slurp \"x\"))))")) "nor does what it asks")
    (is (= {"a.b/f" ["clojure.core/slurp"]} (why "#?(:clj (do (def ^{:impure false} g (atom 1))))" "(defn f [] (slurp \"x\"))")) "for itself alone")
    (is (= {"a.b/f" ["clojure.core/slurp"]} (why "#?(:clj (do (defn g [] (slurp \"x\"))))" "(defn ^{:impure false} f [] (rand))")))))

(deftest property-tests
  (doseq [[required head] {"[clojure.test.check.clojure-test :refer [defspec]]" "defspec", "[clojure.test.check.clojure-test :as tc]" "tc/defspec"}
          path ["test/a/p_test.clj" "test/a/p_test.cljc"]
          :let [of (fn [body & [n]] (tests {"src/a/util.clj" util
                                            path (str "(ns a.p-test\n  (:require [a.util :as u]\n            " required "\n            [clojure.test.check.properties :as prop]))\n\n(" head " holds " (or n 10) "\n  " body ")\n")}))
                {holds "a.p-test/holds" :as all} (of "(prop/for-all [x gen/nat] (= (inc x) (u/helper x)))")]]
    (testing [head path]
      (is (= ["a.p-test/holds"] (keys all)))
      (is (= [true nil] ((juxt :chance? :impure) holds)) "what it tries is made up")
      (is (contains? (:reaches holds) "a.util/helper"))
      (is (not= (:key holds) (:key (get (of "(prop/for-all [x gen/nat] (= (inc x) (u/helper x)))" 20) "a.p-test/holds")))))))

(defn- told
  "The tests of `files` in a project for `platforms`: [[name platform]], :nowhere for none."
  [platforms files]
  (for [{:keys [name platform nowhere?]} (reach/tests (assoc (graphs/graph files) :platforms platforms))] [name (if nowhere? :nowhere platform)]))

(def ^:private everywhere {:clj {:name :clj} :cljs {:name :cljs} :bb {:name :bb}})

(deftest where-tests-run
  (let [test-in (fn [path & [form]] {path (str "(ns a.b (:require [clojure.test :refer [deftest is]]))\n(defn f [] 1)\n" (or form "(deftest t (is true))") "\n")})
        on (fn [platforms & in] (map second (told platforms (apply test-in in))))]
    (testing "by what reads the file, and what the project says it is for"
      (is (= [:clj] (on nil "b.clj") (on nil "b.cljc")) "the JVM, when it says nothing")
      (is (= [:nowhere] (on nil "b.cljs") (on {:cljs {:name :cljs}} "b.clj")) "what is said is all there is")
      (is (= [:nowhere] (on {:cljr {:name :cljr}} "b.clj")) "nor is it the JVM's when only platforms not known here are")
      (is (= [:clj] (on {:clj {:name :clj} :cljr {:name :cljr}} "b.cljc")))
      (is (= [[:clj :bb] [:cljs] [:clj :cljs :bb]] (map (partial on everywhere) ["b.clj" "b.cljs" "b.cljc"]))))
    (testing "by the branch it stands in"
      (let [of (fn [form] (on everywhere "b.cljc" form))]
        (is (= [:cljs] (of "#?(:cljs (deftest t (is true)))")))
        (is (= [:clj :bb] (of "#?(:clj (deftest t (is true)))")))
        (is (= [:clj] (of "#?(:bb 1 :clj (deftest t (is true)))")))
        (is (= [:cljs] (of "#?(:clj 1 :default (deftest t (is true)))")))
        (is (= [:nowhere] (on nil "b.cljc" "#?(:cljs (deftest t (is true)))")))))
    (testing "in the directories a platform is for"
      (let [web {:clj {:name :clj} :cljs {:name :cljs :in #{"web"}}}]
        (is (= [[:clj :cljs] [:clj] [:nowhere]] (map (partial on web) ["web/b.cljc" "src/b.cljc" "src/b.cljs"])))
        (let [ts (fn [in] (into {} (map (juxt :platform (juxt :directory :key))) (reach/tests (assoc (graphs/graph (test-in "web/b.cljc")) :platforms (assoc-in web [:cljs :in] in)))))
              [here there] (map ts [#{"web"} nil])]
          (is (= [["web" nil] [nil nil]] (map (fn [t] (map first (map t [:cljs :clj]))) [here there])) "which is told")
          (is (= [false true] (map #(= (second (here %)) (second (there %))) [:cljs :clj])) "and in the key: it says by which deps.edn it runs"))))
    (testing "and examples likewise"
      (is (= [["a.b/g" :clj] ["a.b/g" :cljs] ["a.b/g" :bb]] (told everywhere (test-in "b.cljc" "(defn g {:examples {[1] 1}} [x] x)")))))
    (is (= [{:name "a.b/t" :file "b.cljs" :nowhere? true}] (map #(dissoc % :in) (reach/tests (graphs/graph (test-in "b.cljs"))))) "of one that runs nowhere no more is said")))

(deftest a-test-in-any-branch
  (let [all {:clj {:name :clj} :cljs {:name :cljs} :bb {:name :bb}}
        told (fn [platforms src]
               (for [t (reach/tests (assoc (graphs/graph {"src/a/b.cljc" "(ns a.b)\n(defn f [] 1)\n(defn g [] 2)\n"
                                                          "test/a/b_test.cljc" (str "(ns a.b-test (:require [a.b :as b] [clojure.test :refer [deftest is]]))\n" src "\n")})
                                           :platforms platforms))]
                 [(:name t) (or (:platform t) (when (:nowhere? t) :nowhere)) (contains? (:reaches t) "a.b/f")]))
        t "(deftest t (is (= 1 (b/f))))"]
    (is (= [["a.b-test/t" :bb true]] (told all (str "#?(:bb " t ")"))))
    (is (= [["a.b-test/t" :nowhere false]] (told nil (str "#?(:bb " t ")")) (told (assoc all :cljr {:name :cljr}) (str "#?(:cljr " t ")"))) "told of, where it is not run")
    (is (= [["a.b-test/t" :clj true] ["a.b-test/t" :bb true]] (sort-by second #(compare %2 %1) (told all (str "#?(:bb " t " :clj " t ")")))
           (sort-by second #(compare %2 %1) (told all (str "#?(:clj " t " :bb " t ")")))) "once on each, whichever comes first")))

(deftest untested-on-each-platform
  (let [told (fn [platforms files] (into {} (map (juxt :name #(select-keys % [:impure? :connected?]))) (reach/untested (assoc (graphs/graph files) :platforms platforms))))
        files (fn [test] {"src/a/b.cljc" "(ns a.b)\n(defn f [] 1)\n(defn now [] #?(:clj (System/currentTimeMillis) :cljs 2))\n" "src/a/c.cljs" "(ns a.c)\n(defn page [] js/document)\n(defn g [] 1)\n"
                          "test/a/b_test.cljs" (str "(ns a.b-test (:require [a.b :as b] [a.c :as c] [cljs.test :refer [deftest is]]))\n(deftest t (is " test "))\n")})
        cljs {:cljs {:name :cljs}} both (assoc cljs :clj {:name :clj})]
    (is (= {"a.b/f" {} "a.b/now" {:impure? true}} (told nil (files "(b/f)"))) "for the JVM alone: a test of ClojureScript is none, nor is its code told of")
    (is (= {"a.b/now" {} "a.c/g" {} "a.c/page" {:impure? true}} (told cljs (files "(b/f)")) (told both (files "(b/f)")))
        "it is where that is declared; what asks the world on the JVM only has logic elsewhere")
    (is (= {"a.b/f" {} "a.c/g" {}}
           (dissoc (told cljs (files "(b/now)")) "a.c/page") (dissoc (told both (files "(b/now)")) "a.c/page")) "it is pure there")
    (is (= {"a.b/f" {:connected? true} "a.c/page" {:impure? true :connected? true}} (select-keys (told both (files "(+ (b/f) (c/page))")) ["a.b/f" "a.c/page"])))
    (is (= {} (told {:cljr {:name :cljr}} (files "(b/f)"))) "of code that runs nowhere nothing is said")))

(deftest a-key-for-each-platform
  (let [files {"src/a/b.cljc" "(ns a.b)\n(defn f [] #?(:clj 1 :cljs 2))\n" "deps.edn" "{}\n" "bb.edn" "{}\n" "web/package.json" "{}"
               "test/a/b_test.cljc" "(ns a.b-test (:require [a.b :as b] [clojure.test :refer [deftest is]]))\n(deftest t (is (b/f)))\n"}
        ks (fn [files] (into {} (map (juxt :platform :key)) (reach/tests (assoc (graphs/graph files) :platforms everywhere))))
        now (ks files)
        other (fn [path text] (set (for [[p k] (ks (assoc files path text)) :when (not= k (now p))] p)))]
    (is (apply distinct? (vals now)))
    (is (= now (ks files)))
    (is (= #{:clj :cljs :bb} (other "src/a/b.cljc" "(ns a.b)\n(defn f [] #?(:clj 3 :cljs 2))\n") (other "deps.edn" "{:deps {}}\n")))
    (is (= #{:bb} (other "bb.edn" "{:paths []}\n")))
    (is (= #{:cljs} (other "web/package.json" "{\"a\":1}")))
    (is (apply distinct? (vals (ks (dissoc files "bb.edn" "web/package.json")))) "whatever else is the same")))

(deftest clojurescript-is-followed-like-clojure
  (let [reached (fn [code test] (:reaches (first (reach/tests (assoc (graphs/graph {"b.cljs" (str "(ns a.b (:require [cljs.test :refer [deftest is]]))\n" code "\n(deftest t " test ")\n")}) :platforms everywhere)))))]
    (is (= #{"a.b/f" "a.b/t"} (reached "(defn f [] 1)\n(defn own [] 1)" "(let [own 1] (is (= (f) (inc own))))")) "a local is none of what has its name")
    (is (= #{"a.b/f" "a.b/t"} (reached "(defn f [] 1)\n(declare h)\n(defn h [] 1)" "(is (f))")) "to declare is to do nothing")))

(deftest what-asks-the-world-in-clojurescript
  (let [asks (fn [code & [require path]]
               (let [path (or path "b.cljs")]
                 (into {} (for [{:keys [name platform impure]} (reach/tests (assoc (graphs/graph {path (str "(ns a.b (:require [cljs.test :refer [deftest is]]" require "))\n" code "\n(deftest t (is (f)))\n")}) :platforms everywhere))
                                :when (= "a.b/t" name)]
                            [platform (vec (mapcat :asks impure))]))))]
    (doseq [[call name] {"(js/Date.now)" "js/Date.now", "(js/Date.)" "js/Date.", "(new js/Date)" "js/Date.", "(.now js/Date)" "js/Date.now", "(js/Math.random)" "js/Math.random"
                         "(js/fetch \"x\")" "js/fetch", "js/process.env.HOME" "js/process.env.HOME", "(js/require \"fs\")" "js/require", "(js/setTimeout g 1)" "js/setTimeout"
                         "(rand-int 3)" "cljs.core/rand-int", "(system-time)" "cljs.core/system-time"}]
      (is (= {:cljs [name]} (asks (str "(defn f [] " call ")"))) call))
    (doseq [call ["(js/Date. 1)" "(js/Date.UTC 1)" "(instance? js/Date 1)" "(js/Math.floor 1)" "(js/parseInt 1)" "(.exec #\"x\" 1)" "(.list x)" "(js/processed)" "(random-uuid)" "(let [a (atom 1)] @a)"]]
      (is (= {:cljs []} (asks (str "(defn f [x] " call ")"))) call))
    (is (= {:cljs ["state"]} (asks "(def seen (atom 1))\n(defn f [] @seen)")))
    (testing "modules of Node"
      (doseq [[require call] {" [\"fs\" :as fs]" "(fs/readFileSync 1)", " [\"node:fs\" :as fs]" "(fs/readFileSync 1)", " [\"fs\" :refer [readFileSync]]" "(readFileSync 1)", " [fs :as fs]" "(fs/readFileSync 1)"}]
        (is (= {:cljs ["fs/readFileSync"]} (asks (str "(defn f [] " call ")") require)) require))
      (is (= {:cljs []} (asks "(defn f [] (path/join 1))" " [\"path\" :as path]") (asks "(defn f [] (react/x 1))" " [\"react\" :as react]"))))
    (testing "counts where it is asked"
      (let [of (fn [code] (asks code nil "b.cljc"))]
        (is (= {:clj [] :cljs ["js/Date.now"] :bb []} (of "(defn f [] #?(:cljs (js/Date.now) :default 1))")))
        (is (= {:clj ["System/nanoTime"] :cljs ["js/Date.now"] :bb ["System/nanoTime"]} (of "(defn f [] #?(:cljs (js/Date.now) :clj (System/nanoTime)))")))
        (is (= {:clj ["clojure.core/slurp"] :cljs [] :bb ["clojure.core/slurp"]} (of "(defn f [] #?(:clj (slurp \"x\")))")))
        (is (= {:clj ["clojure.core/rand-int"] :cljs ["clojure.core/rand-int"] :bb ["clojure.core/rand-int"]} (of "(defn f [] (rand-int 3))")))
        (is (= {:clj [] :cljs ["cljs.core/rand-int"] :bb []} (of "(defn f [] #?(:cljs (rand-int 3)))")))
        (is (= {:clj [] :cljs ["state"] :bb []} (of "(defn f [] #?(:cljs @seen))\n#?(:cljs (def seen (atom 1)))")))
        (is (= {:clj [] :cljs [] :bb []} (of "(defn ^{:impure false} f [] #?(:cljs (js/Date.now) :clj (System/nanoTime)))")) "or not at all, when it says so")))))

(deftest a-test-no-jvm-runs-tests-nothing-there
  (let [untested (fn [branch] (map :name (reach/untested (graphs/graph {"src/a/b.cljc" "(ns a.b)\n(defn f [] 1)\n"
                                                                        "test/a/b_test.cljc" (str "(ns a.b-test (:require [a.b :as b] [clojure.test :refer [deftest is]]))\n#?(" branch " (deftest t (is (b/f))))\n")}))))]
    (is (= [[] ["a.b/f"]] [(untested ":clj") (untested ":cljs")]))))
