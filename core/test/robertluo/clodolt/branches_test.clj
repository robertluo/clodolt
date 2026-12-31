(ns robertluo.clodolt.branches-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [clojure.test.check :as check]
            [clojure.test.check.generators :as generators]
            [clojure.test.check.properties :as properties]
            [clojure.walk :as walk]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.analysis :as analysis]
            [robertluo.clodolt.branches :as branches]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.sync :as sync]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.uses :as uses]))

(defn- parsed [text] (first (syntax/parse text)))
(defn- told [entries] (mapv (fn [[n at]] [(syntax/node->str n) at]) entries))

(deftest entries-of-a-conditional
  (are [text entries] (= entries (some-> (branches/entries (parsed text)) told))
    "#?(:clj [a] :cljs [b])" [["[a]" {:on :clj}] ["[b]" {:on :cljs}]]
    "#?(:bb [a] :clj [b])" [["[a]" {:on :bb}] ["[b]" {:on :clj :unless [:bb]}]]
    "#?@(:cljs [[a] b] :bb [] :default [c])" [["[a]" {:on :cljs}] ["b" {:on :cljs}] ["c" {:on :default :unless [:cljs :bb]}]]
    "#?(:org.babashka/nbb a :cljs b)" [["a" {:on :org.babashka/nbb}] ["b" {:on :cljs :unless [:org.babashka/nbb]}]]
    "#?(:default a :clj b)" nil
    "#?(:clj a :clj b)" nil
    "#?(:clj ;; why\n a)" nil
    "#?(:clj [a ;; why\n])" nil
    "#?@(:clj a)" nil
    "[a]" nil))

(deftest a-branch-laid-bare
  (let [bared (fn [k text] (branches/bared text (syntax/parse text) k))]
    (are [k text bare] (= bare (bared k text))
      :bb "(a #?(:cljs x :bb (y  z)) b)" "(a                (y  z)  b)"
      :bb "(a #?@(:bb [x ;; c\n y]) b)" "(a          x     \n y   b)"
      :bb "(a #?@(:bb []) b)" "(a             b)"
      :bb "#?(:bb\n(a) ;; b\n)\r\n(c)" "      \n(a)     \n \n(c)"
      :bb "#?(:cljs 1 :bb [#?(:bb a :clj b)]) #?(:clj c)" "               [       a        ]  #?(:clj c)"
      :cljr "#?(:clj [#?(:cljr a)] :cljs b)" "#?(:clj [         a ] :cljs b)")
    (is (= "#?(:clj a      :bb b)" (bared :bb "#?(:clj a      :bb b)")) "babashka takes the first"))
  (are [text ks] (= ks (branches/unread (syntax/parse text)))
    "#?(:clj a :cljs b :default c)" #{}
    "(a #?(:cljs [#?@(:cljr [x])] :bb b))" #{:bb :cljr}
    "#?(:clj a :bb b)" #{}
    "#?(:cljs 1 #_2 :bb 3)" #{:bb}
    "#:bb{:bb 1}" #{}))

(deftest what-a-bare-branch-adds
  (let [text "(ns a.b)\n(defn f [x] (inc x))\n#?(:bb (defn g [y] (dec y)))\n"
        found (analysis/analyze text :cljc)
        more (analysis/analyze-also found [(branches/bared text (syntax/parse text) :bb)])]
    (is (= [#{:clj :cljs} nil] (map #(some-> (get-in found [:usages %]) keys set) [[2 14] [3 21]])))
    (is (= (:usages found) (select-keys (:usages more) (keys (:usages found)))) "what was known stays")
    (is (= #{:clj} (set (keys (get-in more [:usages [3 21]])))) "and is no ClojureScript")
    (is (= [["f"] ["f" "g"]] (map (fn [x] (sort (map (comp str :name) (mapcat val (:defs x))))) [found more])))))

(deftest neighbours-together
  (are [items text] (= text (str/join " " (map syntax/node->str (branches/together (for [[t at] items] [(parsed t) at])))))
    [["[a]" nil] ["[b]" {:on :clj}] ["[c]" {:on :cljs}]] "[a] #?(:clj [b] :cljs [c])"
    [["[b]" {:on :clj}] ["[c]" {:on :clj}] ["[d]" {:on :cljs}] ["[e]" {:on :clj}]] "#?@(:clj [[b] [c]] :cljs [[d]]) #?(:clj [e])"
    [["[b]" {:on :clj :unless [:bb]}]] "#?@(:bb [] :clj [[b]])"
    [["[a]" {:on :bb}] ["[b]" {:on :clj}]] "#?(:bb [a]) #?(:clj [b])"
    [["[a]" {:on :default :unless [:clj]}] ["[b]" {:on :cljs}]] "#?@(:clj [] :default [[a]]) #?(:cljs [b])"
    ;; what no conditional read says, but the API may
    [["[a]" {:on :clj :unless [:cljs]}]] "#?@(:cljs [] :clj [[a]])"))

(def ^:private conditional
  "Generates one, as text, of names not used yet: those are put for %."
  (generators/let [ks (generators/vector-distinct (generators/elements [:clj :cljs :bb :cljr]) {:min-elements 1})
                   more? generators/boolean
                   counts (generators/vector (generators/choose 0 2) 5)]
    (str "#?@(" (str/join " " (map (fn [k n] (str k " [" (str/join " " (repeat n "%")) "]")) (cond-> ks more? (conj :default)) counts)) ")")))

(defn- named [texts] (reduce (fn [t i] (str/replace-first t "%" (str "n" i))) (str/join " " texts) (range 99)))

(defn- there "What of `items` holds on `platform`, in order." [platform items]
  (for [[n at] items :when (branches/holds? at platform)] (syntax/node->str n)))

(defn- items-of [text] (mapcat (fn [n] (or (branches/entries n) [[n nil]])) (syntax/parse text)))

(deftest the-same-on-each-platform
  (is (:pass? (check/quick-check 200
                (properties/for-all [texts (generators/vector (generators/one-of [conditional (generators/return "%")]) 1 5)]
                  (let [items (items-of (named texts)), again (items-of (str/join " " (map syntax/node->str (branches/together items))))]
                    (and (= (told items) (told again))
                         (every? #(= (there % items) (there % again)) [:clj :cljs :bb :cljr]))))))))

(deftest clauses-taken-apart
  (let [split (fn [text] (when-let [{:keys [entries rest]} (branches/split-clause (parsed text) #(cond (str/starts-with? (syntax/node->str %) "(:require ") {}
                                                                                      (str/starts-with? (syntax/node->str %) "(:require-macros ") {:macros? true}))]
                           [(told entries) (some-> rest syntax/node->str)]))]
    (is (= [[["[a]" {:on :clj}] ["b" {:on :clj}] ["[c]" {:on :cljs}]] nil] (split "#?(:clj (:require [a] b) :cljs (:require [c]))")))
    (is (= [[["[a]" {:on :cljs}]] "#?(:clj (:import (x Y)))"] (split "#?(:cljs (:require [a]) :clj (:import (x Y)))")))
    (is (= [[["a" {:on :cljs}] ["m" {:on :cljs :macros? true}]] nil] (split "#?@(:cljs [(:require a) (:require-macros m)])")))
    (is (nil? (split "#?(:bb (:require [a]) :clj (:import (x Y)))")) "babashka would import then")
    (is (nil? (split "#?(:clj (:import (x Y)))")))))

(deftest conditionals-inside
  (are [text entries] (= entries (some-> (branches/inside (parsed text)) told))
    "[#?(:clj a :cljs b) :as x]" [["[a :as x]" {:on :clj}] ["[b :as x]" {:on :cljs}] ["[:as x]" {:on :default :unless [:clj :cljs]}]]
    "[a #?@(:clj [:as x])]" [["[a :as x]" {:on :clj}] ["[a]" {:on :default :unless [:clj]}]]
    "[a :refer [m #?(:clj n :default o)]]" [["[a :refer [m n]]" {:on :clj}] ["[a :refer [m o]]" {:on :default :unless [:clj]}]]
    "[#?(:clj a :cljs b) #?@(:cljs [:as x])]" nil
    "[a]" nil "#?(:clj a)" nil))

;; ---------------------------------------------------------------------------
;; In a graph

(def ^:private others
  {"j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n" "c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n\n(defn only [x] x)\n" "k/s.cljs" "(ns k.s)\n"})

(defn- of-x "[requires, printed again, what `f` uses] of namespace x with these clauses and body." [clauses body]
  (let [text (str "(ns x\n  " clauses ")\n\n(defn f [x] " body ")\n")
        g (graphs/graph (assoc others "x.cljc" text)), printed (graphs/text g "x.cljc")]
    (is (= (graph/canonical g) (graph/canonical (graphs/graph (assoc others "x.cljc" printed)))) "read again, it is the same")
    [(mapv (fn [{:keys [edge literal]}] (if edge (into [(:target edge)] (remove nil?) [(:alias edge) (:on edge) (:unless edge) (when (:macros? edge) :macros)]) (syntax/node->str literal)))
           (get-in (graph/canonical g) [:requires "x"]))
     (str/replace (subs printed 0 (str/index-of printed "\n\n")) #"\s+" " ")
     (set (for [u (vals (:units g)) :when (= (graphs/var-id g "x" "f") (:var u)), n (mapcat #(tree-seq :children :children %) (:items u))
                v (map (:vars g) (graph/named n)) :when (= "go" (:name v))]
            (get-in g [:namespaces (:ns v) :name])))]))

(deftest requires-on-a-platform
  (testing "a clause that would be empty somewhere is in the conditional: Clojure refuses it"
    (doseq [clauses ["(:require #?(:cljs [c.s :as s]))" "#?(:cljs (:require [c.s :as s]))"]]
      (is (= [[["c.s" "s" :cljs]] "(ns x #?(:cljs (:require [c.s :as s])))" #{"c.s"}] (of-x clauses "#?(:cljs (s/go x))"))))
    (is (= [[["c.s" "s" :cljs] "#?(:cljs [\"react\" :as r])"] "(ns x #?(:cljs (:require [c.s :as s] [\"react\" :as r])))"]
           (pop (of-x "(:require #?@(:cljs [[c.s :as s] [\"react\" :as r]]))" "x")))))
  (is (= [[["j.s" "j"] ["c.s" "s" :cljs]] "(ns x (:require [j.s :as j] #?(:cljs [c.s :as s])) #?(:clj (:import (java.util Date))))" #{"j.s"}]
         (of-x "(:require [j.s :as j])\n  #?(:cljs (:require [c.s :as s]) :clj (:import (java.util Date)))" "(j/go x)")))
  (testing "an alias of two namespaces: the name is both"
    (is (= [[["j.s" "s" :clj] ["c.s" "s" :cljs]] "(ns x (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))" #{"j.s" "c.s"}]
           (of-x "(:require #?(:clj [j.s :as s] :cljs [c.s :as s]))" "(s/go x)")
           (of-x "(:require [#?(:clj j.s :cljs c.s) :as s])" "(s/go x)")))
    (is (= #{"j.s" "c.s"} (peek (of-x "(:require #?(:clj [j.s :refer [go]] :cljs [c.s :refer [go]]))" "(go x)"))))
    (is (= #{"j.s"} (peek (of-x "(:require #?(:clj [j.s :refer :all]))" "(go x)")))))
  (testing "babashka would find nothing in the clause"
    (is (= "(ns x #?@(:bb [] :clj [(:require j.s)]))" (second (of-x "(:require #?@(:bb [] :clj [[j.s]]))" "x")))))
  (testing "one entry for several, of which one is no namespace, stays as written"
    (is (= [["[#?(:clj j.s :cljs \"x\") :as r]"]] (take 1 (of-x "(:require [#?(:clj j.s :cljs \"x\") :as r])" "x")))))
  (testing "nothing, when it is not known what it is on one of them: a rename might break that"
    (is (= #{} (peek (of-x "(:require #?(:clj [j.s :as s] :cljs [k.s :as s]))" "(s/go x)")))))
  (testing "what ClojureScript has under another name is no other"
    (is (= #{"clojure.test"}
           (let [g (graphs/graph {"x.cljc" "(ns x (:require [clojure.test :as t]))\n(defn f [x] (t/is x))\n"})]
             (set (for [u (vals (:units g)), i (:items u), n (tree-seq :children :children i), v (map (:vars g) (graph/named n)) :when (= "is" (:name v))]
                    (get-in g [:namespaces (:ns v) :name])))))))
  (testing "a macro on one of them: what it is given is not followed"
    (let [used (fn [head] (let [g (graphs/graph (assoc others "c/m.clj" "(ns c.m)\n(defmacro go [x] x)\n"
                                                       "x.cljc" (str "(ns x (:require #?(:clj [j.s :as s] :cljs [c.m :as s :include-macros true])))\n(defn g [] 1)\n(defn f [] (" head " (g)))\n")))]
                            (contains? (uses/referred (get-in g [:units (graphs/unit-id g "x" "f")])) (graphs/var-id g "x" "g"))))]
      (is (used "do")) (is (not (used "s/go")))))
  (testing "one namespace, required more than once"
    (is (= [[["j.s" "s"] ["j.s" :clj]] "(ns x (:require [j.s :as s] #?(:clj [j.s :refer [go]])))" #{"j.s"}]
           (of-x "(:require [j.s :as s] #?(:clj [j.s :refer [go]]))" "(s/go x)")))
    (is (= [["j.s" "s" :clj] ["j.s" :default [:clj]]] (first (of-x "(:require [j.s #?@(:clj [:as s])])" "x"))))
    (is (= [[["j.s" "a" :clj] ["j.s" "b" :cljs]] #{"j.s"}]
           ((juxt first peek) (of-x "(:require #?(:clj [j.s :as a] :cljs [j.s :as b]))" "#?(:clj (a/go x) :cljs (b/go x))")))
        "code is told by the first alias; by the other it stays as written"))
  (testing "for macros"
    (is (= [[["j.s" "j"] ["j.s" "j" :cljs :macros]] "(ns x (:require [j.s :as j]) #?(:cljs (:require-macros [j.s :as j])))" #{"j.s"}]
           (of-x "#?(:cljs (:require-macros [j.s :as j]))\n  (:require [j.s :as j])" "(j/go x)"))))
  (testing "for macros, of which something is no edge: all stays as written"
    (doseq [macros ["(:require-macros [j.s :as j] [j.s :as i])" "(:require-macros [j.s :refer 1])"]]
      (is (= [[["c.s"]] (str "(ns x (:require c.s) #?(:cljs " macros "))")] (pop (of-x (str "(:require c.s)\n  #?(:cljs " macros ")") "x"))))))
  (is (= [[["j.s"]] "(ns x (:require [j.s :refer [go]]))" #{"j.s"}] (of-x "(:require [j.s :refer (go)])" "(go x)")) "a list refers as a vector does")
  (testing "what is no namespace stays as written"
    (is (= ["#?(:cljs [\"react\" :as r] :clj [\"x\"])" ["j.s"]]
           (first (of-x "(:require #?(:cljs [\"react\" :as r] :clj [\"x\"]) j.s)" "x"))))))

;; ---------------------------------------------------------------------------
;; Renaming what is another var on another platform

(def ^:private two
  "Generates code of names that are other vars on each platform, or only on one."
  (generators/recursive-gen
    (fn [inner]
      (generators/fmap (fn [[wrap a b]] (-> wrap (str/replace "$a" a) (str/replace "$b" b)))
                       (generators/tuple (generators/elements ["(do $a $b)" "(map $a [$b])" "#?(:clj [$a] :cljs [$b])" "[#?@(:cljs [$a]) $b]" "`(x ~[$a])"
                                                               "#?(:bb :b :default [$a])" "(let [s 1] $a)" "{:a [$a]}" "(fn [y] $a)"])
                                         inner inner)))
    (generators/elements ["s/go" "s/both" "both" "#'s/go" "(s/both 1)" "#?(:clj s/one)" "#?(:cljs s/two)" "'s/go" ":k" "#?(:clj j.s/go)"])))

(defn- names-on
  "The code of `text` as `platform` reads it, its names in full."
  [platform text]
  (let [forms (corpus/forms-on #{platform} text)
        specs (mapcat rest (filter #(and (seq? %) (= :require (first %))) (first forms)))
        alias (into {} (for [[n & {:keys [as]}] specs :when as] [(str as) (str n)]))
        refer (into {} (for [[n & {:keys [refer]}] specs, r refer] [r (str n "/" r)]))]
    ;; what is quoted names nothing
    (walk/prewalk (fn [x] (cond (and (seq? x) (= 'quote (first x))) :quoted
                                (and (symbol? x) (namespace x)) (str (alias (namespace x) (namespace x)) "/" (name x))
                                (symbol? x) (refer x (str x))
                                :else x))
                  (rest forms))))

(deftest a-rename-is-one-on-each-platform
  (is (= {:pass? true}
         (select-keys
           (check/quick-check 60
             (properties/for-all [code two, [old new] (generators/elements [["j.s/go" "j.s/run"] ["c.s/go" "c.s/run"] ["c.s/both" "c.s/all"] ["j.s/both" "j.s/all"] ["c.s/two" "c.s/run"]])]
               (let [g (graphs/graph {"j/s.clj" "(ns j.s)\n(defn go [x] x)\n(defn both [x] x)\n(defn one [x] x)\n"
                                      "c/s.cljs" "(ns c.s)\n(defn go [x] x)\n(defn both [x] x)\n(defn two [x] x)\n"
                                      "x.cljc" (str "(ns x (:require #?(:clj [j.s :as s :refer [both]] :cljs [c.s :as s :refer [both]])))\n(defn f [x] " code ")\n")})
                     [n v] (str/split old #"/")
                     before (graphs/text g "x.cljc")
                     after (graphs/text (assoc-in g [:vars (graphs/var-id g n v) :name] (second (str/split new #"/"))) "x.cljc")]
                 (every? (fn [p] (= (walk/postwalk #(if (= old %) new %) (names-on p before)) (names-on p after)))
                         [:clj :cljs]))))
           [:pass? :shrunk]))))

(deftest what-is-another-elsewhere-counts
  (let [files (assoc others "x.cljc" "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn f [x] (s/go x))\n")
        g (graphs/graph files)
        id (graphs/var-id g "c.s" "go")
        changed (:graph (sync/reconcile g (graphs/graph (assoc files "c/s.cljs" "(ns c.s)\n\n(defn go [x] [x])\n\n(defn only [x] x)\n"))))
        renamed (:graph (sync/reconcile g (graphs/graph (assoc files "c/s.cljs" "(ns c.s)\n\n(defn run [x] x)\n\n(defn only [x] x)\n"))))]
    (is (= ["x/f"] (map :name (:direct (affected/affected g changed)))) "in what a change affects")
    (is (= #{id (graphs/var-id g "j.s" "go")} (set (filter #(= "go" (get-in g [:vars % :name])) (uses/referred (get-in g [:units (graphs/unit-id g "x" "f")]))))))
    (is (every? (:vars changed) (mapcat graph/named (mapcat #(tree-seq :children :children %) (mapcat :items (vals (:units changed)))))))
    (let [edited (:graph (sync/reconcile g (graphs/graph (update files "x.cljc" str/replace "(s/go x)" "(s/go [x])"))))]
      (is (every? (:vars edited) (mapcat graph/named (mapcat #(tree-seq :children :children %) (mapcat :items (vals (:units edited))))))
          "an edited unit names the vars there are"))
    (is (= "run" (get-in renamed [:vars id :name])) "a rename made in a file is one")
    (is (str/includes? (graphs/text renamed "x.cljc") ":cljs s/run"))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still used: c.s/go" (sync/reconcile g (graphs/graph (assoc files "c/s.cljs" "(ns c.s)\n")))))))
