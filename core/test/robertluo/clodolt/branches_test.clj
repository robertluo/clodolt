(ns robertluo.clodolt.branches-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [clojure.test.check :as check]
            [clojure.test.check.generators :as generators]
            [clojure.test.check.properties :as properties]
            [robertluo.clodolt.branches :as branches]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.syntax :as syntax]))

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
  {"j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n" "c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n\n(defn only [x] x)\n"})

(defn- of-x "[requires, printed again, what `f` uses] of namespace x with these clauses and body." [clauses body]
  (let [text (str "(ns x\n  " clauses ")\n\n(defn f [x] " body ")\n")
        g (graphs/graph (assoc others "x.cljc" text)), printed (graphs/text g "x.cljc")]
    (is (= (graph/canonical g) (graph/canonical (graphs/graph (assoc others "x.cljc" printed)))) "read again, it is the same")
    [(mapv (fn [{:keys [edge literal]}] (if edge (into [(:target edge)] (remove nil?) [(:alias edge) (:on edge) (:unless edge) (when (:macros? edge) :macros)]) (syntax/node->str literal)))
           (get-in (graph/canonical g) [:requires "x"]))
     (str/replace (subs printed 0 (str/index-of printed "\n\n")) #"\s+" " ")
     (set (for [u (vals (:units g)) :when (= (graphs/var-id g "x" "f") (:var u)), n (mapcat #(tree-seq :children :children %) (:items u))
                :let [v (get-in g [:vars (:target-var n)])] :when (and v (= "go" (:name v)))]
            (get-in g [:namespaces (:ns v) :name])))]))

(deftest requires-on-a-platform
  (testing "a clause that would be empty somewhere is in the conditional: Clojure refuses it"
    (doseq [clauses ["(:require #?(:cljs [c.s :as s]))" "#?(:cljs (:require [c.s :as s]))"]]
      (is (= [[["c.s" "s" :cljs]] "(ns x #?(:cljs (:require [c.s :as s])))" #{"c.s"}] (of-x clauses "#?(:cljs (s/go x))"))))
    (is (= [[["c.s" "s" :cljs] "#?(:cljs [\"react\" :as r])"] "(ns x #?(:cljs (:require [c.s :as s] [\"react\" :as r])))"]
           (pop (of-x "(:require #?@(:cljs [[c.s :as s] [\"react\" :as r]]))" "x")))))
  (is (= [[["j.s" "j"] ["c.s" "s" :cljs]] "(ns x (:require [j.s :as j] #?(:cljs [c.s :as s])) #?(:clj (:import (java.util Date))))" #{"j.s"}]
         (of-x "(:require [j.s :as j])\n  #?(:cljs (:require [c.s :as s]) :clj (:import (java.util Date)))" "(j/go x)")))
  (testing "an alias of two namespaces: neither is what the name is, so it stays as written"
    (is (= [[["j.s" "s" :clj] ["c.s" "s" :cljs]] "(ns x (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))" #{}]
           (of-x "(:require #?(:clj [j.s :as s] :cljs [c.s :as s]))" "(s/go x)")
           (of-x "(:require [#?(:clj j.s :cljs c.s) :as s])" "(s/go x)")))
    (is (= #{} (peek (of-x "(:require #?(:clj [j.s :refer [go]] :cljs [c.s :refer [go]]))" "(go x)")))))
  (testing "nor is a name referred, or all, on one platform"
    (is (= #{} (peek (of-x "(:require #?(:clj [j.s :refer :all]))" "(go x)")))))
  (testing "babashka would find nothing in the clause"
    (is (= "(ns x #?@(:bb [] :clj [(:require j.s)]))" (second (of-x "(:require #?@(:bb [] :clj [[j.s]]))" "x")))))
  (testing "one entry for several, of which one is no namespace, stays as written"
    (is (= [["[#?(:clj j.s :cljs \"x\") :as r]"]] (take 1 (of-x "(:require [#?(:clj j.s :cljs \"x\") :as r])" "x")))))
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
