(ns robertluo.clodolt.clojure.excerpt-test
  "What is taken of a project for some definitions to run by themselves."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.excerpt :as excerpt]
            [robertluo.clodolt.clojure.graphs :as graphs]))

(defn- forms "The text of a file with these forms." [& forms] (str (str/join "\n\n" forms) "\n"))

(defn- taken
  "What `names`, `a.x/f`, take of `files` on `platform`, by namespace: lines."
  [files platform & names]
  (let [g (graphs/graph files)
        ids (for [n names :let [[ns nm] (str/split n #"/")]] (graphs/var-id g ns nm))
        {:keys [namespaces outside]} (excerpt/excerpt g platform ids)]
    {:text (into {} (map (fn [{:keys [ns units]}] [ns (into [] (mapcat (comp str/split-lines :text)) units)])) namespaces)
     :names (into {} (map (fn [{:keys [ns units]}] [ns (mapv :name units)])) namespaces)
     :outside (into {} (map (juxt :name :by)) outside)}))

(defn- of-one "The text taken of `code`, all in namespace a.x, for a.x/f." [code & [platform]]
  (get-in (taken {"src/a/x.cljc" (str "(ns a.x)\n\n" code "\n")} (or platform :cljs) "a.x/f") [:text "a.x"]))

(deftest only-what-is-reached
  (let [r (taken {"src/a/parts.cljc" (forms "(ns a.parts\n  (:require [clojure.string :as str]\n            [a.other :as other]))" "(defn badge \"A mark.\" [k] (let [n (name k)] (str/upper-case n)))" "(defn never [] (other/x))")
                  "src/a/other.cljc" (forms "(ns a.other)" "(defn x [] 1)")
                  "src/a/page.cljc" (forms "(ns a.page\n  \"Pages.\"\n  (:require [a.parts :as parts]\n            [a.other :as other]))" "(def order {:high 0})" "(defn page [data ui] [(order data) (parts/badge ui)])" "(defn unused [] (other/x))")}
                 :cljs "a.page/page")]
    (is (= {"a.parts" ["a.parts" "a.parts/badge"] "a.page" ["a.page" "a.page/order" "a.page/page"]} (:names r)) "in the order of the files")
    (is (= "(ns a.page \"Pages.\" (:require [a.parts :as parts]))" (get-in r [:text "a.page" 0])) "what is not there is not required")
    (is (= "(ns a.parts (:require [clojure.string :as str]))" (get-in r [:text "a.parts" 0])))
    (testing "what it uses of others, and which of it does"
      (is (= ["a.parts/badge"] (get-in r [:outside "clojure.string/upper-case"]) (get-in r [:outside "clojure.core/name"])))
      (is (= ["a.page/page" "a.parts/badge"] (get-in r [:outside "clojure.core/defn"]))))))

(deftest what-runs-of-a-definition
  (is (= ["(ns a.x)" "(defn f [x] x)"] (of-one (forms ";; Says it.\n(defn f\n  {:examples {[1] 1}}\n  ;; so\n  [x] #_no x)" "(comment (f 1))")))
      "no comments, no examples")
  (is (= ["(ns a.x)" "(defn f [] 1)"] (of-one (forms "(defn f [] 1)" "^:rct/test\n(comment (f))" "(defn g [] 1)"))) "nor metadata of a comment")
  (is (= ["(ns a.x)" "(declare g)" "(defn f [] (g))" "(defn g [] 1)"] (of-one (forms "(defn e [] 1)" "(declare g)" "(defn f [] (g))" "(defn g [] 1)"))) "without what that stands under")
  (is (= ["(ns a.x)" "(declare g)" "(defn f [] (g))" "(defn g [] 1)"] (of-one (forms "(declare g)" "(defn f [] (g))" "(defn g [] 1)"))) "a declare of what is there")
  (is (= ["(ns a.x)" "(defn f [] 1)"] (of-one (forms "(declare g)" "(defn e [] (g))" "(defn f [] 1)" "(defn g [] 1)"))) "and not of what is not")
  (is (= ["(ns a.x)" "(defmulti f :k)" "(defmethod f :a [_] 1)"] (of-one (forms "(defmulti f :k)" "(defmethod f :a [_] 1)" "(defn g [] 1)"))) "a multimethod's methods"))

(deftest as-a-platform-reads-it
  (let [code (forms "(defn a [] 1)" "(defn b [] 2)" "(defn f [] [#?(:clj (a) :cljs (b)) #?@(:cljs [1 2]) #?(:clj 3)])")]
    (is (= ["(ns a.x)" "(defn b [] 2)" "(defn f [] [(b) 1 2])"] (of-one code)) "a branch not taken reaches nothing")
    (is (= ["(ns a.x)" "(defn a [] 1)" "(defn f [] [(a) 3])"] (of-one code :clj))))
  (testing "requires that hold there only"
    (let [files {"src/a/x.cljc" (forms "(ns a.x\n  (:require #?(:clj [a.j :as s] :cljs [a.c :as s])))" "(defn f [] (s/go))")
                 "src/a/j.clj" (forms "(ns a.j)" "(defn go [] :j)") "src/a/c.cljs" (forms "(ns a.c)" "(defn go [] :c)")}]
      (is (= {"a.x" ["(ns a.x (:require [a.c :as s]))" "(defn f [] (s/go))"] "a.c" ["(ns a.c)" "(defn go [] :c)"]} (:text (taken files :cljs "a.x/f"))))
      (is (= {"a.x" ["(ns a.x (:require [a.j :as s]))" "(defn f [] (s/go))"] "a.j" ["(ns a.j)" "(defn go [] :j)"]} (:text (taken files :clj "a.x/f")))))))

(deftest how-names-are-had
  (let [y (forms "(ns a.y)" "(defn g [] 1)" "(defn h [] 1)")
        x (fn [head f] (get-in (taken {"src/a/y.cljc" y "src/a/x.cljc" (forms (str "(ns a.x\n  (:require " head "))") f "(defn other [] (h))")} :cljs "a.x/f") [:text "a.x"]))]
    (is (= ["(ns a.x (:require [a.y :refer [g]]))" "(defn f [] (g))"] (x "[a.y :refer [g h]]" "(defn f [] (g))")) "of names referred those used")
    (is (= ["(ns a.x (:require [a.y :as-alias y]))" "(defn f [] ::y/k)"] (x "[a.y :as y :refer [h]]" "(defn f [] ::y/k)")) "a namespace that only a keyword names is not loaded")
    (is (= ["(ns a.x (:require [lib.c :as c] [lib.m :as m]))" "(defn f [] (m/go c/x))"] (x "[lib.c :as c] [lib.m :as m] [lib.n :as n]" "(defn f [] (m/go c/x))")) "a library that is not known is one that may be used")
    (is (= ["(ns a.x)" "(defn f [y] y)"] (x "[a.y :as y] [lib.m :as m]" "(defn f [y] y)")) "a local is no alias")))
