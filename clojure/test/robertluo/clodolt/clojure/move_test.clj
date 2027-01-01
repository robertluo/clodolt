(ns robertluo.clodolt.clojure.move-test
  "Moving a definition to another namespace. What the graph then prints is read
  back, and is to be the same graph: every use resolves to what it did."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.move :as move]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.view :as view]))

(defn- file-id [g path] (some #(when (= path (:path %)) (:id %)) (vals (:files g))))
(defn- text [g path] (view/render g (file-id g path)))
(defn- unit-of [g nm]
  (let [[n v] (str/split nm #"/")
        n (some #(when (= n (:name %)) (:id %)) (vals (:namespaces g)))]
    (some #(when (and (= n (:ns %)) (= v (:name %))) (:unit %)) (vals (:vars g)))))

(defn- build [sources]
  (graph/build (for [[path text] sources] {:path path :text text})
               ;; known to be functions, as a project's dependencies are
               {:externals (assoc @graph/default-externals "clojure.string/trim" {:macro? false} "clojure.set/union" {:macro? false})}))

(defn- moved
  "The texts of `sources` once `nm` is moved to `path`, having checked that they
  read back as the graph that printed them."
  ([sources nm path] (moved sources nm path nil))
  ([sources nm path follows]
   (let [g (build sources)
         g2 (move/definition g (unit-of g nm) path (some->> follows (unit-of g)))
         texts (into {} (for [p (keys sources) :when (file-id g2 p)] [p (text g2 p)]))]
     (is (= (graph/canonical (build texts)) (graph/canonical g2)) "what is printed says the same")
     texts)))

(defn- refusal [sources nm path & [follows]]
  (let [g (build sources)]
    (try (move/definition g (unit-of g nm) path (some->> follows (unit-of g))) nil
         (catch clojure.lang.ExceptionInfo e (ex-message e)))))

(def ^:private util
  (str "(ns a.util\n  (:require [clojure.string :as s]\n            [clojure.set :refer [union]])\n  (:import (java.io File)))\n\n"
       "(defn low [x] x)\n\n(declare helper)\n\n(defn early [x] (helper x))\n\n"
       ";; Helps.\n(defn helper\n  \"Like [[low]].\"\n  [^File x]\n  (if (File. \"a\") (s/trim (low (union x #{::k}))) (helper x)))\n"))

(def ^:private sources
  {"src/a/util.clj" util
   "src/a/text.clj" "(ns a.text)\n\n(defn shout [x] (str x \"!\"))\n"
   "src/a/core.clj" (str "(ns a.core\n  \"Uses [[a.util/helper]].\"\n  (:require [a.util :as u]))\n\n"
                         "(defn run [x] (u/helper x))\n\n(def q 'a.util/helper)\n")
   "src/a/both.clj" "(ns a.both\n  (:require [a.util :as u :refer [helper]]))\n\n(defn go [x] (map helper (u/low x)))\n"})

(deftest uses-follow
  (let [t (moved (update sources "src/a/util.clj" str/replace "(declare helper)\n\n(defn early [x] (helper x))\n\n" "") "a.util/helper" "src/a/text.clj")]
    (testing "where it goes: what it needs is required, as it was, and imported"
      (is (str/includes? (t "src/a/text.clj") "[clojure.string :as s]"))
      (is (str/includes? (t "src/a/text.clj") "[clojure.set :refer [union]]"))
      (is (str/includes? (t "src/a/text.clj") "[a.util :as util]"))
      (is (str/includes? (t "src/a/text.clj") "(java.io File)"))
      (is (str/includes? (t "src/a/text.clj") "(util/low (union x #{:a.util/k}))") "::k is still the same keyword")
      (is (str/includes? (t "src/a/text.clj") ";; Helps.\n(defn helper\n  \"Like [[util/low]].\"")))
    (testing "where it was"
      (is (not (str/includes? (t "src/a/util.clj") "helper")))
      (is (not (str/includes? (t "src/a/util.clj") "clojure.string")) "what only it needed goes"))
    (testing "what uses it"
      (is (str/includes? (t "src/a/core.clj") "(text/helper x)"))
      (is (not (str/includes? (t "src/a/core.clj") "a.util")) "its full name too, in a docstring and quoted")
      (is (str/includes? (t "src/a/core.clj") "'a.text/helper"))
      (is (str/includes? (t "src/a/both.clj") "[a.text :refer [helper]]"))
      (is (str/includes? (t "src/a/both.clj") "[a.util :as u]")))))

(deftest declares-stay-behind
  (let [src {"src/a/util.clj" "(ns a.util)\n\n(declare helper other)\n\n(defn early [x] (helper (other x)))\n\n(defn helper [x] x)\n\n(declare late)\n\n(defn other [x] (late x))\n\n(defn late [x] x)\n"
             "src/a/text.clj" "(ns a.text)\n"}
        t (moved src "a.util/helper" "src/a/text.clj")]
    (is (str/includes? (t "src/a/util.clj") "(declare other)"))
    (is (str/includes? (t "src/a/util.clj") "(declare late)"))
    (is (not (str/includes? (t "src/a/text.clj") "declare")))
    (is (str/includes? (t "src/a/util.clj") "(text/helper (other x))"))))

(deftest bare-names-stay-what-they-were
  (let [src {"src/a/util.clj" "(ns a.util\n  (:refer-clojure :exclude [update]))\n\n(defn update [x] x)\n\n(defn helper [x] x)\n"
             "src/a/text.clj" "(ns a.text\n  (:require [a.util :as u]))\n\n(defn f [helper] (u/helper helper))\n\n(defn g [x] (update x :a inc))\n"}]
    (testing "a local of its name"
      (is (str/includes? ((moved src "a.util/helper" "src/a/text.clj") "src/a/text.clj") "(a.text/helper helper)")))
    (testing "a name of the language's"
      (is (str/includes? ((moved src "a.util/update" "src/a/text.clj") "src/a/text.clj") "(clojure.core/update x :a inc)")))))

(deftest its-place
  (let [src {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] x)\n"
             "src/a/text.clj" "(ns a.text\n  (:require [a.util :as u]))\n\n(defn a [x] x)\n\n(defn b [x] (u/helper x))\n\n(defn c [x] x)\n"}
        at (fn [t] (map second (re-seq #"defn (\w+)" (t "src/a/text.clj"))))]
    (is (= ["a" "helper" "b" "c"] (at (moved src "a.util/helper" "src/a/text.clj"))) "before what uses it")
    (is (= ["helper" "a" "b" "c"] (at (moved (update src "src/a/text.clj" str/replace "[x] x)\n\n(defn b" "[x] (u/helper x))\n\n(defn b")
                                             "a.util/helper" "src/a/text.clj"))))
    (is (str/includes? (refusal src "a.util/helper" "src/a/text.clj" "a.text/c") "before it is defined"))))

(deftest what-is-refused
  (let [src {"src/a/util.clj" "(ns a.util\n  (:require [x.y :refer [with-it]]))\n\n(defn- secret [x] x)\n\n(defn open [x] (secret x))\n\n(defn by-var [x] (#'secret x))\n\n(defn lone [x] x)\n\n(defn uses-lone [x] (lone x))\n\n(defrecord R [a])\n\n(defn make [a] (R. a))\n\n(defn hidden [x] (with-it [lone x] lone))\n"
             "src/a/text.clj" "(ns a.text\n  (:require [a.util :as u]))\n\n(defn make [x] (u/open x))\n"
             "src/a/util.cljs" "(ns b.util)\n"
             "src/a/free.clj" "(ns a.free)\n"
             "data.edn" "{}\n"}
        no #(refusal src %1 %2)]
    (is (str/includes? (no "a.util/open" "src/a/free.clj") "a.util/secret, used by a.util/open"))
    (is (str/includes? (no "a.util/secret" "src/a/free.clj") "a.util/secret") "private itself")
    (is (nil? (refusal (update src "src/a/util.clj" str/replace "(defn open [x] (secret x))" "") "a.util/by-var" "src/a/free.clj")) "#' may")
    (is (str/includes? (no "a.util/make" "src/a/text.clj") "has a make already"))
    (is (str/includes? (no "a.util/make" "src/a/free.clj") "class"))
    (is (str/includes? (no "a.util/R" "src/a/free.clj") "class"))
    (is (str/includes? (no "a.util/lone" "src/a/free.clj") "lone in a.util/hidden") "a use or a local: not known")
    (is (str/includes? (no "a.util/open" "src/a/util.cljs") "dialect"))
    (is (str/includes? (no "a.util/open" "data.edn") "namespace"))
    (is (str/includes? (no "a.util/open" "nope.clj") "No file"))
    (testing "a circle, which it names"
      (let [src {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] x)\n\n(defn f [x] (helper x))\n"
                 "src/a/mid.clj" "(ns a.mid\n  (:require [a.util :as u]))\n\n(defn m [x] (u/f x))\n"
                 "src/a/text.clj" "(ns a.text\n  (:require [a.mid :as m]))\n\n(defn t [x] (m/m x))\n"}]
        (is (str/includes? (refusal src "a.util/helper" "src/a/text.clj") "a.util -> a.text -> a.mid -> a.util"))))))

(deftest a-multimethods-methods-are-still-loaded
  (let [src {"src/a/util.clj" "(ns a.util)\n\n(defmulti named :kind)\n\n(defmethod named :a [_] \"a\")\n"
             "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/named x))\n"
             "src/a/text.clj" "(ns a.text)\n"}
        g (build src)
        g2 (move/definition g (unit-of g "a.util/named") "src/a/text.clj" nil)]
    (is (str/includes? (text g2 "src/a/core.clj") "(text/named x)"))
    (is (str/includes? (text g2 "src/a/core.clj") "a.util"))
    (is (str/includes? (text g2 "src/a/util.clj") "(defmethod text/named :a"))))

(deftest referred-on-platforms
  (let [texts (moved {"src/a/util.cljc" "(ns a.util)\n\n(defn helper [x] x)\n\n(defn low [x] x)\n"
                      "src/a/text.cljc" "(ns a.text)\n"
                      "src/a/core.cljc" "(ns a.core\n  (:require #?(:clj [a.util :refer [low]] :cljs [a.util :refer [helper low]])))\n\n(defn run [x] #?(:cljs (helper x)))\n"}
                     "a.util/helper" "src/a/text.cljc")
        core (str/replace (texts "src/a/core.cljc") #"\s+" " ")]
    (is (str/includes? core "(:require #?@(:clj [[a.util :refer [low]]] :cljs [[a.util :refer [low]] [a.text :refer [helper]]]))")
        "referred where it was")))

(deftest what-never-runs-moves
  (let [sources {"src/j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n\n(defn stay [x] x)\n" "src/j/t.clj" "(ns j.t)\n"
                 "src/a/one.cljc" "(ns a.one\n  (:require #?(:clj [j.s :as s])))\n\n(defn f [x] x)\n\n(comment (s/go 1))\n"
                 "src/a/two.cljc" "(ns a.two)\n"}
        flat #(str/trim (str/replace % #"\s+" " "))]
    (is (= "(ns a.two (:require #?(:clj [j.s :as s]))) (defn f [x] x) (comment (s/go 1))"
           (flat ((moved sources "a.one/f" "src/a/two.cljc") "src/a/two.cljc"))) "with what it needs, where it had it")
    (is (= "(ns a.one (:require #?@(:clj [[j.s :as s] [j.t :as t]]))) (defn f [x] x) (comment (t/go 1))"
           (flat ((moved sources "j.s/go" "src/j/t.clj") "src/a/one.cljc"))) "and what it uses")
    (testing "a name in full that nothing requires, as a write leaves it, stays so"
      (let [g (build (assoc sources "src/a/one.cljc" "(ns a.one\n  (:require #?(:clj [j.s])))\n\n(defn f [x] x)\n\n(comment (j.s/go 1))\n"))
            g (assoc-in g [:requires (some #(when (= "a.one" (:name %)) (:id %)) (vals (:namespaces g)))] [])
            after (fn [nm to path] (flat (text (move/definition g (unit-of g nm) to nil) path)))]
        (is (= "(ns a.two) (defn f [x] x) (comment (j.s/go 1))" (after "a.one/f" "src/a/two.cljc" "src/a/two.cljc")))
        (is (= "(ns a.one) (defn f [x] x) (comment (j.t/go 1))" (after "j.s/go" "src/j/t.clj" "src/a/one.cljc")))))))

(deftest one-of-two-moves
  (let [sources {"src/j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n" "src/j/t.clj" "(ns j.t)\n"
                 "src/c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n"
                 "src/a/one.cljc" "(ns a.one\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn both [x] (s/go x))\n"
                 "src/a/two.cljc" "(ns a.two)\n"}
        flat #(str/trim (str/replace % #"\s+" " "))]
    (testing "code that uses both goes with what it needs"
      (is (= "(ns a.two (:require #?(:clj [j.s :as s] :cljs [c.s :as s]))) (defn both [x] (s/go x))"
             (flat ((moved sources "a.one/both" "src/a/two.cljc") "src/a/two.cljc")))))
    (testing "what uses it has it from where it is, and the other from where that was"
      (let [g (build sources), g2 (move/definition g (unit-of g "j.s/go") "src/j/t.clj" nil)]
        (is (= "(ns a.one (:require #?(:clj [j.s :as s] :cljs [c.s :as s]) #?(:clj [j.t :as t]))) (defn both [x] (#?(:clj t/go :cljs s/go) x))"
               (flat (text g2 "src/a/one.cljc")))))
      (let [g (build (assoc sources "src/c/t.cljs" "(ns c.t)\n")), g2 (move/definition g (unit-of g "c.s/go") "src/c/t.cljs" nil)]
        (is (str/ends-with? (flat (text g2 "src/a/one.cljc")) "(#?(:clj s/go :cljs t/go) x))") "the one elsewhere too")))
    (testing "one alias here is two there: it is stored as the conditional that is read"
      (let [sources (assoc sources "src/a/two.cljc" "(ns a.two\n  (:require #?(:cljs [c.s :as cs])))\n")
            g (build sources), g2 (move/definition g (unit-of g "a.one/both") "src/a/two.cljc" nil)
            units #(:units (get-in (graph/canonical %) [:files "src/a/two.cljc"]))]
        (is (str/ends-with? (flat (text g2 "src/a/two.cljc")) "(#?(:clj s/go :cljs cs/go) x))"))
        (is (= (units g2) (units (build (assoc sources "src/a/two.cljc" (text g2 "src/a/two.cljc"))))))))))

(deftest what-may-be-a-macro-stays-so
  ;; one alias here, two there: the call's head is then a conditional
  (let [sources {"src/a/one.cljc" "(ns a.one\n  (:require #?(:clj [lib.b :as l] :cljs [lib.c :as l])))\n\n(defn f [x] (l/x (inc x)))\n"
                 "src/a/two.cljc" "(ns a.two\n  (:require #?(:cljs [lib.c :as c])))\n"}]
    (is (str/includes? (str/replace ((moved sources "a.one/f" "src/a/two.cljc") "src/a/two.cljc") #"\s+" " ")
                       "(#?(:clj l/x :cljs c/x) (inc x))"))))
