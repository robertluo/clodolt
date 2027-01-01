(ns robertluo.clodolt.mentions-test
  "What docs say of code: what is to be read again, and what names nothing."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.clojure.unused :as unused]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.mentions :as mentions]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.mentions)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private files
  {"src/a/util.clj" "(ns a.util)\n\n(defn helper [] 1)\n\n(defn other [] 2)\n" "web/src/x.js" "x"
   "src/a/web.clj" "(ns a.web)\n\n(defn page [] 1)\n"})
(def ^:private kind
  {:issue/title {:type :string} :issue/text {:type :text} :issue/about {:type [:ref :var/id :ns/id] :many? true}})
(defn- issue [title v] [:issues nil (merge {:change/id :x :issue/title title} v)])
(defn- start
  "[state change graph] with `issues`."
  [& issues]
  (let [[s {:keys [x]}] (graphs/does (graphs/start files) (into [[:changes nil {:change/id :x :change/parents ["main"]}]
                                                                 [:kinds nil {:change/id :x :kind/name :issues :kind/attributes kind}]] issues))]
    [s x (graphs/at s x)]))

(deftest what-is-to-be-read-again
  (let [g0 (graphs/at (graphs/start files) "main")
        [s x g] (start (issue "names one" {:issue/text "`util/helper` and `util/other`"}) (issue "names all" {:issue/text "`a.util`"}))
        v #(graphs/var-id g "a.util" %), u #(graphs/unit-id g "a.util" %)
        [s] (graphs/does s [[:issues nil {:change/id x :issue/title "about it" :issue/about [{:var/id (v "helper")}]}]
                            [:issues nil {:change/id x :issue/title "about all" :issue/about [{:ns/id (graphs/ns-id g "a.util")}]}]])
        g (graphs/at s x)
        told (fn [& effects] (map (juxt :name :about) (:entities (affected/affected g (graphs/at (first (graphs/does s effects)) x)))))
        gone (fn [] [:definitions {:change/id x :definition/id (u "helper")} nil])]
    (is (some? g0))
    (is (= [["about all" ["a.util"]] ["about it" ["a.util/helper"]] ["names one" ["a.util/helper"]]] (told (graphs/code x (u "helper") "(defn helper [] 9)")))
        "a text that names the namespace says little of what is in it")
    (is (= [] (told (graphs/code x (u "helper") "(defn helper \"Doc.\" [] 1)"))))
    (is (= [] (told [:vars {:change/id x :var/id (v "helper")} {:var/name "aid"}])) "a text follows a new name")
    (is (= [["about all" ["a.util"]] ["about it" ["a.util/helper"]] ["names one" ["a.util/helper"]]] (told (gone))) "what is gone")
    (is (= [] (told (graphs/code x (u "helper") "(defn helper [] 9)") (graphs/code x (u "helper") "(defn helper [] 1)"))))))

(deftest names-that-are-nothings
  (let [names (fn [text] (mapcat :names (mentions/dead-names (peek (start (issue "t" {:issue/text text}))))))]
    (is (= ["util/gone" "a.util/lost"] (names "`util/gone`, `a.util/lost`, `util/helper`, `a.util`")))
    (is (= [] (names "`gone` `clojure.string/join` `str/join` `b.util` `a.util.clj/x y` ")) "a word, a library's, or no name")
    (is (= [] (names "`web/src` `util/*` `web/x.js` `util/`")) "a path, or many")
    (is (= [] (names "```\n`util/gone`\n```\n")) "what is fenced")
    (let [[s x g] (start (issue "One" {:issue/text "`util/helper`"}))
          d (mentions/dead-names (graphs/at (first (graphs/does s [[:definitions {:change/id x :definition/id (graphs/unit-id g "a.util" "helper")} nil]])) x))]
      (is (= [[:issues "One" :issue/text ["util/helper"]]] (map (juxt :kind :name :attribute :names) d)) "one that was something"))))

(deftest what-a-view-calls
  (let [g (graphs/graph {"src/a/b.clj" "(ns a.b)\n\n(defn draw [data ui] data)\n\n(def asks {})\n"})
        view {:entity/id (random-uuid) :view/name "V" :view/draw {:var/id (graphs/var-id g "a.b" "draw")}}
        with (assoc g :kinds {:views {:name :views :attributes {:view/name {:type :string} :view/draw {:type [:ref :var/id]}}}}
                      :entities {:views {(:entity/id view) view}})]
    (is (= ["a.b/asks" "a.b/draw"] (map :name (unused/unused mentions/called g))))
    (is (= ["a.b/asks"] (map :name (unused/unused mentions/called with))) "is used")))
