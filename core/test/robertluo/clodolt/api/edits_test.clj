(ns robertluo.clodolt.api.edits-test
  "What writes on the collections of a change's code do to its graph."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [robertluo.clodolt.clojure.text :as text]
            [malli.core :as m]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.clojure.view :as view])
  (:import (clojure.lang ExceptionInfo)))

(def ^:private g
  (graph/build [{:path "src/a/util.clj" :text "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"}
                {:path "src/a/core.clj" :text "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
                {:path "src/a/text.clj" :text "(ns a.text)\n"}]))

(defn- var-of [g nm] (some #(when (= nm (:name %)) %) (vals (:vars g))))
(defn- file-of [g path] (some #(when (= path (:path %)) %) (vals (:files g))))
(defn- text [g path] (some->> (file-of g path) :id (view/render g)))
(defn- does
  "`g` after writes, each [collection query value id]."
  [g & writes]
  (reduce (fn [g [k q v id]] (edits/edited k g q v id)) g writes))
(defmacro ^:private refused [re & body] `(is (~'thrown-with-msg? ExceptionInfo ~re ~@body)))

(def ^:private helper (var-of g "helper"))
(def ^:private id (random-uuid))

(defn- lst [& items] {:node/kind :list :node/items (vec items)})
(defn- vect [& items] {:node/kind :vector :node/items (vec items)})
(defn- sym [s] {:node/kind :symbol :symbol/name s})
(defn- ref-to [s] {:node/kind :ref :ref/name s})
(defn- ref-id [id] {:node/kind :ref :ref/var id})
(defn- defined [nm & body] (apply lst (ref-to "clojure.core/defn") {:node/kind :name :name/new nm} body))

(deftest vars
  (let [t (does g [:vars {} {:var/name "assist"} (:id helper)])]
    (is (str/includes? (text t "src/a/core.clj") "(u/assist x)") "every reference follows")
    (is (str/includes? (text t "src/a/util.clj") "(defn other [x] (assist x))")))
  (refused #"." (does g [:vars {} {:var/name "other"} (:id helper)])))

(deftest definitions
  (testing "a new one, after another"
    (is (re-find #"(?s)defn helper.*\(defn twice \[x\] \(helper \(helper x\)\)\).*defn other"
                 (text (does g [:definitions nil {:definition/file "src/a/util.clj" :definition/follows (:unit helper)
                                                  :definition/form (defined "twice" (vect (sym "x")) (lst (ref-id (:id helper)) (lst (ref-id (:id helper)) (sym "x"))))} id])
                       "src/a/util.clj"))))
  (testing "a reference to another namespace brings its require, and takes it away"
    (let [t (does g [:definitions nil {:definition/file "src/a/util.clj"
                                       :definition/form (defined "joined" (vect (sym "xs")) (lst (ref-to "clojure.string/join") (sym "xs")))} id])]
      (is (str/includes? (text t "src/a/util.clj") "(:require [clojure.string :as string])"))
      (is (str/includes? (text t "src/a/util.clj") "(defn joined [xs] (string/join xs))"))
      (is (= (text g "src/a/util.clj") (text (does t [:definitions {} nil id]) "src/a/util.clj")))))
  (testing "as code"
    (is (str/includes? (text (does g [:definitions {} {:definition/code "(defn helper\n  \"Helps.\"\n  [x]\n  (+ x 2))"} (:unit helper)]) "src/a/util.clj")
                       "(defn helper \"Helps.\" [x] (+ x 2))"))
    (is (str/includes? (text (does g [:definitions nil {:definition/file "src/a/core.clj" :definition/code "(defn twice [x] (u/helper (u/helper x)))"} id]) "src/a/core.clj")
                       "(defn twice [x] (u/helper (u/helper x)))"))
    (refused #"No var a.util/nope" (does g [:definitions nil {:definition/file "src/a/core.clj" :definition/code "(defn bad [x] (u/nope x))"} id])))
  (refused #"." (does g [:definitions {} nil (:unit helper)]))
  (testing "moved, and written there"
    (let [move (fn [v] (does g [:definitions {} (assoc v :definition/file "src/a/text.clj") (:unit helper)]))]
      (is (= "(ns a.text)\n\n(defn helper [x] (inc x))\n" (text (move {}) "src/a/text.clj")))
      (is (= "(ns a.text)\n\n(defn helper [x] (dec x))\n" (text (move {:definition/code "(defn helper [x] (dec x))"}) "src/a/text.clj")))
      (is (str/includes? (text (move {}) "src/a/core.clj") "(text/helper x)")))
    (is (= g (does g [:definitions {} {:definition/file "src/a/util.clj"} (:unit helper)])) "it is there")
    (is (re-find #"(?s)defn other.*defn helper"
                 (text (does g [:definitions {} {:definition/file "src/a/util.clj" :definition/follows (:unit (var-of g "other"))} (:unit helper)]) "src/a/util.clj")))))

(deftest namespaces-files-and-assets
  (let [t (does g [:namespaces nil {:ns/name "a.fresh" :ns/file "src/a/fresh.clj" :ns/doc {:node/kind :doc :doc/segments [{:doc/text "New."}]}} id])]
    (is (= "(ns a.fresh \"New.\")\n" (text t "src/a/fresh.clj")))
    (let [renamed (does t [:namespaces {} {:ns/name "a.fresh-er"} id])]
      (is (= [nil "(ns a.fresh-er \"New.\")\n"] (map (partial text renamed) ["src/a/fresh.clj" "src/a/fresh_er.clj"])) "its file goes along")
      (is (= "(ns b \"New.\")\n" (text (does (does t [:files {} {:file/path "tool/x.clj"} "src/a/fresh.clj"]) [:namespaces {} {:ns/name "b"} id]) "tool/x.clj")) "one that is elsewhere stays")
      (refused #"src/a/taken.clj exists" (does (does t [:assets nil {:asset/path "src/a/taken.clj" :asset/content (.getBytes "")} "src/a/taken.clj"]) [:namespaces {} {:ns/name "a.taken"} id])))
    (is (nil? (text (does t [:namespaces {} nil id]) "src/a/fresh.clj")))
    (let [mark (fn [k] {:node/kind :keyword :keyword/name k})
          marked (fn [t v] (text (does t [:namespaces {} v id]) "src/a/fresh.clj"))
          two (does t [:namespaces {} {:ns/meta (mark "a") :ns/more-meta [(mark "b") (mark "c")]} id])]
      (is (= "(ns ^:a ^:b ^:c a.fresh \"New.\")\n" (text two "src/a/fresh.clj")))
      (is (= "(ns ^:d ^:b ^:c a.fresh \"New.\")\n" (marked two {:ns/meta (mark "d")})))
      (is (= "(ns ^:a a.fresh)\n" (marked two {:ns/more-meta [] :ns/doc nil})))
      (is (= "(ns ^:b ^:c a.fresh \"New.\")\n" (marked two {:ns/meta nil})) "nil takes it away")))
  (let [nsp (:id (some #(when (= "a.util" (:name %)) %) (vals (:namespaces g))))
        ids [nsp (:unit (var-of g "other")) (:unit helper)]]
    (is (re-find #"(?s)defn other.*defn helper" (text (does g [:files {} {:file/order ids} "src/a/util.clj"]) "src/a/util.clj"))))
  (let [content #(some-> (get-in % [:assets "NOTES"]) :content (String.))
        t (does g [:assets nil {:asset/path "NOTES" :asset/content (.getBytes "hi")} "NOTES"])]
    (is (= "hi" (content t)))
    (is (= "ho" (content (does t [:assets {} {:asset/content (.getBytes "ho")} "NOTES"]))))
    (is (nil? (content (does t [:assets {} nil "NOTES"]))))))

(deftest conflicts
  (let [body (fn [n] [:definitions {} {:definition/code (str "(defn helper [x] (+ x " n "))")} (:unit helper)])
        merged (:graph (merge/merge3 g (does g (body 1)) (does g (body 2)) {}))
        [c & more] (keys (:conflicts merged))
        of (fn [g] [(count (:conflicts g)) (re-find #"\(\+ x \d\)" (text g "src/a/util.clj"))])]
    (is (and c (nil? more)))
    (is (= [0 "(+ x 2)"] (of (does merged [:conflicts {} {:conflict/take :theirs} c]))))
    (is (= [0 "(+ x 1)"] (of (does merged [:conflicts {} {:conflict/take :ours} c]))))
    (refused #"Take a side" (does merged [:conflicts {} nil c]))))

(deftest a-local-named-as-what-gives-it
  ;; a let's name is bound after what it is given: written as code, a use is one
  (let [t (does g [:definitions nil {:definition/file "src/a/util.clj" :definition/code "(defn kept [x] (let [helper (helper x)] (* helper 2)))"} id])]
    (is (str/includes? (text (does t [:vars {} {:var/name "assist"} (:id helper)]) "src/a/util.clj")
                       "(let [helper (assist x)] (* helper 2))") "renamed")
    (is (str/includes? (text (does t [:definitions {} {:definition/file "src/a/text.clj"} (:unit helper)]) "src/a/util.clj")
                       "(let [helper (text/helper x)] (* helper 2))") "moved")))

(deftest one-moved-to-two-places
  (let [path "src/a/m.clj"
        g (graph/build [{:path path :text (str "(ns a.m)\n" (str/join (for [n "abcde"] (str "\n(defn " n " [] 1)\n"))))}])
        unit #(:unit (var-of g (str %)))
        ordered (fn [names] (does g [:files {} {:file/order (into [(:id (some #(when (= "a.m" (:name %)) %) (vals (:namespaces g))))] (map unit names))} path]))
        order (fn [g] (str/join (map second (re-seq #"\(defn (\w)" (text g path)))))
        merged (fn [ours theirs] (:graph (merge/merge3 g (ordered ours) (ordered theirs) {:labels {:ours "main" :theirs "feature"}})))
        m (merged "deabc" "adebc")
        [c & more] (vals (:conflicts m))
        after (fn [write] ((juxt order (comp count :conflicts)) (does m (conj write (:id c)))))]
    (is (nil? more) "both that moved are in one")
    (is (= [:order [(unit \d) (unit \e)] {:base (unit \c) :ours nil :theirs (unit \a)}] ((juxt :kind :units :detail) c)))
    (is (= ["deabc" 1] [(order m) (count (:conflicts m))]) "ours stands")
    (is (re-find #";; conflict \w+: moved on both sides with the next 1, first \(main\) and after a \(feature\); delete this line once resolved\n\(defn d" (text m path)))
    (is (= [["deabc" 0] ["adebc" 0] ["abcde" 0] ["deabc" 0]]
           (map after [[:conflicts {} {:conflict/take :ours}] [:conflicts {} {:conflict/take :theirs}] [:conflicts {} {:conflict/take :base}] [:conflicts {} nil]])))
    (testing "what is gone is in no conflict"
      (let [one (does m [:definitions {} nil (unit \d)])]
        (is (= [[(unit \e)]] (map :units (vals (:conflicts one)))))
        (is (not (contains? (does one [:definitions {} nil (unit \e)]) :conflicts))))
      (refused #"not in its file any more" (does m [:definitions {} nil (unit \a)] [:conflicts {} {:conflict/take :theirs} (:id c)])))
    (testing "moved to one place, or by one side, there is none"
      (doseq [[ours theirs] [["deabc" "deabc"] ["deabc" "abcde"] ["abcde" "deabc"] ["eabcd" "bacde"]]]
        (is (empty? (:conflicts (merged ours theirs))) (str ours " " theirs))))
    (testing "told by the API, it is what it was"
      (let [es (shape/entities "c" m), back (unshape/graph es)]
        (is (every? (partial m/validate (schema/schema ::schema/conflict)) (:conflicts es)))
        (is (= [(text m path) (dissoc c :sides)] [(text back path) (dissoc (get-in back [:conflicts (:id c)]) :sides)]))))))

(deftest requires-on-platforms
  (let [g (graph/build [{:path "src/a/util.cljc" :text "(ns a.util)\n\n(defn helper [x] x)\n"}
                        {:path "src/b/util.cljc" :text "(ns b.util)\n\n(defn helper [x] x)\n"}
                        {:path "src/a/core.cljc" :text "(ns a.core\n  (:require [a.util]\n            #?(:clj [a.util :as u] :cljs [b.util :as u])\n            #?(:clj [a.util :refer [helper]] :cljs [b.util :refer [helper]])))\n\n(defn run [x] (a.util/helper x))\n"}])
        run (:unit (var-of g "run"))
        flat (fn [g] (str/replace (text g "src/a/core.cljc") #"\s+" " "))
        wrote (fn [code] (flat (does g [:definitions {} {:definition/code code} run])))]
    (testing "what is another on another platform is both"
      (doseq [code ["(defn run [x] (u/helper x))" "(defn run [x] (helper x))"]
              :let [g2 (does g [:definitions {} {:definition/code code} run])]]
        (is (str/ends-with? (str/trim (flat g2)) code))
        (is (not-any? #{"u"} (map :name (vals (:namespaces g2)))) "u is no library")
        (is (= 2 (count (filter (comp #{"helper"} :name (:vars g2)) (mapcat graph/named (mapcat #(tree-seq :children :children %) (get-in g2 [:units run :items]))))))
            "it is a use of both")))
    (testing "and is no name for what is"
      (is (str/includes? (flat (does g [:definitions nil {:definition/file "src/a/core.cljc"
                                                          :definition/form (defined "more" (vect (sym "x")) (lst {:node/kind :ref :ref/name "a.util/helper" :ref/spelling :alias} (sym "x")))} id]))
                         "(defn more [x] (a.util/helper x))")))
    (testing "one no longer needed goes, one of some platforms stays"
      (let [t (wrote "(defn run [x] x)")]
        (is (str/includes? t "(:require #?("))
        (is (str/includes? t "#?(:clj [a.util :as u :refer [helper]] :cljs [b.util :as u :refer [helper]])"))))
    (testing "nor does it go with what uses it"
      (let [g (graph/build [{:path "c/s.cljs" :text "(ns c.s)\n\n(defn go [x] x)\n"}
                            {:path "x.cljc" :text "(ns x\n  (:require #?(:cljs [c.s :as s])))\n\n(defn f [x] #?(:cljs (s/go x)))\n"}])]
        (is (str/includes? (text (does g [:definitions {} {:definition/code "(defn f [x] x)"} (:unit (var-of g "f"))]) "x.cljc") "[c.s :as s]"))))
    (testing "written and shown as entities"
      (let [core (some (fn [[id n]] (when (= "a.core" (:name n)) id)) (:namespaces g))
            put (fn [& requires] (flat (does g [:namespaces {} {:ns/requires (vec requires)} core])))]
        (is (str/includes? (put {:require/name "a.util" :require/as "u" :require/on :clj :require/unless [:bb]}
                                {:require/name "b.util" :require/macros? true :require/on :cljs})
                           "#?@(:bb [] :clj [(:require [a.util :as u])]) #?(:cljs (:require-macros"))
        (let [option (fn [& more] {:require/name "b.util" :require/options (into [{:node/kind :keyword :keyword/name "refer-macros"}] more)})]
          (is (str/includes? (put (option (vect (sym "go")))) "[b.util :refer-macros [go]]"))
          (refused #"a value for each" (put (option))))
        (refused #"Required twice: b.util" (put {:require/name "b.util"} {:require/name "b.util" :require/as "b"}))
        (refused #":require/unless" (put {:require/name "b.util" :require/unless [:clj]}))))))

(deftest code-on-platforms
  (let [g (graph/build [{:path "j/s.clj" :text "(ns j.s)\n\n(defn go [x] x)\n\n(defn one [x] x)\n"}
                        {:path "c/s.cljs" :text "(ns c.s)\n\n(defn go [x] x)\n"}
                        {:path "k/s.cljs" :text "(ns k.s)\n\n(defn solo [x] x)\n"}
                        {:path "l/s.clj" :text "(ns l.s)\n\n(defn here [x] x)\n"}
                        {:path "x.cljc" :text "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])\n            #?(:cljs [k.s :as k])))\n\n(defn f [x] (s/go x))\n"}])
        f (:unit (var-of g "f"))
        flat #(str/trim (str/replace (text % "x.cljc") #"\s+" " "))
        wrote (fn [code] (does g [:definitions {} {:definition/code code} f]))
        to-c (some (fn [v] (when (= ["go" "c.s"] [(:name v) (get-in g [:namespaces (:ns v) :name])]) (:id v))) (vals (:vars g)))]
    (is (= g (wrote "(defn f [x] (s/go x))")) "the same code is the same graph")
    (testing "renaming one of two"
      (let [t (does g [:vars {} {:var/name "run"} to-c])]
        (is (str/ends-with? (flat t) "(defn f [x] (#?(:clj s/go :cljs s/run) x))"))
        (is (str/includes? (text/unit-text t (get-in t [:units f])) "#?(:clj s/go"))
        (is (= g (does t [:vars {} {:var/name "go"} to-c])) "and back")))
    (testing "one of two cannot go"
      (refused #"still used" (does g [:definitions {} nil (get-in g [:vars to-c :unit])])))
    (testing "what is there on one platform only"
      (refused #"No var c.s/one" (wrote "(defn f [x] (s/one x))"))
      (is (str/ends-with? (flat (wrote "(defn f [x] #?(:clj (s/one x)))")) "(defn f [x] #?(:clj (s/one x)))")))
    (testing "a reference by itself is spelled as it can be"
      (let [called (fn [g head] (flat (does g [:definitions nil {:definition/file "x.cljc" :definition/form (defined "h" (vect) (lst head))} id])))
            from-j (some (fn [v] (when (and (= "go" (:name v)) (not= to-c (:id v))) (:id v))) (vals (:vars g)))
            both {:node/kind :ref :ref/var from-j :ref/targets {:cljs to-c}}
            x (some (fn [n] (when (= "x" (:name n)) (:id n))) (vals (:namespaces g)))]
        (is (str/includes? (called g both) "(defn h [] (s/go))"))
        (is (str/includes? (called g (ref-to "l.s/here")) "(defn h [] (l.s/here))") "its alias would be another's")
        (is (str/includes? (called (does g [:namespaces {} {:ns/requires [{:require/ns (:ns (get-in g [:vars from-j])) :require/refer [from-j] :require/on :clj}
                                                                           {:require/name "c.s" :require/as "s" :require/on :cljs}]} x])
                                   both)
                           "(#?(:clj j.s/go :cljs c.s/go))")
            "bare on one and not on the other: in full")))
    (testing "a require is added where the code is read, and only there"
      (is (str/includes? (flat (wrote "(defn f [x] #?(:clj (l.s/here x)))")) "#?(:clj l.s)"))
      (is (str/includes? (flat (wrote "(defn f [x] (k.s/solo x))")) " k.s)) (defn f [x] (k.s/solo x))"))
      (is (= (:requires g) (:requires (wrote "(defn f [x] #?(:cljs (k.s/solo x)))")))))))

(def ^:private on-clj
  {"j/s.clj" "(ns j.s)\n(defn go [x] x)\n" "k/s.clj" "(ns k.s)\n(defn solo [x] x)\n"
   "x.cljc" "(ns x\n  (:require #?(:clj [j.s :as s])))\n\n(defn f [x] x)\n"})

(deftest what-never-runs-asks-no-other-platform
  (let [g (graph/build (for [[p t] on-clj] {:path p :text t})), id (:unit (var-of g "f"))
        wrote (fn [text] (does g [:definitions {} {:definition/code text} id]))
        requires #(first (str/split (text % "x.cljc") #"\n\n"))]
    (doseq [code ["(defn f [x] x)\n(comment (s/go 1))" "(defn f [x] #_(s/go 1) x)" "(defn f [x] (comment #?(:clj (s/go 1))) x)"
                  ";; as [[s/go]]\n(defn f [x] x)" "(defn f \"As [[s/go]].\" [x] x)" "(defn f [x] #?(:clj (s/go x)))\n(comment (map s/go [1]))"]]
      (testing code
        (let [g2 (wrote code)]
          (is (= (requires g) (requires g2)))
          (is (str/includes? (text/unit-text g2 (get-in g2 [:units id])) "s/go")))))
    (testing "a link asks for none at all"
      (is (= (requires g) (requires (wrote ";; as [[k.s/solo]]\n(defn f \"As [[k.s/solo]] and [[k.s]].\" [x] x)")))))
    (testing "nor does a name in full of what none has: it stays as it is written"
      (doseq [code ["(defn f [x] x)\n(comment (k.s/solo 1))" "(defn f [x] #_(k.s/solo 1) x)" "(defn f [x] x)\n(comment (require 'k.s))"
                    "(defn f [x] x)\n^:rct/test\n(comment (defrecord R [] ring.websocket.protocols/Socket (-open? [_] true)))"]]
        (testing code
          (let [g2 (wrote code)]
            (is (= (requires g) (requires g2)))
            (is (re-find #"k\.s|protocols/Socket" (text/unit-text g2 (get-in g2 [:units id]))))))))
    (testing "what runs is asked for wherever it is read"
      (is (not= (requires g) (requires (wrote "(defn f [x] (s/go x))"))))
      (is (str/includes? (requires (wrote "(defn f [x] (k.s/solo x))\n(comment (k.s/solo 1))")) "k.s")))))

(deftest what-each-platform-refers-is-referred
  (let [per "(ns x\n  #?(:clj (:require [j.s :refer [go]] [k.s :as k]) :cljs (:require [j.s :refer [go]] [k.s :as k])))"
        macros "(ns x\n  #?(:clj (:require [j.s :refer [go]]) :cljs (:require [j.s :as s]))\n  #?(:cljs (:require-macros [j.s :refer [go]])))"]
    (doseq [[head code] [[per "(defn f [x] (go x))"] [per "(defn f [x] (k/solo (go x)))"] [macros "(defn f [x] (go x))"]]]
      (testing (str head "\n" code)
        (let [g (graph/build [{:path "j/s.cljc" :text "(ns j.s)\n(defn go [x] x)\n"} {:path "k/s.cljc" :text "(ns k.s)\n(defn solo [x] x)\n"}
                              {:path "x.cljc" :text (str head "\n\n" code "\n")}])
              g2 (does g [:definitions {} {:definition/code (str code " ")} (:unit (var-of g "f"))])]
          (is (= (text g "x.cljc") (text g2 "x.cljc"))))))))

(deftest what-only-looks-like-a-namespace-is-not-required
  (doseq [[path head codes]
          [["x.clj" "(ns x\n  (:require [k.s :as k]))"
            ["(defn f [{:keys [project/id days] :as m}] [id days m])" "(defn f [m] (let [{:syms [project/id]} m] (k/solo id)))"
             "(def f (fn [{:keys [project/name]}] name))" "(defn f [{{:keys [project/id]} :a}] id)"
             "(defn f [{:keys [k/solo]} x] (k/solo x))"]]
           ["x.cljs" "(ns x\n  (:require [\"http\" :as http]))" ["(defn f [x] (http/createServer x))"]]]
          code codes]
    (testing code
      (let [g (graph/build [{:path "k/s.cljc" :text "(ns k.s)\n(defn solo [x] x)\n"} {:path path :text (str head "\n\n" code "\n")}])
            id (:unit (var-of g "f"))
            g2 (does g [:definitions {} {:definition/code (str code " ")} id])]
        (is (= code (str/replace (text/unit-text g (get-in g [:units id])) #"\s+" " ")) "it needs no mark")
        (is (= (text g path) (text g2 path)))
        (is (= (graph/canonical g) (graph/canonical g2))))))
  (testing "data is no destructuring"
    (let [g (graph/build [{:path "x.clj" :text "(ns x)\n\n(defn f [] 1)\n"}])
          g2 (does g [:definitions {} {:definition/code "(defn f [] {:keys [k.s/solo]})"} (:unit (var-of g "f"))])]
      (is (str/includes? (text g2 "x.clj") "(:require k.s)")))))

(deftest the-tests-of-a-case-are-data
  (let [flat #(str/replace % #"\s+" " ")
        used (fn [g] (sort (for [n (mapcat #(tree-seq :children :children %) (:items (get-in g [:units (:unit (var-of g "f"))])))
                                 :when (and (= :reference (:role n)) (#{"low" "solo" "empty?" "map"} (get-in g [:vars (:target-var n) :name])))]
                             (get-in g [:vars (:target-var n) :name]))))]
    (doseq [path ["x.clj" "x.cljs" "x.cljc"]
            [code uses] [["(defn f [x] (case x empty? 1 (map low k/solo) low))" ["low"]]
                         ["(defn f [x] (case x low (k/solo x) (empty? x)))" ["empty?" "solo"]]
                         ["(defn f [x] (-> x (case low k/solo map)))" ["map" "solo"]]
                         ["(defn f [x] (case (low x) #_1 empty? k/solo))" ["low" "solo"]]]]
      (testing (str path " " code)
        (let [g (graph/build [{:path "k/s.cljc" :text "(ns k.s)\n(defn solo [x] x)\n"}
                              {:path path :text (str "(ns x\n  (:require [k.s :as k]))\n\n(defn low [x] x)\n\n" code "\n")}])
              id (:unit (var-of g "f"))
              g2 (does g [:definitions {} {:definition/code (str code " ")} id])]
          (is (= uses (used g) (used g2)))
          (is (= code (flat (text/unit-text g (get-in g [:units id])))))
          (is (= (text g path) (text g2 path))))))
    (testing "one stored as a reference is written as it was, and is none then"
      (let [g (graph/build [{:path "x.cljc" :text "(ns x)\n\n(defn f [x] (case x empty? 1 2))\n"} {:path "y.cljc" :text "(ns y)\n(def e empty?)\n"}])
            id (:unit (var-of g "f"))
            stored (some #(when (= :core (:spelling %)) (when (= "empty?" (get-in g [:vars (:target-var %) :name])) %))
                      (mapcat #(tree-seq :children :children %) (mapcat :items (vals (:units g)))))
            old (update-in g [:units id :items] (fn [items] (walk/postwalk #(if (and (map? %) (= "empty?" (:name %))) stored %) items)))
            code (text/unit-text old (get-in old [:units id]))]
        (is (= ["empty?"] (used old)))
        (is (= "(defn f [x] (case x empty? 1 2))" (flat code)))
        (is (= [] (used (does old [:definitions {} {:definition/code code} id]))))))))

(deftest a-rename-meets-no-other
  (let [g (graph/build [{:path "a.cljc" :text "(ns a)\n(defn f [] 1)\n(defn free [] 1)\n"} {:path "b.cljc" :text "(ns b)\n(defn g [] 1)\n"}
                        {:path "own.cljc" :text "(ns own (:require [a :refer [f]]))\n(defn h [] (f))\n"}
                        {:path "two.cljc" :text "(ns two (:require [a :refer [f]] [b :refer [g]]))\n(defn i [] (f))\n"}
                        {:path "all.cljc" :text "(ns all (:require [a :refer :all]))\n(defn j [] (f))\n"}
                        {:path "apart.cljc" :text "(ns apart (:require #?(:clj [a :refer [free]] :cljs [b :refer [g]])))\n(defn k [] 1)\n"}])
        named (fn [nm to] (does g [:vars {} {:var/name to} (:id (var-of g nm))]))]
    (refused #"own would have two named h" (named "f" "h"))
    (refused #"two would have two named g" (named "f" "g"))
    (refused #"all would have two named j" (named "f" "j"))
    (refused #"own would have two named f" (named "h" "f"))
    (refused #"all would have two named free" (named "j" "free"))
    (is (named "f" "k") "one that does not refer it may have it")
    (is (named "free" "g") "on another platform it is not met")
    (is (= g (named "f" "f")))))

(deftest what-code-leaves-out-of-a-definition
  (let [g (graph/build [{:path "src/a/one.clj"
                         :text (str "(ns a.one\n  (:require [clojure.string :as str]))\n\n;; Trims,\n;; and more.\n(defn f [x] (str/trim x))\n"
                                    "(comment (f \" a\"))\n#_(f 1) ; why\n\n(defmulti m identity)\n\n;; one\n(defmethod m 1 [_] 1)\n")}
                        {:path "src/a/two.clj" :text "(ns a.two)\n"}])
        id (:unit (var-of g "f"))
        out (fn [v] (let [w [:definitions {} v id]] (edits/left-out g (does g w) w)))
        code (fn [& parts] (out {:definition/code (str/join "\n" parts)}))
        before ";; Trims,\n;; and more.", f "(defn f [x] (str/trim (str x)))", used "(comment\n  (f \" a\"))", off "#_(f 1) ; why"]
    (is (nil? (code before f used off)) "nothing, with all of it there")
    (is (= [before used "#_(f 1)" "; why"] (code f)) "all, laid out as code is")
    (is (= [before] (code f used off)))
    (is (= [used] (code before f off)))
    (is (nil? (code ";; Another." f "(comment (f \" b\"))" off)) "what was rewritten is there")
    (is (nil? (code before f used off "(comment 2)")) "and more may come")
    (is (= [before used "#_(f 1)" "; why"] (out {:definition/code f :definition/file "src/a/two.clj"})) "moved at once, too")
    (testing "only of a definition that is written as code"
      (is (nil? (out {:definition/before []})) "what is named is meant")
      (is (nil? (let [w [:definitions nil {:definition/file "src/a/one.clj" :definition/code "(def n 1)"} (random-uuid)]] (edits/left-out g (does g w) w))))
      (is (nil? (let [w [:vars {} {:var/name "h"} (:id (var-of g "f"))]] (edits/left-out g (does g w) w)))))
    (testing "a method's as well"
      (let [m (some #(when (= :method (:kind %)) (:id %)) (vals (:units g)))
            w [:methods {} {:method/code "(defmethod m 1 [_] 2)"} m]]
        (is (= [";; one"] (edits/left-out g (does g w) w)))))))

(deftest what-to-write-instead
  (let [g (graph/build [{:path "src/a/b.clj" :text "(ns a.b)\n\n(defn f [x] x)\n"}])
        f (some (fn [[id u]] (when (= :def (:kind u)) id)) (:units g))
        refused (fn [k q v id] (try (edits/edited k g q v id) nil (catch clojure.lang.ExceptionInfo e [(ex-data e) (ex-message e)])))]
    (is (= [{:type :invalid-mutation}
            "The definition of f no longer names it: rename a var with {:vars {[{:change/id c :var/id id} {:var/name new-name}] ?v}}, which every use follows"]
           (refused :definitions {} {:definition/code "(defn g [x] x)"} f)))
    (is (= [{:type :invalid-mutation} "A definition names what it defines: a :name node"]
           (refused :definitions nil {:definition/file "src/a/b.clj" :definition/form {:node/kind :nil}} (random-uuid))))
    (is (= "definition/code is the whole definition: write it, or its form, before and after"
           (subs (second (refused :definitions {} {:definition/code "(defn f [x] x)" :definition/after []} f)) 1)))
    (doseq [[k q v id] [[:files nil {:file/path "clodolt/decisions.edn"} nil]
                        [:files {} {:file/path "clodolt/decisions.edn"} "src/a/b.clj"]
                        [:assets nil {:asset/content (byte-array 0)} "clodolt/decisions.edn"]]]
      (is (= "clodolt/decisions.edn is where a directory has the decisions: write :decisions" (second (refused k q v id))) (str k q)))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.api.edits)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))
