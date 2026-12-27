(ns robertluo.clodolt.api.edits-test
  "What writes on the collections of a change's code do to its graph."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.view :as view])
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
    (is (str/starts-with? (text (does t [:namespaces {} {:ns/name "a.fresher"} id]) "src/a/fresh.clj") "(ns a.fresher"))
    (is (nil? (text (does t [:namespaces {} nil id]) "src/a/fresh.clj"))))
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
