(ns robertluo.clodolt.twins-test
  "Projects with several namespaces of one name: what is read, stored, edited, merged
  and printed of one is no other's."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.clojure.view :as view]))

(def ^:private programs
  "Two programs, each with its own `user`, and what uses the one near it."
  {"x/dev/user.clj" "(ns user\n  \"X.\"\n  (:require [clojure.set :as s]))\n\n(defn go [] (s/union))\n"
   "x/src/x/run.clj" "(ns x.run\n  (:require [user :as u]))\n\n(defn run [] (u/go))\n"
   "y/dev/user.clj" "(ns user\n  \"Y.\"\n  (:require [clojure.string :as s]))\n\n(defn go [] (s/trim \"\"))\n\n(defn again [] (go))\n"
   "y/src/y/run.clj" "(ns y.run\n  (:require [user :as u]))\n\n(defn run [] (u/go))\n"})

(def ^:private platforms
  "Macros in Clojure, functions in ClojureScript, of one name, and what uses both."
  {"src/a/m.clj" "(ns a.m\n  \"Macros.\"\n  (:require [clojure.string :as s]))\n\n(defn both [] (s/trim \"\"))\n\n(defmacro twice [x] [x x])\n"
   "src/a/m.cljs" "(ns a.m\n  \"Page.\"\n  (:require [clojure.set :as s])\n  (:require-macros a.m))\n\n(defn both [] (s/union))\n\n(defn page [] (both))\n"
   "src/a/use.cljs" "(ns a.use\n  (:require [a.m :as m :include-macros true]))\n\n(defn h [] (m/page))\n\n(defn i [] (m/twice 1))\n"
   "src/a/all.cljc" "(ns a.all\n  (:require [a.m :as m]))\n\n(defn f [] (m/both))\n"})

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))
(defn- file-at [g path] (some #(when (= path (:path %)) %) (vals (:files g))))
(defn- space [g path] (:ns (file-at g path)))
(defn- var-id [g path nm] (some #(when (and (= (space g path) (:ns %)) (= nm (:name %))) (:id %)) (vals (:vars g))))
(defn- unit-of [g path nm] (get-in g [:units (get-in g [:vars (var-id g path nm) :unit])]))
(defn- used [u] (set (mapcat graph/named (filter #(= :reference (:role %)) (mapcat #(tree-seq :children :children %) (:items u))))))
(defn- uses? [g [path nm] [to-path to-nm]] (contains? (used (unit-of g path nm)) (var-id g to-path to-nm)))
(defn- synced [g files] (:graph (sync/reconcile g (graphs/graph files))))

(deftest read-and-printed
  (doseq [files [programs platforms], :let [g (graphs/graph files), back (unshape/graph (shape/entities "c" g))]]
    (is (= files (texts g)))
    (is (= files (texts back)) "from the API's entities too")
    (is (= (graph/canonical g) (graph/canonical back)))
    (is (nil? (things/check g {}))))
  (testing "a file only in a namespace has none of its own"
    (let [g (graphs/graph (assoc programs "y/dev/more.clj" "(in-ns 'user)\n\n(defn more [] (user/go))\n"))]
      (is (= (space g "y/dev/user.clj") (space g "y/dev/more.clj")))
      (is (uses? g ["y/dev/more.clj" "more"] ["y/dev/user.clj" "go"])))))

(deftest edited-files
  (let [g (graphs/graph programs), without (dissoc programs "x/dev/user.clj")]
    (is (nil? (things/check (synced g without) g)) "one gone is no name less")
    (is (nil? (things/check (synced (graphs/graph without) programs) {})) "nor one added")))

(deftest merged
  (testing "one added on each side: both are there"
    (let [base-files {"x/src/x/a.clj" "(ns x.a)\n\n(defn a [] 1)\n"}
          base (graphs/graph base-files)
          side (fn [p] (synced base (assoc base-files p (programs p))))
          {:keys [graph report]} (merge/merge3 base (side "x/dev/user.clj") (side "y/dev/user.clj") {:labels {:ours "o" :theirs "t"}})]
      (is (empty? (:conflicts report)))
      (is (= (merge base-files (select-keys programs ["x/dev/user.clj" "y/dev/user.clj"])) (texts graph)))
      (is (nil? (things/check graph {}))))))

(deftest one-name-one-library
  (let [g (graphs/graph programs), id (random-uuid)]
    (is (thrown-with-msg? Exception #"Two namespaces are named \"user\""
                          (things/check (assoc-in g [:namespaces id] {:id id :name "user" :external? true}) {})))))
