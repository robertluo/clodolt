(ns robertluo.clodolt.clojure.twins-test
  "Projects with several namespaces of one name: what is read and edited of one is
  no other's."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.twins :as twins]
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
  (doseq [files [programs platforms]] (is (= files (texts (graphs/graph files)))))
  (testing "a file only in a namespace has none of its own"
    (let [g (graphs/graph (assoc programs "y/dev/more.clj" "(in-ns 'user)\n\n(defn more [] (user/go))\n"))]
      (is (= (space g "y/dev/user.clj") (space g "y/dev/more.clj")))
      (is (uses? g ["y/dev/more.clj" "more"] ["y/dev/user.clj" "go"])))))

(deftest what-a-name-means
  (testing "the nearest"
    (let [g (graphs/graph programs)]
      (is (uses? g ["x/src/x/run.clj" "run"] ["x/dev/user.clj" "go"]))
      (is (uses? g ["y/src/y/run.clj" "run"] ["y/dev/user.clj" "go"]))
      (is (uses? g ["y/dev/user.clj" "again"] ["y/dev/user.clj" "go"]))
      (is (not (uses? g ["y/src/y/run.clj" "run"] ["x/dev/user.clj" "go"])))))
  (testing "that of the platform, macros being Clojure's"
    (let [g (graphs/graph platforms)]
      (is (uses? g ["src/a/m.cljs" "page"] ["src/a/m.cljs" "both"]))
      (is (uses? g ["src/a/use.cljs" "i"] ["src/a/m.clj" "twice"]))
      (is (uses? g ["src/a/use.cljs" "h"] ["src/a/m.cljs" "page"]))
      (is (and (uses? g ["src/a/all.cljc" "f"] ["src/a/m.clj" "both"]) (uses? g ["src/a/all.cljc" "f"] ["src/a/m.cljs" "both"]))
          "each platform's, in a file for both")
      (is (= [["clojure.set" nil] ["a.m" (space g "src/a/m.clj")]]
             (for [{{:keys [target macros?]} :edge} (get-in g [:requires (space g "src/a/m.cljs")])]
               [(get-in g [:namespaces target :name]) (when macros? target)]))
          "a namespace may require the macros of its name"))))

(deftest edited-files
  (let [g (graphs/graph programs)
        ids (juxt #(space % "x/dev/user.clj") #(space % "y/dev/user.clj") #(var-id % "x/dev/user.clj" "go") #(var-id % "y/dev/user.clj" "go"))]
    (testing "one edited: each keeps its ids, and the other its text"
      (let [files (update programs "y/dev/user.clj" str/replace "trim" "blank?"), g2 (synced g files)]
        (is (= files (texts g2)))
        (is (= (ids g) (ids g2)))))
    (testing "one renamed"
      (let [files (-> programs (update "y/dev/user.clj" str/replace "ns user" "ns user2") (update "y/src/y/run.clj" str/replace "[user" "[user2"))
            g2 (synced g files)]
        (is (= files (texts g2)))
        (is (= (ids g) (ids g2)))))
    (testing "one gone: what used it uses the one left"
      (let [files (dissoc programs "x/dev/user.clj"), g2 (synced g files)]
        (is (= files (texts g2)))
        (is (uses? g2 ["x/src/x/run.clj" "run"] ["y/dev/user.clj" "go"]))))
    (testing "one added to a project with the other"
      (let [g2 (synced (graphs/graph (dissoc programs "x/dev/user.clj")) programs)]
        (is (= programs (texts g2)))
        (is (uses? g2 ["y/src/y/run.clj" "run"] ["y/dev/user.clj" "go"]))))
    (testing "one moved to another directory"
      (let [files (-> programs (dissoc "y/dev/user.clj") (assoc "y/test/user.clj" (programs "y/dev/user.clj"))), g2 (synced g files)]
        (is (= (space g "y/dev/user.clj") (space g2 "y/test/user.clj")))))))

(deftest found-by-name
  (let [g (graphs/graph programs)]
    (is (= {} (twins/matching {} g)))
    (is (= (set (keys (:namespaces g))) (set (keys (twins/matching g g))))))
  (is (= [{:path "a/m.cljc"} {:path "a/m.clj"}] (twins/ordered :clj "a/m.cljc" [{:path "a/m.clj"} {:path "a/m.cljc"}])) "its own first"))
