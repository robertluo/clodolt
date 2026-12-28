(ns robertluo.clodolt.boundary-test
  "Where parts of a project meet."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.boundary :as boundary]
            [robertluo.clodolt.graph :as graph]))

(def ^:private sources
  {"src/a/core.clj" "(ns a.core)\n\n(defn low [x] x)\n\n(defn helper [x] (low x))\n\n(defn alone [x] (helper x))\n\n(defprotocol Shape (area [s]))\n\n(defrecord Square [side] Shape (area [_] (low side)))\n\n(defmulti named :kind)\n\n(defmethod named :a [_] (low 1))\n"
   "src/b/run.clj" "(ns b.run\n  (:require [a.core :as a]))\n\n(defn run [x] (a/helper x))\n\n(defn twice [x] (run (a/helper x)))\n\n(defn size [s] (a/area s))\n\n(defn call [x] (a/named x))\n\n(defn made [c] (reify a/Shape (area [_] (a/low c))))\n"
   "src/b/quiet.clj" "(ns b.quiet\n  (:require [a.core :as a]))\n\n;; see [[a/alone]]\n(defn quiet\n  \"As [[a/alone]].\"\n  {:examples {[1] (a/alone 1)}}\n  [x]\n  x)\n\n(comment (a/alone 1))\n"
   "test/b/run_test.clj" "(ns b.run-test\n  (:require [b.run :as r]))\n\n(defn check [] (r/run 1))\n"
   "deps.edn" "{:paths [\"src\"]}\n"})

(defn- of [sources part-of] (boundary/boundary (graph/build (for [[p t] sources] {:path p :text t})) part-of))
(defn- first-segment [n] (first (str/split n #"\.")))
(defn- by-name [k entries] (into {} (map (juxt :name k)) entries))

(deftest parts-meet
  (let [{:strs [a b] :as r} (of sources #(when-not (str/ends-with? % "-test") (first-segment %)))]
    (testing "a namespace is in the part it is said to be in; one in none is left out, with its uses"
      (is (= #{"a" "b"} (set (keys r))))
      (is (= [["a.core"] ["b.quiet" "b.run"]] (map :namespaces [a b]))))
    (testing "what a part uses of another, and by what of its own: in a method too, but in no doc, example or comment"
      (is (= {"a.core/helper" ["b.run/run" "b.run/twice"] "a.core/Shape" ["b.run/made" "b.run/size"]
              "a.core/named" ["b.run/call"] "a.core/low" ["b.run/made"]}
             (by-name :by (:uses b)))))
    (testing "the other side says the same"
      (is (= {"b.run/run" ["a.core/helper"] "b.run/twice" ["a.core/helper"] "b.run/size" ["a.core/Shape"]
              "b.run/call" ["a.core/named"] "b.run/made" ["a.core/Shape" "a.core/low"]}
             (by-name :uses (:used-by a))))
      (is (= [[] [] []] [(:uses a) (:beyond a) (:used-by b)])))
    (testing "beyond is what carries it out, a record and a method, and not what is used itself"
      (is (= [["a.core/Square" [:definition/id]] ["a.core/named" [:method/id]]] (map (juxt :name (comp keys :in)) (:beyond b)))))
    (testing "each says where it is"
      (is (= [#{"a"} #{"src/a/core.clj"}] (map #(set (map % (:uses b))) [:part :file])))
      (is (every? (comp :definition/id :in) (:uses b))))))

(deftest a-part-is-what-the-caller-says
  (testing "all in one: nothing meets"
    (is (= {:all {:namespaces ["a.core" "b.quiet" "b.run" "b.run-test"] :uses [] :beyond [] :used-by []}} (of sources (constantly :all)))))
  (testing "beyond may be in a third part"
    (let [r (of {"src/x.clj" "(ns x)\n(defn x1 [] 1)\n" "src/y.clj" "(ns y (:require [x]))\n(defn y1 [] (x/x1))\n" "src/z.clj" "(ns z (:require [y]))\n(defn z1 [] (y/y1))\n"} identity)]
      (is (= [{:name "y/y1" :part "y"}] (map #(select-keys % [:name :part]) (:uses (r "z")))))
      (is (= [{:name "x/x1" :part "x"}] (map #(select-keys % [:name :part]) (:beyond (r "z")))))
      (is (= ["y/y1"] (map :name (:used-by (r "x")))))))
  (testing "nor is its own code beyond it"
    (is (= [] (:beyond ((of {"src/x.clj" "(ns x)\n(defprotocol P (p [_]))\n(defn x1 [v] (p v))\n" "src/y.clj" "(ns y (:require [x]))\n(extend-type String x/P (p [_] (x/x1 1)))\n"} identity) "y"))))))
