(ns robertluo.clodolt.clojure.uses-test
  "What a unit uses, and what it may use by names resolved to nothing."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.uses :as uses]))

(defn- used
  "The names of the project's vars that `code`, the definition of t in a.t, uses
  or may use."
  [code]
  (let [g (graphs/graph {"a/b.clj" "(ns a.b)\n\n(defn f {:examples {[1] 1}} [x] x)\n\n(defn g [x] x)\n\n(defrecord R [n])\n"
                         "a/c.clj" "(ns a.c)\n\n(defn h ^{:examples {[1] 1}} [x] x)\n\n(defn ^{:examples {[1] 1}} i [x] x)\n"
                         "a/t.clj" (str "(ns a.t\n  (:require [a.b :as b]\n            [a.c :as c]\n            [lib.core :as l]))\n\n(defn mine [] 1)\n\n" code "\n")})
        u (get-in g [:units (graphs/unit-id g "a.t" "t")])]
    (into (sorted-set) (comp (remove #(get-in g [:vars % :external?])) (map #(uses/var-name g %)) (remove #{"a.t/t"}))
          (uses/uses g (uses/naming g) (get-in g [:files (:file u) :ns]) u))))

(deftest what-is-referred-to
  (is (= #{"a.b/f" "a.t/mine"} (used "(defn t [] (b/f (mine)))")))
  (is (= #{} (used "(defn t [mine] mine)")) "a local is no use"))

(deftest names-in-an-unknown-macro
  (is (= #{"a.b/f" "a.b/g" "a.t/mine"} (used "(defn t [] (l/for-all [x (b/g 1)] (b/f (mine))))")))
  (is (= #{"a.b/->R"} (used "(defn t [] (l/for-all [] (b/->R 1)))"))))

(deftest a-namespace-listed
  (testing "all that is in it"
    (is (= #{"a.b/->R" "a.b/R" "a.b/f" "a.b/g" "a.b/map->R"} (used "(defn t [] (vals (ns-interns 'a.b)))") (used "(defn t [] (keys (ns-publics 'a.b)))"))))
  (testing "what has examples, when those are what it is after"
    (is (= #{"a.b/f"} (used "(defn t [] (doseq [v (vals (ns-interns 'a.b)), [in out] (:examples (meta v))] (= out (apply @v in))))")))
    (is (= #{"a.b/f" "a.c/i"} (used "(defn t [] (for [n '[a.b a.c], v (vals (ns-interns n))] (:examples (meta v))))"))))
  (testing "nothing, when it is only named, or is another's"
    (is (= #{} (used "(defn t [] 'a.b)") (used "(defn t [] (ns-interns 'lib.core))")))))
