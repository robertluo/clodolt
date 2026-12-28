(ns robertluo.clodolt.runtime.redo-test
  (:require [clojure.test :refer [are deftest is testing]]
            [robertluo.clodolt.runtime.graphs-test :as graphs]
            [robertluo.clodolt.runtime.redo :as redo]))

(def ^:private g
  (graphs/graph
   {"src/b/low.clj"
    (str "(ns b.low)\n\n(defn base [x] (+ x 1))\n\n(def table (mapv base [1 2]))\n\n(def size (count table))\n\n"
         "(def seen (atom 0))\n\n(defn build [x] (list 'inc x))\n\n(defmacro made [x] (build x))\n\n"
         "(defmulti kind :k)\n\n(defmethod kind :a [_] (base 1))\n\n(defn spare [] 1)\n\n(defn calls [] (base 1))\n\n(defonce once 1)\n")
    "src/b/top.clj"
    (str "(ns b.top\n  (:require [b.low :as low]))\n\n(defn sum [] (reduce + low/table))\n\n(def total (sum))\n\n(defn compiled [] (low/made 5))\n\n"
         "(defrecord Box [w])\n\n(defmethod low/kind :b [_] total)\n")
    "src/b/apart.clj" "(ns b.apart)\n\n(defn one [] 1)\n"}))

(def ^:private now (graphs/facts g))
(def ^:private held (assoc now :loaded #{"b.low" "b.top" "b.apart"}))
(defn- plan
  "The plan from what is held to graph `g`, `:again` by name."
  ([g] (plan held g))
  ([held g] (let [now (graphs/facts g), p (redo/plan held now)]
              (cond-> p (:again p) (update :again (partial mapv (fn [[ns ids]] [ns (mapv #(get-in now [:units % :name]) ids)])))))))
(defn- edit [nm text] (graphs/edit g nm text))

(deftest what-is-evaluated-again
  (is (= {:again [] :dropped [] :gone []} (plan g)) "nothing, of the same graph")
  (is (= {:again [["b.low" ["b.low/base" "b.low/table" "b.low/size"]] ["b.top" ["b.top/total"]]] :dropped [] :gone []}
         (plan (edit "base" "(defn base [x] (+ x 10))")))
      "what ran it as it was loaded, in order; not what calls it")
  (testing "what a macro expanded, when what it calls is another"
    (is (= [["b.low" ["b.low/build"]] ["b.top" ["b.top/compiled"]]] (:again (plan (edit "build" "(defn build [x] (list 'dec x))"))))))
  (testing "only of what is loaded"
    (is (= [["b.low" ["b.low/base" "b.low/table" "b.low/size"]]]
           (:again (plan (redo/after {:units {} :spaces {} :loaded #{}} now {:loaded ["b.low"]}) (edit "base" "(defn base [x] (+ x 10))"))))))
  (testing "what was removed is dropped"
    (is (= [["b.low" "spare"]] (:dropped (plan (edit "spare" nil)))))))

(deftest another-of-its-name
  (let [user (fn [required] (str "(ns user\n  (:require [" required "]))\n\n(defn go [] 1)\n"))
        g (graphs/graph {"src/b/low.clj" "(ns b.low)\n", "src/b/top.clj" "(ns b.top)\n", "src/user.clj" (user "b.low"), "web/dev/user.clj" (user "b.top")})]
    (is (= #{"b.low"} (get-in (graphs/facts g) [:spaces "user" :needs])) "what the one on the classpath needs")))

(deftest where-a-new-process-is-needed
  (are [nm text why] (= why (:restart (plan (edit nm text))))
    "Box" "(defrecord Box [w h])" "b.top/Box is not to be evaluated twice"
    "once" "(defonce once 2)" "b.low/once is not to be evaluated twice"
    "once" nil "b.low/once, which is gone, is not to be evaluated twice"))

(deftest who-adds-to-others
  (is (= ["b.top" nil nil] (map #(redo/stranger held now [%]) ["b.low" "b.top" "b.apart"]))))

(deftest the-order-of-namespaces
  (let [spaces {"a" {:needs #{"b" "c"}} "b" {:needs #{"c"}} "c" {} "d" {:needs #{"e"}} "e" {:needs #{"d"}}}]
    (is (= ["c" "b" "a"] (redo/in-order spaces ["a" "b"])))
    (is (nil? (redo/in-order spaces ["a" "d"])) "in a circle there is none")
    (is (= #{"a" "b" "c"} (redo/needed spaces ["a"])))))

(deftest what-is-held-after
  (let [edited (edit "base" "(defn base [x] (+ x 10))"), later (graphs/facts edited)
        {:keys [again]} (redo/plan held later)
        ids (mapcat second again)
        after #(redo/after held later {:again again :loaded [] :done %})]
    (is (= {:again [] :dropped [] :gone []} (plan (after ids) edited)) "all was done")
    (testing "what was not reached is still to be done"
      (is (= [["b.low" ["b.low/table" "b.low/size"]] ["b.top" ["b.top/total"]]] (:again (plan (after (take 1 ids)) edited)))))
    (testing "what is loaded besides is held"
      (let [some-held (redo/after {:units {} :spaces {} :loaded #{}} now {:loaded ["b.apart"]})]
        (is (= [#{"b.apart"} ["b.apart"]] [(:loaded some-held) (keys (:spaces some-held))]))))))
