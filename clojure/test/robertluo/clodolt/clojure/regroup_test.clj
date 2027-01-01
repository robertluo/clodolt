(ns robertluo.clodolt.clojure.regroup-test
  "Which forms are one unit, of a file synced: as they were, when it says the same."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]))

(def ^:private files
  {"a/b.cljc" "(ns a.b)\n\n(defn f [x] x)\n\n#?(:clj (defn g [x] (f x)))\n\n(defmulti m :k)\n\n(defmethod m :a [x] (g x))\n"
   "a/c.clj" "(ns a.c\n  (:require [a.b :as b]))\n\n(defn h [x] (b/g x))\n"})

(defn- named [g nm] (some #(when (= nm (:name %)) %) (vals (:vars g))))

(defn- glued
  "`g` with `a.b/g` in the unit of `f`, as it was read once."
  [g]
  (let [[f x] (map #(:unit (named g %)) ["f" "g"]), file (get-in g [:units f :file])]
    (-> g
        (update-in [:units f :items] into (get-in g [:units x :items]))
        (update :units dissoc x)
        (update-in [:files file :units] (partial filterv #(not= x %)))
        (assoc-in [:vars (:id (named g "g")) :unit] f))))

(deftest an-unedited-file-keeps-its-units
  (let [g (graphs/graph files)]
    (doseq [[how old] {"read today" g "read once" (glued g)}]
      (testing how
        (let [{:keys [graph report]} (sync/reconcile old (graphs/graph files))]
          (is (= old graph))
          (is (= [0 0 0] (map (:units report) [:changed :added :removed]))))
        (let [{:keys [graph report]} (sync/reconcile old (graphs/graph (assoc files "a/c.clj" (str (files "a/c.clj") "\n(def i 1)\n"))))]
          (is (= [0 1 0] (map (:units report) [:changed :added :removed])) "nor does an edit elsewhere reach it")
          (is (= (:unit (named old "g")) (:unit (named graph "g")))))))
    (testing "one that is edited is read as any"
      (let [edited (update files "a/b.cljc" str/replace "[x] x" "[x] [x]")
            {:keys [graph]} (sync/reconcile (glued g) (graphs/graph edited))]
        (is (= (graph/canonical (graphs/graph edited)) (graph/canonical graph)))
        (is (= (:id (named g "g")) (:id (named graph "g"))))))
    (testing "and so is all that is read again"
      (is (= (graph/canonical g) (graph/canonical (:graph (sync/reconcile (glued g) (graphs/graph files) {:again? true}))))))))
