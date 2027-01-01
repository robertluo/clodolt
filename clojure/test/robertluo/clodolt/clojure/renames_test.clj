(ns robertluo.clodolt.clojure.renames-test
  "What a view's edits rename: namespaces that moved, and what is in them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]))

(def ^:private files
  {"src/old/util.clj" "(ns old.util)\n\n(def limit 3)\n\n(defn half [x] (/ x 2))\n\n(defn quarter [x] (half (half x)))\n\n(defn small? [x] (< x limit))\n"
   "src/old/core.clj" "(ns old.core\n  (:require [old.util :as u]))\n\n(defn run [x] (u/quarter x))\n\n(defn stop [x] (u/half x))\n"
   "src/app.clj" "(ns app\n  (:require [old.core :as c]))\n\n(defn main [x] (c/run x))\n"})

(defn- moved
  "The files with namespaces old.* renamed new.*, and their paths, `f` done to the text of each path."
  [f]
  (into {} (for [[p t] files :let [p (str/replace p "/old/" "/new/")]] [p (f p (str/replace t "old." "new."))])))

(defn- synced [new] (sync/reconcile (graphs/graph files) (graphs/graph new)))
(defn- id-of [g n] (some (fn [v] (when (= n (:name v)) (:id v))) (vals (:vars g))))

(deftest namespaces-that-moved
  (let [old (graphs/graph files)
        {:keys [graph report]} (sync/reconcile old (graphs/graph (moved (fn [_ t] t))))]
    (is (= [["old.core" "new.core"] ["old.util" "new.util"]] (:namespaces-renamed report)))
    (is (= [0 0] ((juxt :added :removed) (:units report))))
    (is (= (map #(id-of old %) ["half" "quarter" "run"]) (map #(id-of graph %) ["half" "quarter" "run"])) "all keep their ids"))
  (testing "and changed, too"
    (let [{:keys [report]} (synced (moved (fn [p t] (if (str/includes? p "util") (str (str/replace t "(/ x 2)" "(quot x 2)") "\n(defn more [x] x)\n") t))))]
      (is (= [["old.core" "new.core"] ["old.util" "new.util"]] (:namespaces-renamed report)))
      (is (= [1 0] ((juxt :added :removed) (:units report)))))))

(deftest another-in-its-place
  (testing "a function that has another's place is what the code left as it was calls"
    (let [new {"src/x/a.clj" "(ns x.a)\n\n(defn low [x] (str x \"low\" 1))\n\n(defn top [x] (low x))\n"}
          {:keys [graph report]} (sync/reconcile (graphs/graph {"src/y/b.clj" "(ns y.b)\n\n(defn low [x] (inc x))\n\n(defn top [x] (low x))\n\n(defn p1 [] 1)\n\n(defn p2 [] 2)\n\n(defn p3 [] 3)\n"})
                                                 (graphs/graph new))]
      (is (= ["low" "top"] (sort (map :name (remove :external? (vals (:vars graph)))))))
      (is (= 0 (:kept (:units report))) "it says the same, and means another"))))

(deftest what-is-still-used
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still used: old.util/half" (synced (update files "src/old/util.clj" str/replace "(defn half [x] (/ x 2))\n\n" ""))))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still used: new.util/half|still used: old.util/half"
                        (synced (moved (fn [_ t] (str/replace t "(defn half [x] (/ x 2))\n\n" ""))))))
  (testing "a local of the name of what is deleted is no use of it"
    (is (= 1 (:removed (:units (:report (sync/reconcile (graphs/graph {"a.clj" "(ns a)\n\n(def rule 1)\n\n(defn f [rule] (inc rule))\n"})
                                                       (graphs/graph {"a.clj" "(ns a)\n\n(defn f [rule] (let [{:keys [n] :as rule} rule] (dec rule)))\n"})))))))))

(deftest what-is-still-used-in-what-changed
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still used: a/rule"
                        (sync/reconcile (graphs/graph {"a.clj" "(ns a)\n\n(def rule 1)\n\n(defn f [x] (inc rule))\n"})
                                        (graphs/graph {"a.clj" "(ns a)\n\n(defn f [x] (let [y rule] (dec y)))\n"})))))

(deftest examples-hold
  (doseq [[args expected] (:examples (meta #'sync/moved))]
    (is (= expected (apply @#'sync/moved args)))))
