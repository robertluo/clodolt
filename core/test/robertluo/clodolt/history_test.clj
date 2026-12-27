(ns robertluo.clodolt.history-test
  "Changes and rewriting, as in jj. Each test
  makes database clodolt_history_test anew."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.view :as view]))

(def ^:private dbname "clodolt_history_test")

(defn- setup []
  (files/project dbname {"deps.edn" "{:paths [\"src\"]}\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}))

(defn- text
  "The text of file `path` in the change at `rev`."
  [repo rev path]
  (let [g (clodolt/graph repo rev)]
    (some (fn [[id f]] (when (= path (:path f)) (view/render g id))) (:files g))))

(defn- edit-change!
  "Edits file `path` of the change at `rev` through a view: sync's answer."
  [repo rev path f]
  (let [dir (files/new-dir)]
    (files/export repo rev dir)
    (let [file (io/file dir path)] (spit file (f (slurp file))))
    (files/sync-dir repo dir)))

(defn- rename-var [from to]
  (fn [g] (update g :vars update-vals #(if (= from (:name %)) (assoc % :name to) %))))

(defn- change-of [repo change] (first (filter #(= change (:change %)) (clodolt/log repo))))

(defn- two-changes
  "X on top of main, editing a.util; Y on top of X, editing a.core."
  [repo]
  (let [x (:change (edit-change! repo "main" "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)")))
        y (:change (history/new! repo [x] {:description "Add thrice"}))]
    (edit-change! repo y "src/a/core.clj" #(str % "\n(defn thrice [x] (u/helper x))\n"))
    [x y]))

(deftest new-changes-are-kept-by-hidden-branches
  (let [repo (setup)
        [x y] (two-changes repo)
        hidden (filter #(str/starts-with? % "clodolt/change/") (keys (ops/heads (:conn repo))))]
    (is (= [(str "clodolt/change/" y)] hidden) "X is reached through Y: only Y needs one")
    (is (= [y x] (map :change (take 2 (clodolt/log repo)))))
    (is (= "Add thrice" (:description (change-of repo y))))))

(deftest amending-rebases-descendants
  (let [repo (setup)
        [x y] (two-changes repo)
        before (:commit (change-of repo y))
        made (select-keys (change-of repo y) [:author :date])
        _ (Thread/sleep 1100)
        r (history/amend! repo x (rename-var "helper" "assist"))]
    (is (= 1 (:rebased r)))
    (is (= made (select-keys (change-of repo y) [:author :date])) "a rewritten commit keeps its author and date")
    (is (not= before (:commit (change-of repo y))) "Y was rewritten, its change id kept")
    (is (= [(:commit r)] (:parents (change-of repo y))) "on X's new commit")
    (let [core (text repo y "src/a/core.clj")]
      (is (str/includes? core "(defn run [x] (u/assist x))") "X's rename reached Y")
      (is (str/includes? core "(defn thrice [x] (u/assist x))") "even in what Y added"))
    (is (str/includes? (text repo y "src/a/util.clj") "(defn assist [x] (+ x 2))"))))

(deftest describing-keeps-content
  (let [repo (setup)
        [x y] (two-changes repo)
        g (clodolt/graph repo y)]
    (history/describe! repo x "Add two")
    (is (= "Add two" (:description (change-of repo x))))
    (is (= (graph/canonical g) (graph/canonical (clodolt/graph repo y))) "Y's content is unchanged")))

(deftest abandoning-rebases-children-onto-the-parent
  (let [repo (setup)
        [x y] (two-changes repo)
        main (get (ops/heads (:conn repo)) "main")]
    (history/abandon! repo x)
    (is (nil? (change-of repo x)))
    (is (= [main] (:parents (change-of repo y))))
    (is (str/includes? (text repo y "src/a/util.clj") "(inc x)") "X's edit is gone from Y")
    (is (str/includes? (text repo y "src/a/core.clj") "thrice") "Y's own edit stays")))

(deftest abandoning-a-merge-keeps-both-sides
  (let [repo (setup)
        [a b] (for [d ["A" "B"]] (:change (history/new! repo ["main"] {:description d})))
        m (:change (history/new! repo [a b] {}))]
    (history/abandon! repo m)
    (is (nil? (change-of repo m)))
    (is (= ["A" "B"] (map #(:description (change-of repo %)) [a b])))
    (is (= #{(str "clodolt/change/" a) (str "clodolt/change/" b)}
           (set (filter history/hidden? (keys (ops/heads (:conn repo)))))))
    (testing "one that a branch holds needs no more"
      (let [m (:change (history/new! repo [a "main"] {}))]
        (history/abandon! repo m)
        (is (= 2 (count (filter history/hidden? (keys (ops/heads (:conn repo)))))))))))

(deftest squashing-folds-into-the-parent
  (let [repo (setup)
        [x y] (two-changes repo)]
    (history/squash! repo y)
    (is (nil? (change-of repo y)))
    (is (= "Add thrice" (:description (change-of repo x))))
    (is (str/includes? (text repo x "src/a/core.clj") "thrice"))
    (is (str/includes? (text repo x "src/a/util.clj") "(+ x 2)"))))

(deftest rebasing-moves-a-change
  (let [repo (setup)
        x (:change (edit-change! repo "main" "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)")))
        z (:change (edit-change! repo "main" "src/a/core.clj" #(str % "\n(defn thrice [x] x)\n")))]
    (is (not= x z) "two changes on main, side by side")
    (history/rebase! repo z x)
    (is (= [(:commit (change-of repo x))] (:parents (change-of repo z))))
    (is (str/includes? (text repo z "src/a/util.clj") "(+ x 2)"))
    (is (str/includes? (text repo z "src/a/core.clj") "thrice"))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"own descendant" (history/rebase! repo x z)))))

(deftest protected-changes
  (let [repo (setup)
        main (get (ops/heads (:conn repo)) "main")
        [x _] (two-changes repo)]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"immutable" (history/amend! repo "main" (rename-var "helper" "assist"))))
    (history/set-branch! repo "main" x)
    (is (:immutable? (change-of repo x)) "once main reaches it")
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"only moves forward" (history/set-branch! repo "main" main)))
    (testing "a view of an immutable change makes a new change on top"
      (let [r (edit-change! repo x "src/a/util.clj" #(str/replace % "(+ x 2)" "(+ x 4)"))]
        (is (not= x (:change r)))
        (is (= [(:commit (change-of repo x))] (:parents (change-of repo (:change r)))))))))

(deftest a-rewrite-is-undone-whole
  (let [repo (setup)
        [x _] (two-changes repo)
        before (ops/heads (:conn repo))]
    (history/amend! repo x (rename-var "helper" "assist"))
    (is (not= before (ops/heads (:conn repo))))
    (ops/undo! (:conn repo))
    (is (= before (ops/heads (:conn repo))))))

(deftest a-conflict-flows-down
  (let [repo (setup)
        x (:change (edit-change! repo "main" "src/a/util.clj" #(str/replace % "(inc x)" "(+ x 2)")))
        y (:change (history/new! repo [x] {}))]
    (edit-change! repo y "src/a/util.clj" #(str/replace % "(+ x 2)" "(+ x 3)"))
    (testing "rewriting X where Y changed the same unit: Y carries a conflict"
      (edit-change! repo x "src/a/util.clj" #(str/replace % "(+ x 2)" "(+ x 5)"))
      (is (= [:unit] (map :kind (clodolt/conflicts repo y))))
      (is (empty? (clodolt/conflicts repo x))))
    (testing "resolved in Y, by its view"
      (let [r (edit-change! repo y "src/a/util.clj"
                            #(str/replace % #"(?s);; <<<<<<< conflict.*?;; >>>>>>> conflict \w+\n"
                                          "(defn helper [x] (+ x 8))\n"))]
        (is (= y (:change r)))
        (is (empty? (clodolt/conflicts repo y)))
        (is (str/includes? (text repo y "src/a/util.clj") "(+ x 8)"))))))
