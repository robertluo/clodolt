(ns robertluo.clodolt.clojure.merge-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.merge :as merge]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.view :as view]))

(def ^:private base-files
  {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
   "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})

(defn- build [files] (graph/build (for [[p t] files] {:path p :text t})))

(defn- edit
  "The graph after editing the view of `g`: `f` takes and answers {path text}."
  [g f]
  (let [files (into {} (for [[id {:keys [path]}] (:files g)] [path (view/render g id)]))]
    (:graph (sync/reconcile g (build (f files))))))

(defn- change [path from to] (fn [files] (update files path str/replace from to)))

(def ^:private labels {:ours "main" :theirs "feature"})

(defn- merged [ours-edit theirs-edit]
  (let [base (build base-files)
        {:keys [graph report]} (merge/merged base (edit base ours-edit) (edit base theirs-edit) {:labels labels})]
    {:graph graph :report report
     :text (into {} (for [[id {:keys [path]}] (:files graph)] [path (view/render graph id)]))}))

(defn- kinds [report] (sort (map :kind (:conflicts report))))

(deftest clean-merges
  (testing "a rename on one side, a body edited on the other"
    (let [{:keys [report text]} (merged (change "src/a/util.clj" "(defn helper" "(defn assist")
                                        (change "src/a/util.clj" "(inc x)" "(+ x 2)"))]
      (is (empty? (:conflicts report)))
      (is (str/includes? (text "src/a/util.clj") "(defn assist [x] (+ x 2))"))
      (is (str/includes? (text "src/a/util.clj") "(defn other [x] (assist x))"))
      (is (str/includes? (text "src/a/core.clj") "(u/assist x)") "the rename reaches the other file")))
  (testing "new code on both sides, in the same file"
    (let [{:keys [report text]} (merged (change "src/a/util.clj" "(defn other" "(defn mine [] 1)\n\n(defn other")
                                        (change "src/a/util.clj" "(defn other [x] (helper x))\n" "(defn other [x] (helper x))\n\n(defn yours [] 2)\n"))]
      (is (empty? (:conflicts report)))
      (is (re-find #"(?s)defn helper.*defn mine.*defn other.*defn yours" (text "src/a/util.clj"))))))

(deftest a-definition-one-side-moved-is-where-it-moved-it
  (let [other "(defn other [x] (helper x))\n", path "src/a/util.clj"
        ;; `helper` uses what is added after it, so it stands after that
        moves (fn [files] (assoc files path (str "(ns a.util)\n\n" other "\n(defn added [] 1)\n\n(defn helper [x] (+ x (added)))\n")))
        order (fn [{:keys [text]}] (map second (re-seq #"\(defn (\S+)" (text path))))]
    (doseq [[what stays] {"another file" (change "src/a/core.clj" "(u/helper x)" "(u/other x)")
                          "nothing" identity}]
      (is (= ["other" "added" "helper"] (order (merged stays moves)) (order (merged moves stays))) what))
    (testing "the other side adding to the file"
      (let [adds (change path other (str other "\n(defn mine [] 2)\n"))]
        (doseq [m [(merged adds moves) (merged moves adds)], :let [names (order m)]]
          (is (= #{"other" "added" "helper" "mine"} (set names)))
          (is (= ["other" "added" "helper"] (remove #{"mine"} names)))
          (is (empty? (:conflicts (:report m)))))))))

(deftest conflicts-are-values
  (testing "the same unit changed on both sides"
    (let [{:keys [report text graph]} (merged (change "src/a/util.clj" "(inc x)" "(+ x 1)")
                                              (change "src/a/util.clj" "(inc x)" "(+ x 2)"))
          t (text "src/a/util.clj")]
      (is (= [:unit] (kinds report)))
      (is (re-find #";; <<<<<<< conflict \w+: main\n\(defn helper \[x\] \(\+ x 1\)\)\n+;; \|\|\|\|\|\|\| base\n\(defn helper \[x\] \(inc x\)\)\n+;; ======= feature\n\(defn helper \[x\] \(\+ x 2\)\)\n+;; >>>>>>> conflict" t))
      (is (= (syntax/parse t) (syntax/parse t)) "the file still parses")
      (is (some #(= "helper" (:name %)) (vals (:vars graph))) "the var stays")))
  (testing "deleted on one side, used anew on the other"
    (let [{:keys [report text]} (merged (change "src/a/core.clj" "(u/helper x)" "(u/other x)")
                                        (change "src/a/util.clj" "(defn other [x] (helper x))\n" ""))]
      (is (= [:unit] (kinds report)))
      (is (str/includes? (text "src/a/util.clj") ";; ======= feature\n;; (none)"))))
  (testing "renamed on both sides, differently"
    (let [{:keys [report text]} (merged (change "src/a/util.clj" "(defn other" "(defn other1")
                                        (change "src/a/util.clj" "(defn other" "(defn other2"))]
      (is (= [:rename] (kinds report)))
      (is (re-find #";; conflict \w+: renamed on both sides, from other to other1 \(main\) and other2 \(feature\)"
                   (text "src/a/util.clj")))))
  (testing "the same name added on both sides"
    (let [{:keys [report text]} (merged (change "src/a/util.clj" "(defn other" "(defn same [] 1)\n\n(defn other")
                                        (change "src/a/util.clj" "(defn other" "(defn same [] 2)\n\n(defn other"))]
      (is (= [:name-clash] (kinds report)))
      (is (str/includes? (text "src/a/util.clj") "(defn same [] 1)"))
      (is (str/includes? (text "src/a/util.clj") "(defn same__feature [] 2)")))))

(deftest namespaces-that-go
  (let [files {"src/a/u.clj" "(ns a.u)\n\n(defn helper [x] x)\n" "src/a/c.clj" "(ns a.c\n  (:require [a.u :refer [helper]]))\n"}
        base (build files)
        without (fn [& paths] (edit base #(apply dissoc % paths)))
        merged (fn [ours theirs] (:graph (merge/merged base ours theirs {:labels labels})))
        left (fn [g] [(set (map :name (vals (:namespaces g)))) (set (map :name (vals (:vars g)))) (set (map :path (vals (:files g))))])
        all-gone [#{} #{} #{}]]
    (is (= all-gone (left (merged base (without "src/a/u.clj" "src/a/c.clj"))) (left (merged (without "src/a/u.clj" "src/a/c.clj") base)))
        "what only they referred to goes with them")
    (testing "also where the other side required more in one"
      (let [more (edit base (change "src/a/c.clj" "[a.u :refer [helper]]" "[a.u :refer [helper]] [clojure.set :as s]"))]
        (is (= all-gone (left (merged more (without "src/a/u.clj" "src/a/c.clj")))))))
    (is (= [#{"a.u" "clojure.core"} #{"helper" "defn"} #{"src/a/u.clj"}] (left (merged base (without "src/a/c.clj")))))
    (is (contains? (second (left (merged base base))) "helper"))))

(deftest requires-on-platforms
  (let [core "src/a/core.cljc"
        base (build {"src/a/util.cljc" "(ns a.util)\n\n(defn helper [x] x)\n"
                     core "(ns a.core\n  (:require #?(:clj [a.util :as u] :cljs [a.util :as u :refer [helper]])))\n\n(defn run [x] (u/helper x))\n"})
        printed (fn [ours theirs]
                  (let [{:keys [graph report]} (merge/merged base (edit base ours) (edit base theirs) {:labels labels})]
                    (is (= [] (vec (:conflicts report)) (vec (:repairs report))))
                    (str/replace (first (str/split (some (fn [[id f]] (when (= core (:path f)) (view/render graph id))) (:files graph)) #"\n\n")) #"\s+" " ")))]
    (is (= "(ns a.core (:require #?(:clj [a.util :as u] :cljs [a.util :as u]) #?(:clj lib.x)))"
           (printed (change core " :refer [helper]" "") (change core ":cljs [a.util :as u :refer [helper]]" ":cljs [a.util :as u :refer [helper]]) #?(:clj [lib.x]")))
        "each entry by itself")
    (is (= "(ns a.core (:require [a.util :as u]))"
           (printed (change core #"(?s)#\?.*\]\)\)\)" "[a.util :as u]))") identity))
        "one that is still required otherwise does not come back")))

(deftest a-require-of-one-platform-comes-back
  (let [x "x.cljc"
        base (build {"j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n" "c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n"
                     x "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn f [x] x)\n"})
        {:keys [graph report]} (merge/merged base (edit base (change x #"\s+:cljs \[c.s :as s\]" "")) (edit base (change x "[x] x" "[x] (s/go x)")) {:labels labels})]
    (is (= 1 (count (:repairs report))))
    (is (str/includes? (some (fn [[id f]] (when (= x (:path f)) (view/render graph id))) (:files graph)) "[c.s :as s]"))))

(deftest a-file-both-sides-added
  (let [adds (fn [& files] (fn [all] (apply assoc all files)))
        code (fn [& more] (apply str "(ns a.new)\n\n;; Of both\n(defn step [x] (inc x))\n\n(defn walk [x] (step x))\n" more))
        paths (fn [{:keys [graph]}] (sort (map :path (vals (:files graph)))))
        three ["src/a/core.clj" "src/a/new.clj" "src/a/util.clj"]]
    (testing "alike: it is one, and all in it"
      (let [{:keys [report text] :as m} (merged (adds "src/a/new.clj" (code)) (adds "src/a/new.clj" (code)))]
        (is (= three (paths m)))
        (is (empty? (:conflicts report)))
        (is (= (code) (text "src/a/new.clj")))))
    (testing "each with more of its own"
      (let [{:keys [report text] :as m} (merged (adds "src/a/new.clj" (code "\n(defn mine [] 1)\n")) (adds "src/a/new.clj" (code "\n(defn yours [] 2)\n")))]
        (is (= three (paths m)))
        (is (empty? (:conflicts report)))
        (is (= (code "\n(defn mine [] 1)\n\n(defn yours [] 2)\n") (text "src/a/new.clj")))))
    (testing "what reads the same and uses what differs is two"
      (let [other (str/replace (code) "inc" "dec")
            {:keys [report text]} (merged (adds "src/a/new.clj" (code)) (adds "src/a/new.clj" other))]
        (is (= [:name-clash :name-clash] (kinds report)))
        (is (str/includes? (text "src/a/new.clj") "(defn walk__feature [x] (step__feature x))"))))
    (testing "data: one file, in conflict where it differs"
      (let [data (fn [o t] (merged (adds "conf.edn" o) (adds "conf.edn" t)))]
        (is (= ["conf.edn" "src/a/core.clj" "src/a/util.clj"] (paths (data "{:a 1}\n" "{:a 1}\n")) (paths (data "{:a 1}\n" "{:a 2}\n"))))
        (is (= [] (kinds (:report (data "{:a 1}\n" "{:a 1}\n")))))
        (is (= [:unit] (kinds (:report (data "{:a 1}\n" "{:a 2}\n")))))))))
