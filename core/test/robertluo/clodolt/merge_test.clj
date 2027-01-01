(ns robertluo.clodolt.merge-test
  "What a merge makes of other files, and of all that a graph has at once. Of code
  alone: `robertluo.clodolt.clojure.merge-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.platforms]
            [robertluo.clodolt.things :as things]))

(deftest the-examples-hold
  (doseq [n '[robertluo.clodolt.merge robertluo.clodolt.platforms robertluo.clodolt.things]
          v (vals (ns-interns n)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private binary (byte-array [-1 -2 0]))
(defn- bytes-of [x] (if (string? x) (.getBytes ^String x) x))
(defn- with [g files]
  (assoc g :assets (into {} (for [[path x] files :when x] [path {:path path :content (bytes-of x) :executable? false}]))))

(defn- edited [g files] (:graph (sync/reconcile g (graphs/graph files))))

(deftest other-files
  (let [g (graphs/graph {"a.clj" "(ns a)\n"})
        merged (fn [b o t] (merge/merge3 (with g {"x" b}) (with g {"x" o}) (with g {"x" t}) {:labels {:ours "o" :theirs "t"}}))
        text (fn [b o t] (some-> (get-in (merged b o t) [:graph :assets "x" :content]) bytes-of String.))]
    (testing "changed on one side, it is as there"
      (is (= ["2" "2" "2" nil nil "1"] [(text "1" "2" "1") (text "1" "1" "2") (text "1" "2" "2") (text "1" nil "1") (text "1" "1" nil) (text nil "1" nil)])))
    (testing "on both, it has both, and a conflict"
      (let [{:keys [graph report]} (merged "1" "2" "3"), [[id c]] (seq (:conflicts graph)), tag (subs (str id) 0 8)]
        (is (= (str "<<<<<<< conflict " tag ": o\n2\n||||||| base\n1\n======= t\n3\n>>>>>>> conflict " tag "\n") (String. ^bytes (get-in graph [:assets "x" :content]))))
        (is (= {:id id :kind :asset :path "x" :labels {:ours "o" :theirs "t"}} c))
        (is (= [{:id id :kind :asset :subject "x"}] (:conflicts report)))
        (testing "which goes on in the next merge, and not once a side resolved it"
          (is (= [id] (map :id (:conflicts (:report (merge/merge3 graph graph graph {}))))))
          (is (= [] (:conflicts (:report (merge/merge3 graph graph (dissoc graph :conflicts) {}))))))))
    (testing "what is no text stays as on ours, and is told"
      (let [{:keys [graph report]} (merged "1" binary "3")]
        (is (= [-1 -2 0] (vec (get-in graph [:assets "x" :content]))))
        (is (= [["x: binary, changed on both sides; kept as on o"] []] ((juxt :repairs :conflicts) report)))))))

(deftest what-both-added-is-one-in-what-is-beside-the-code-too
  (let [base (graphs/graph {"a.clj" "(ns a)\n"})
        side (fn [nm] (edited base {"a.clj" "(ns a)\n" (str nm ".clj") (str "(ns " nm " (:require [lib.x :as x]))\n\n(defn " nm " [] (x/go))\n")}))
        about (fn [g] (let [id (random-uuid)] (assoc g :decisions {id {:id id :name "d" :why "Why." :about #{[:ns (graphs/ns-id g "lib.x")]}}})))
        ours (side "b"), theirs (about (side "c"))
        {:keys [graph]} (merge/merge3 base ours theirs {:labels {:ours "o" :theirs "t"}})]
    (is (= [#{[:ns (graphs/ns-id ours "lib.x")]}] (map :about (vals (:decisions graph)))))
    (is (nil? (things/check graph {})))))
