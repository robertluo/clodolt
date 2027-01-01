(ns robertluo.clodolt.web.code-test
  "The change graph, diffs, and how code prints."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.colours :as colours]
            [robertluo.clodolt.web.diff :as diff]
            [robertluo.clodolt.web.graph :as wgraph]
            [robertluo.clodolt.web.layout :as layout]))

(def ^:private rows-of (comp wgraph/rows wgraph/versions))

(deftest the-change-graph
  (testing "a line of changes, one lane"
    (let [rows (rows-of [{:change/id "c" :change/parents ["b"]} {:change/id "b" :change/parents ["a"]} {:change/id "a" :change/parents []}])]
      (is (= [0 0 0] (map :lane rows)))
      (is (every? #(= 1 (:lanes %)) rows))))
  (testing "two heads on one parent, then a merge"
    (let [rows (rows-of [{:change/id "m" :change/parents ["x" "y"]}
                             {:change/id "x" :change/parents ["a"]}
                             {:change/id "y" :change/parents ["a"]}
                             {:change/id "a" :change/parents []}])]
      (is (= [0 0 1 0] (map :lane rows)))
      (is (= 2 (:lanes (first rows))))
      (is (some #{[[0 0.5] [1 1]]} (:lines (first rows))) "the merge reaches its second parent")
      (is (some #{[[1 0.5] [0 1]]} (:lines (nth rows 2))) "the second line joins the first, to their parent")))
  (testing "when there are more, the lines go on below"
    (let [cs (wgraph/versions [{:change/id "b" :change/parents ["a"]}])]
      (is (= [[] [[[0 0.5] [0 1]]]] (map (comp :lines first) [(wgraph/rows cs) (wgraph/rows cs true)])))))
  (testing "a change of two versions is two, and what is on it is on its own"
    (let [rows (rows-of [{:change/id "c" :change/commit "3" :change/parents ["x"] :change/parent-commits ["1"]}
                         {:change/id "x" :change/commit "2" :change/parents ["a"]}
                         {:change/id "x" :change/commit "1" :change/parents ["a"]}
                         {:change/id "a" :change/commit "0" :change/parents []}])]
      (is (= [["c" 0] ["2" 1] ["1" 0] ["a" 0]] (map (juxt :change :lane) rows)))))
  (doseq [[args expected] (:examples (meta #'wgraph/versions))] (is (= expected (apply wgraph/versions args)))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.diff)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest unknown-kinds-show-as-such
  (is (= "(f #<hologram>)"
         (layout/text (layout/layout {:node/kind :list :node/items [{:node/kind :symbol :symbol/name "f"} {:node/kind :hologram}]} {})))))

(deftest diffs-of-text
  (is (= [[:same "a"] [:del "b"] [:add "B"] [:same "c"] [:add "d"]] (diff/lines "a\nb\nc" "a\nB\nc\nd")))
  (is (= [[:same "x"]] (diff/lines "x" "x")))
  (testing "what is shown: changed lines with context, the rest a gap"
    (let [a (str/join "\n" (map str (range 20)))
          b (str/replace a "\n10\n" "\nten\n")]
      (is (= [[:gap 7 0] [:same "7"] [:same "8"] [:same "9"] [:del "10"] [:add "ten"] [:same "11"] [:same "12"] [:same "13"] [:gap 6 15]]
             (diff/hunks (diff/lines a b) 3))))))

(deftest diffs-of-forms
  (let [n (fn [& xs] {:node/kind :list :node/items (vec xs)})
        s (fn [x] {:node/kind :symbol :symbol/name x})]
    (is (= {:old #{} :new #{}} (diff/diff (n (s "a")) (n (s "a")))))
    (is (= {:old #{} :new #{[:node/items 1]}} (diff/diff (n (s "a")) (n (s "a") (s "b")))))
    (is (= {:old #{[:node/items 1]} :new #{[:node/items 1]}} (diff/diff (n (s "a") (s "b")) (n (s "a") (s "c")))))
    (is (= {:old #{[:node/items 1 :node/items 0]} :new #{}}
           (diff/diff (n (s "a") (n (s "x") (s "y"))) (n (s "a") (n (s "y")))))
        "a change deep down marks only it")
    (is (diff/marked? #{[:a]} [:a :b]))))

(deftest what-is-another-elsewhere
  (let [g (graph/build [{:path "j/s.clj" :text "(ns j.s)\n(defn go [x] x)\n"} {:path "c/s.cljs" :text "(ns c.s)\n(defn go [x] x)\n"}
                        {:path "x.cljc" :text "(ns x (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n(defn f [x] (s/go x))\n"}])
        c (some (fn [n] (when (= "c.s" (:name n)) (:id n))) (vals (:namespaces g)))
        text (fn [nm]
               (let [es (shape/entities "k" (update g :vars update-vals #(if (= c (:ns %)) (assoc % :name nm) %)))
                     x (some #(when (= "x" (:ns/name %)) %) (:namespaces es))]
                 (some #(re-find #"\(defn f .*" %) (map #(code/flat-text (code/index es) x (:definition/form %)) (:definitions es)))))]
    (is (= "(defn f [x] (s/go x))" (text "go")))
    (is (= "(defn f [x] (#?(:clj s/go :cljs s/run) x))" (text "run")))))

(deftest links-in-comments
  (let [[a f] (repeatedly random-uuid), user {:ns/id a :ns/name "a.b"}
        ix (code/index {:namespaces [user] :vars [{:var/id f :var/ns a :var/name "f"}]})
        text #(code/flat-text ix user (assoc % :node/kind :comment))]
    (is (= "; plain" (text {:comment/text "; plain"})))
    (is (= "; see [[f]], [[a.b]]"
           (text {:comment/segments [{:doc/text "; see "} {:doc/link {:node/kind :ref :ref/var f :ref/spelling :same-ns}}
                                     {:doc/text ", "} {:doc/link {:node/kind :ns-ref :ref/ns a :ref/spelling :qualified}}]})))))

(deftest namespaces-of-one-name
  (let [[macros page library] (repeatedly random-uuid), twice (random-uuid)
        user {:ns/id (random-uuid) :ns/name "a.use" :ns/requires [{:require/ns page :require/as "m"}]}
        ix (code/index {:namespaces [user {:ns/id macros :ns/name "a.m"} {:ns/id page :ns/name "a.m"} {:ns/id library :ns/name "a.lib"}]
                        :vars [{:var/id twice :var/ns macros :var/name "twice"}]})]
    (is (= ["m" "m" nil] (map #(code/alias-of ix user %) [page macros library])) "the alias of one is the other's")
    (is (= "(m/twice 1)" (code/flat-text ix user {:node/kind :list :node/items [{:node/kind :ref :ref/var twice :ref/spelling :alias}
                                                                                {:node/kind :number :literal/text "1"}]})))))

(deftest words-of-two-lines
  (let [r (java.util.Random. 5), pick (fn [xs] (nth xs (.nextInt r (count xs))))
        line #(apply str (repeatedly (.nextInt r 9) (fn [] (pick ["a" "bc" "é" " " "  " "(" ")" "1" "_" "日本"]))))
        cut (fn [t] (if (= "" t) [] (let [n (.nextInt r (inc (count t)))] [[(pick [nil "c-x"]) (subs t 0 n)] ["c-y" (subs t n)]])))
        text #(apply str (map second %))]
    (doseq [[a b] (repeatedly 5000 (fn [] [(line) (line)])) :let [[of-a of-b :as ws] (diff/words a b)] :when ws]
      (is (= [a b] (map text ws)) "all of both is there")
      (is (= (str/replace (text (remove first of-a)) #"\s" "") (str/replace (text (remove first of-b)) #"\s" "")) "what is not marked is in both")
      (is (= a (text (colours/with-words a (cut a) of-a))) "whatever its colours"))))

(deftest what-is-left-out-of-a-comparison
  (let [r (java.util.Random. 3)]
    (dotimes [_ 3000]
      (let [ls (vec (map-indexed (fn [i _] [(nth [:same :same :same :same :add :del] (.nextInt r 6)) i]) (range (.nextInt r 30)))) context (.nextInt r 3)
            gaps (filter #(= :gap (first %)) (diff/hunks ls context))
            opened (into {} (for [[_ _ at] gaps :when (.nextBoolean r)] [at (.nextInt r 12)])), out (diff/hunks ls context opened)]
        (is (= (count ls) (reduce + (map (fn [[op n]] (if (= :gap op) n 1)) out))) "each line is shown or counted")
        (is (= (remove #(= :same (first %)) ls) (remove #(#{:same :gap} (first %)) out)) "what differs always shows")
        (is (= ls (diff/hunks ls context (zipmap (map peek gaps) (repeat 99)))) "all can be opened")))))
