(ns robertluo.clodolt.runtime.results-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.runtime.results :as results]))

(deftest what-is-not-fixed
  (let [of (fn [& files] (results/unpinned (into {} (map (fn [[p t]] [p {:text t}])) (partition 2 files))))]
    (is (= [] (of "deps.edn" "{:deps {a/b {:mvn/version \"1.0\"} c/d {:git/sha \"ab\"} e/f {:local/root \"core\"}}}" "x.edn" "{a {:local/root \"/x\"}}")))
    (is (= [] (of "cli/deps.edn" "{:deps {a/b {:local/root \"../core\"}}}")) "a component beside it")
    (is (= ["a/b"] (of "deps.edn" "{:deps {a/b {:local/root \"../core\"}}}")))
    (is (= ["a/b" "c/d" "e/f" "g/h"] (of "deps.edn" "{:deps {e/f {:mvn/version \"RELEASE\"} a/b {:local/root \"/x\"}} :aliases {:t {:extra-deps {c/d {:mvn/version \"1-SNAPSHOT\"} g/h {:mvn/version \"LATEST\"}}}}}")))))

(def ^:private pure {:name "a/pure" :file "a.clj" :platform :clj :key "k1"})
(def ^:private other {:name "a/other" :file "a.clj" :platform :clj :key "k2"})
(def ^:private world {:name "a/world" :file "a.clj" :platform :clj :key "k3" :impure [{:name "a/x"}]})
(def ^:private script (assoc pure :platform :cljs :key "k4"))
(def ^:private lost {:name "a/lost" :file "a.cljs" :nowhere? true})

(deftest which-are-run
  (is (= [pure world lost] (results/asked [pure world lost] {})))
  (is (= [pure script] (results/asked [pure script world lost] {:only ["a/pure" "a/none"]})))
  (is (= [] (results/asked [pure world] {:only []})))
  (let [of (fn [opts] (update-vals (results/sorted-out [pure other world lost] {"k1" {:passed? true} "k3" {:passed? true}} opts) (partial map :name)))]
    (is (= {:run ["a/other"] :known ["a/pure"] :left ["a/world"] :unknown [] :nowhere ["a/lost"]} (of {})))
    (is (= {:run ["a/other" "a/world"] :known ["a/pure"] :left [] :unknown [] :nowhere ["a/lost"]} (of {:impure true})) "never known, were there a result")
    (is (= {:run ["a/pure" "a/other"] :known [] :left ["a/world"] :unknown [] :nowhere ["a/lost"]} (of {:fresh true})))
    (is (= {:run [] :known ["a/pure"] :left ["a/world"] :unknown ["a/other"] :nowhere ["a/lost"]} (of {:run? false}))))
  (is (= {:run [pure] :known [] :left [] :unknown [script] :nowhere []} (results/sorted-out [pure script] {} {})) "only the JVM runs them yet")
  (is (= [(assoc script :impure [1])] (:left (results/sorted-out [(assoc script :impure [1])] {} {}))))
  (is (= [{:passed? true} true] ((juxt :result :kept?) (first (:known (results/sorted-out [pure] {"k1" {:passed? true}} {})))))))

(deftest all-are-told
  (let [asks (atom [])
        ;; a process that ends with b, and gives up after what is late
        ask (fn [tests] (swap! asks conj (str/join (map :name tests)))
              (if (some #(= "b" (:name %)) tests)
                {:thrown {:type "ended"}}
                (let [[on [late]] (split-with #(not= "l" (:name %)) tests)]
                  {:results (cond-> (mapv (fn [t] {:ok (:name t)}) on) late (conj {:late 5}))})))
        told (fn [s] (reset! asks []) (map (juxt :name :result) (results/all-told ask (map #(hash-map :name (str %)) s))))]
    (is (= [["a" {:ok "a"}] ["c" {:ok "c"}]] (told "ac")))
    (is (= ["ac"] @asks))
    (is (= [["a" {:ok "a"}] ["l" {:late 5}] ["c" {:ok "c"}]] (told "alc")))
    (is (= ["alc" "c"] @asks))
    (is (= [["a" {:ok "a"}] ["b" {:passed? false :ended {:type "ended"}}] ["c" {:ok "c"}] ["d" {:ok "d"}]] (told "abcd")))
    (is (= ["abcd" "ab" "a" "b" "cd"] @asks))
    (is (= [] (told "")))
    (is (= [] @asks))
    (is (= {:passed? false :ended {:message "No answer"}} (:result (first (results/all-told (constantly {}) [{:name "a"}])))))))

(deftest what-is-kept
  (let [ran [(assoc pure :result {:passed? false :failures [1]}) (assoc other :result {:passed? false :late 5}) (assoc world :result {:passed? true})]]
    (is (= {"k1" {:passed? false :failures [1]}} (results/to-keep ran [])) "a failure is one, until the code is other")
    (is (= {} (results/to-keep ran ["a/b"]))))
  (is (= {} (results/to-keep (for [k [:late :ended :failed :absent]] (assoc pure :result {:passed? false k {}})) []))))

(deftest what-is-told
  (let [known (assoc pure :kept? true :result {:passed? true :assertions 1})
        ran [(assoc other :examples? true :result {:passed? true})]]
    (is (= {:passed? true
            :tests [{:name "a/other" :file "a.clj" :platform :clj :examples? true :kept? false :passed? true} {:name "a/pure" :file "a.clj" :platform :clj :kept? true :passed? true :assertions 1}]
            :left [{:name "a/world" :file "a.clj" :platform :clj :impure [{:name "a/x"}]}]}
           (results/answer {:known [known] :left [world]} ran [])))
    (is (= [{:name "a/other" :file "a.clj" :platform :clj}] (:unknown (results/answer {:unknown [other]} [] []))))
    (is (= [{:name "a/lost" :file "a.cljs"}] (:nowhere (results/answer {:nowhere [lost]} [] []))))
    (is (= [false ["a/b"]] ((juxt :passed? :unpinned) (results/answer {:known [known]} [(assoc other :result {:passed? false})] ["a/b"]))))))
