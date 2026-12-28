(ns robertluo.clodolt.runtime.results-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.runtime.results :as results]))

(deftest what-is-not-fixed
  (let [on (fn [p & files] (results/unpinned p (into {} (map (fn [[p t]] [p {:text t}])) (partition 2 files))))
        of (partial on :clj)]
    (is (= [["a/b"] []] (map #(on % "web/bb.edn" "{:deps {a/b {:local/root \"../../o\"}}}") [:bb :clj])) "babashka's own")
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
  (is (= [script] (results/asked [pure script lost] {:platform :cljs})))
  (let [of (fn [opts] (update-vals (results/sorted-out [pure other world lost] {"k1" {:passed? true} "k3" {:passed? true}} opts) (partial map :name)))]
    (is (= {:run ["a/other"] :known ["a/pure"] :left ["a/world"] :unknown [] :nowhere ["a/lost"]} (of {})))
    (is (= {:run ["a/other" "a/world"] :known ["a/pure"] :left [] :unknown [] :nowhere ["a/lost"]} (of {:impure true})) "never known, were there a result")
    (is (= {:run ["a/pure" "a/other"] :known [] :left ["a/world"] :unknown [] :nowhere ["a/lost"]} (of {:fresh true})))
    (is (= {:run [] :known ["a/pure"] :left ["a/world"] :unknown ["a/other"] :nowhere ["a/lost"]} (of {:run? false}))))
  (is (= {:run [pure (assoc pure :platform :bb) script] :known [] :left [] :unknown [] :nowhere []} (results/sorted-out [pure (assoc pure :platform :bb) script] {} {})) "on each platform")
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
    (is (= {:passed? false :ended {:message "No answer" :type "ended" :at []}} (:result (first (results/all-told (constantly {}) [{:name "a"}])))))))

(deftest where-they-run
  (let [bb (assoc pure :platform :bb), web (assoc bb :directory "web")]
    (is (= [[[:clj nil] [pure other]] [[:bb "web"] [web]] [[:bb nil] [bb]]] (results/batches [pure web bb other]))))
  (is (= [[pure other] [["not-found" "Is `bb` on the server's PATH?"] ["not-found" "Is `bb` on the server's PATH?"]]]
         (let [told (results/all-told (partial results/no-runner :bb) [pure other])]
           [(mapv #(dissoc % :result) told) (mapv (comp (juxt :type :message) :ended :result) told)]))))

(deftest a-platform-that-is-not-there
  (is (= "Is `node` on the server's PATH?" (:message (:ended (first (:results (results/no-runner :cljs [script]))))))))

(deftest what-is-kept
  (let [ran [(assoc pure :result {:passed? false :failures [1]}) (assoc other :result {:passed? false :late 5}) (assoc world :result {:passed? true})]]
    (is (= {:clj {"k1" {:passed? false :failures [1]}}} (results/to-keep ran {})) "a failure is one, until the code is other")
    (is (= {:clj {"k1" {:passed? true} "k2" {:passed? true}} :bb {"k5" {:passed? false}}}
           (results/to-keep [(assoc pure :result {:passed? true}) (assoc other :result {:passed? true}) (assoc pure :platform :bb :key "k5" :result {:passed? false})] {})))
    (is (= {:bb {"k1" {:passed? true}}} (results/to-keep [(assoc pure :platform :bb :result {:passed? true}) (assoc pure :result {:passed? true})] {:clj ["a/b"]})) "by what each platform's name"))
  (is (= {} (results/to-keep (for [k [:late :ended :failed :absent]] (assoc pure :result {:passed? false k {}})) {}))))

(deftest what-is-told
  (let [known (assoc pure :kept? true :result {:passed? true :assertions 1})
        ran [(assoc other :examples? true :result {:passed? true})]]
    (is (= {:passed? true
            :tests [{:name "a/other" :file "a.clj" :platform :clj :examples? true :kept? false :passed? true} {:name "a/pure" :file "a.clj" :platform :clj :kept? true :passed? true :assertions 1}]
            :left [{:name "a/world" :file "a.clj" :platform :clj :impure [{:name "a/x"}]}]}
           (results/answer {:known [known] :left [world]} ran {:bb ["c/d"]} [])))
    (is (= [{:name "a/other" :file "a.clj" :platform :clj}] (:unknown (results/answer {:unknown [other]} [] {} []))))
    (is (= [{:name "a/lost" :file "a.cljs"}] (:nowhere (results/answer {:nowhere [lost]} [] {} []))))
    (is (= [false ["a/b"]] ((juxt :passed? :unpinned) (results/answer {:known [known]} [(assoc other :result {:passed? false})] {:clj ["a/b"]} []))))
    (is (= {:passed? true :tests [] :left [] :ignored [:cljr]} (results/answer {} [] {} [:cljr])) "no failure")))
