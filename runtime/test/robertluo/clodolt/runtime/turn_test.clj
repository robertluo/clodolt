(ns robertluo.clodolt.runtime.turn-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.graphs-test :as graphs]
            [robertluo.clodolt.runtime.turn :as turn]))

(def ^:private g
  (graphs/graph {"src/a/low.clj" "(ns a.low)\n(defn f [x] x)\n(def y (f 1))\n(defmulti kind :k)\n(defonce once 1)\n"
                 "src/a/top.clj" "(ns a.top (:require [a.low :as low]))\n(defmethod low/kind :b [_] 1)\n"
                 "src/a/apart.clj" "(ns a.apart)\n"}))
(def ^:private edited (graphs/edit g "f" "(defn f [x] (inc x))"))
(def ^:private p (assoc turn/start :process 1 :key :x :was :x))
(defn- asks [p g q] (turn/asked p (graphs/sources g) (graphs/facts g) q))
(defn- after [p g q a] (turn/answered p (graphs/sources g) (graphs/facts g) (:request (asks p g q)) a))
(def ^:private low {:nses ["a.low"] :ns "a.low" :text "(f 1)"})
(defn- ready "`p` once it loaded a.low." [] (second (after p g low {:value "1" :out "" :loaded ["a.low"] :done [] :busy false})))

(deftest what-is-asked
  (let [{:keys [request]} (asks p g low)]
    (is (= {:again [] :dropped [] :gone [] :nses ["a.low"] :ns "a.low" :text "(f 1)"} (dissoc request :code :needs)))
    (is (= (graphs/sources g) (:code request)) "a new one is told all the code")
    (is (= {"a.low" #{} "a.top" #{"a.low"} "a.apart" #{}} (:needs request))))
  (testing "one that is kept, what differs"
    (is (= {} (:code (:request (asks (ready) g low)))))
    (let [{:keys [code again]} (:request (asks (ready) edited low))]
      (is (= ["/a/low"] (keys code)))
      (is (= [["a.low" [(graphs/unit g "f") (graphs/unit g "y")]]] again)))
    (is (= {"/gone" nil} (:code (:request (asks (assoc-in (ready) [:sent "/gone"] {}) g low)))))))

(deftest where-it-will-not-do
  (let [once (graphs/edit g "once" "(defonce once 2)"), why "a.low/once is not to be evaluated twice"]
    (is (= {:restart why :p nil} (asks (ready) once low)))
    (is (= {:restart why :p (assoc (ready) :was :y :key :y)} (asks (assoc (ready) :was :y) once low)) "what it was for it may still serve"))
  (let [both (second (after p g {:nses ["a.top"] :ns "a.top"} {:loaded ["a.low" "a.top"] :done []}))]
    (is (= {:restart "a.top is loaded, which a.low does not ask for" :p both} (asks both g low)))
    (is (:request (asks both g (assoc low :text "(a.top/x)"))) "the text names it in full")))

(deftest what-is-answered
  (is (= [{:value "1" :out "" :loaded ["a.low"] :again []} "a.low" #{"a.low"}]
         [(first (after p g low {:value "1" :out "" :loaded ["a.low"] :done [] :busy false})) (:ns (ready)) (:loaded (:held (ready)))]))
  (is (= ["a.low/f"] (:again (first (after (ready) edited low {:value "2" :loaded [] :done [(graphs/unit g "f")]})))))
  (testing "it is not used again"
    (let [used (fn [g a] (second (after p g low a))) f (graphs/unit g "f")]
      (is (nil? (used g {:value "1" :loaded ["a.low"] :done [] :busy true})) "where something still runs")
      (is (= [{:thrown 1} nil] (after p g low {:ended true :thrown 1})))
      (is (= [{:restart "Why"} nil] (after p g low {:restart "Why"})))
      (is (some? (used g {:failed [{:id f}] :loaded [] :done []})) "a failure leaves nothing")
      (is (nil? (second (after p g {:nses ["a.top"] :ns "a.top"} {:failed [{:id (some (fn [[id u]] (when (= :method (:kind u)) id)) (:units g))}] :loaded ["a.low"] :done []})))
          "but where a namespace does something to another")))
  (is (= {:ended true :thrown {:message "Stopped after 5 ms" :type "timeout" :at []}} (turn/late 5)))
  (is (= "The process ended without an answer. bye" (:message (:thrown (turn/ended "bye\n")))))
  (is (= 2037 (count (:message (:thrown (turn/ended (apply str (repeat 3000 "a")))))))))

(deftest what-is-told-of-a-new-one
  (is (= {:value 1 :restarted "Why"} (turn/restarted {:value 1} {:was :x :key :x} {:restart "Why"})))
  (is (= {:value 1} (turn/restarted {:value 1} {:was :y :key :x} {:restart "Why"}) (turn/restarted {:value 1} nil nil)) "who asked had none"))

(deftest tests-asked-for
  (let [{:keys [request]} (asks p g {:nses ["a.low"] :tests [{:name "a.low/f" :examples? true :key "k"} {:name "a.low/y"}] :limit 5})]
    (is (= {:nses [] :tests [{:name "a.low/f" :examples? true} {:name "a.low/y"}] :limit 5 :text nil} (select-keys request [:nses :tests :limit :text]))))
  (is (= {:restart "a.top is loaded, which what is asked for does not ask for"}
         (select-keys (asks (second (after p g {:nses ["a.top"] :ns "a.top"} {:loaded ["a.low" "a.top"] :done []})) g {:nses ["a.low"] :tests [{:name "a.low/f"}]}) [:restart]))))
