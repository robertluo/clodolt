(ns robertluo.clodolt.runtime-test
  "Code run from the graph. Each evaluation starts a JVM. Makes anew database
  clodolt_runtime_test."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.files :as files]))

(def ^:private sources
  {"deps.edn" "{:paths [\"src\" \"res\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "res/greeting.txt" "hello"
   "res/data_readers.clj" "{my/twice a.read/twice}\n"
   "src/a/read.clj" "(ns a.read)\n\n(set! *unchecked-math* true)\n\n(defn over [^long x] (+ x Long/MAX_VALUE))\n\n(defn twice [x] (* 2 x))\n"
   "src/a/util.clj" (str "(ns a.util\n  (:require [clojure.java.io :as io] [clojure.string :as s]))\n\n(declare later)\n\n"
                         "(defn helper [x] (later (inc x)))\n\n(defn- later [x] x)\n\n(defn greet [] (s/upper-case (slurp (io/resource \"greeting.txt\"))))\n\n"
                         "(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n\n(defmulti kind :k)\n\n(defmethod kind :a [_] ::a)\n")
   "src/a/core.cljc" "(ns a.core\n  (:require [a.util :as u]))\n\n(defrecord Point [x])\n\n(defn run [x] #?(:clj (u/helper x) :cljs nil))\n\n(defn fails\n  [x]\n  ;; Is thrown through.\n  (inc x)\n  (u/boom x))\n"
   "src/a/view.cljs" "(ns a.view)\n\n(js/alert 1)\n"
   "scripts/build.clj" "(ns build (:require [no.such.lib]))\n"})

(defn- change-of [conn] (get-in (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]]) [:tempids :x]))

(deftest running-code
  (let [conn (files/project "clodolt_runtime_test" sources)
        db (clodolt/db conn)
        c (change-of conn)
        ev (fn ([ns code] (clodolt/eval db "main" {:ns ns :code code})))
        ;; each starts a JVM: at once
        results (into {} (pmap (fn [[k f]] [k (f)])
                               {:all #(clodolt/eval db "main" {})
                                :value #(ev "a.core" "(println \"hi\") [(run 1) (u/greet) (u/kind {:k :a}) (->Point 1) (a.read/twice 4) #?(:clj 1) (a.read/over 1)]")
                                :private #(ev "a.util" "(later 4)")
                                :tagged #(ev "a.read" "#my/twice 2")
                                :thrown #(ev "a.core" "(fails 1)")
                                :def #(ev "a.util" "(let [x 1] (defn other [] x))")
                                :method #(ev "a.util" "(defmethod kind :b [_] 1)")
                                :quoted #(ev "a.util" "'(def x 1)")
                                :endless #(ev "a.util" "(range)")
                                :slow #(clodolt/eval db "main" {:ns "a.util" :code "(Thread/sleep 60000)" :timeout-ms 6000})}))]
    (testing "all there is on the classpath loads, and nothing else"
      (is (= [nil #{"a.read" "a.util" "a.core"}] ((juxt :failed (comp set :loaded)) (:all results)))))
    (testing "a value, printed; resources, methods, full names and records"
      (let [r (:value results)]
        (is (= "[2 \"HELLO\" :a.util/a #a.core.Point{:x 1} 8 1 -9223372036854775808]" (:value r)) (pr-str r))
        (is (= "hi\n" (:out r)))
        (is (= ["a.util" "a.core" "a.read"] (:loaded r)) "what it takes, as Clojure would")
        (is (string? (:commit r)))))
    (is (= "4" (:value (:private results))) "in the namespace, so its private vars too")
    (is (= "4" (:value (:tagged results))))
    (testing "what is thrown, by definition"
      (let [{:keys [message data at]} (:thrown (:thrown results))]
        (is (= ["Boom" "{:x 1}"] [message data]))
        (is (= [["a.util/boom" 4] ["a.core/fails" 5]] (map (juxt :name :line) at)))
        (is (every? uuid? (map :id at)))))
    (testing "nothing is defined"
      (is (str/includes? (:refused (:def results)) "(defn)"))
      (is (str/includes? (:refused (:method results)) "(defmethod)"))
      (is (= "(def x 1)" (:value (:quoted results)))))
    (is (str/ends-with? (:value (:endless results)) " ...)"))
    (is (= "timeout" (:type (:thrown (:slow results)))))
    (testing "what does not load, once, by definition; and what is not written yet"
      (let [unit (some #(when (= "helper" (:name %)) (:unit %)) (vals (:vars (clodolt/graph db "main"))))
            edit (fn [text] (:db-after (clodolt/with (clodolt/db conn) [[:definitions {:change/id c :definition/id unit} {:definition/code text}]])))
            [bad good] (pmap (fn [f] (f))
                             [#(clodolt/eval (edit "(defn helper\n  [x]\n  ;; Helps.\n  (if x 1 2 3))") c {})
                              #(clodolt/eval (edit "(defn helper [x] (* 10 x))") c {:ns "a.core" :code "(run 2)"})])]
        (is (= [["a.util/helper" unit 4]] (map (juxt :name :id :line) (:failed bad))) "once, whatever requires it")
        (is (= "20" (:value good)) "the value `with` answered runs like any other")))
    (testing "asked for wrongly"
      (is (= :not-found (try (ev "no.such" "1") (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
      (is (= :forbidden (try (clodolt/eval (assoc db :role-of (constantly :reader)) "main" {}) (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))
