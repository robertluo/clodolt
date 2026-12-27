(ns robertluo.clodolt.runtime-test
  "Code run from the graph, in JVMs of its own. Makes anew databases
  clodolt_runtime_test and clodolt_kept_test."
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
        ev (fn ([ns code] (clodolt/eval db "main" {:ns ns :code code :fresh true})))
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
                                :exit #(ev "a.util" "(System/exit 3)")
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
    (is (= "ended" (:type (:thrown (:exit results)))))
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

;; ---------------------------------------------------------------------------
;; A process kept from one evaluation to the next

(def ^:private kept-sources
  {"deps.edn" "{:paths [\"src\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "src/b/low.clj" (str "(ns b.low)\n\n(defn base [x] (+ x 1))\n\n(def table (mapv base [1 2]))\n\n(def size (count table))\n\n"
                        "(def seen (atom 0))\n\n(defn see [] (swap! seen inc))\n\n(defn build [x] (list 'inc x))\n\n(defmacro made [x] (build x))\n\n"
                        "(defmulti kind :k)\n\n(defmethod kind :a [_] (base 1))\n\n(defn spare [] 1)\n\n(def ^:dynamic *mode* :low)\n")
   "src/b/top.clj" (str "(ns b.top\n  (:require [b.low :as low]))\n\n(defn sum [] (reduce + low/table))\n\n(def total (sum))\n\n(defn compiled [] (low/made 5))\n\n"
                        "(defrecord Box [w])\n\n(defn boxed [] (:w (->Box total)))\n\n(defmethod low/kind :b [_] total)\n\n(defn mode [] (binding [low/*mode* :top] low/*mode*))\n")
   "src/b/apart.clj" "(ns b.apart)\n\n(defn one [] 1)\n"})

(def ^:private everything
  "[low/table total (compiled) (boxed) (low/see) (low/kind {:k :a}) (low/kind {:k :b}) (mode)]")

(deftest keeping-a-process
  (let [conn (files/project "clodolt_kept_test" kept-sources)
        c (change-of conn)
        g (clodolt/graph (clodolt/db conn) c)
        unit (fn [nm] (some #(when (= nm (:name %)) (:unit %)) (vals (:vars g))))
        edit (fn [db nm text] (:db-after (clodolt/with db [[:definitions {:change/id c :definition/id (unit nm)} (when text {:definition/code text})]])))
        top {:ns "b.top" :code everything}
        ;; what the process kept answers, and that a new one says the same
        both (fn [db opts]
               (let [[kept fresh] (map deref [(future (clodolt/eval db c opts)) (future (clodolt/eval db c (assoc opts :fresh true)))])
                     said #(select-keys % [:value :failed :thrown :refused])]
                 (is (= (said fresh) (said kept)))
                 kept))
        db (clodolt/db conn)
        start (both db top)]
    (is (= "[[2 3] 5 6 5 1 2 5 :top]" (:value start)))
    (testing "nothing is loaded again, and state is as loading left it"
      (is (= [(:value start) [] [] nil] ((juxt :value :loaded :again :restarted) (both db top)))))
    (testing "what ran the code edited as it was loaded runs again, nothing else"
      (let [r (both (edit db "base" "(defn base [x] (+ x 10))") top)]
        (is (= ["[[11 12] 23 6 23 1 11 23 :top]" nil] ((juxt :value :restarted) r)))
        (is (= #{"b.low/base" "b.low/table" "b.low/size" "b.top/total"} (set (:again r))))))
    (testing "and what a macro expanded, when what it calls is another"
      (let [r (both (edit db "build" "(defn build [x] (list 'dec x))") top)]
        (is (= ["[[2 3] 5 4 5 1 2 5 :top]" nil] ((juxt :value :restarted) r)))
        (is (some #{"b.top/compiled"} (:again r)))))
    (testing "what does not load is told, and is over once it does"
      (is (= ["b.low/base"] (map :name (:failed (both (edit db "base" "(defn base [x] (if x 1 2 3))") top)))))
      (is (= [(:value start) nil] ((juxt :value :restarted) (both db top)))))
    (testing "what was removed is not there"
      (is (= "2" (:value (both db {:ns "b.low" :code "(inc (spare))"}))))
      (is (:thrown (both (edit db "spare" nil) {:ns "b.low" :code "(inc (spare))"}))))
    (testing "where that cannot be told to be right, a new process"
      (both db top)
      (is (:restarted (both (edit db "Box" "(defrecord Box [w h])") {:ns "b.top" :code "(count (->Box 1 2))"})))
      (both db top)
      (is (:restarted (both (edit db "*mode*" "(def *mode* :low)") {:ns "b.top" :code "1"}))))
    (testing "nor one where what was evaluated still runs"
      (both db top)
      (clodolt/eval db c {:ns "b.top" :code "(do (future (Thread/sleep 100000)) nil)"})
      (is (seq (:loaded (clodolt/eval db c top)))))
    (testing "a namespace loaded for another evaluation adds nothing to this"
      (both db top)
      (is (:thrown (both db {:ns "b.low" :code "(kind {:k :b})"}))))))
