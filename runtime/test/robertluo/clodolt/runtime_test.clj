(ns robertluo.clodolt.runtime-test
  "Code run from the graph, in JVMs of its own. Makes anew databases
  clodolt_runtime_test and clodolt_kept_test,
  clodolt_offered_test and its registry."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.runtime :as runtime]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.redo :as redo])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- project
  "Database `dbname`, made anew, holding `files`, {path text}: the connection to it."
  [dbname files]
  (let [root (str (Files/createTempDirectory "clodolt-test"
                                             (make-array FileAttribute 0)))
        conn (do (db/drop! dbname) (clodolt/connect {:database dbname}))]
    (doseq [[path text] (dissoc files "deps.edn")]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    ;; read with it, but not there: importing would ask `clojure` for the
    ;; classpath, which takes seconds, and is asked again to run the code
    (let [dir (cond-> (clodolt/db (clodolt/connect {:directory root}))
                (files "deps.edn") (assoc-in [:files "deps.edn"]
                                     {:text (files "deps.edn")}))]
      (clodolt/transact conn (clodolt/edits dir (clodolt/db conn))))
    conn))

(def ^:private sources
  {"deps.edn"
     "{:paths [\"src\" \"res\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "res/greeting.txt" "hello"
   "res/data_readers.clj" "{my/twice a.read/twice}\n"
   "src/a/read.clj"
     "(ns a.read)\n\n(set! *unchecked-math* true)\n\n(defn over [^long x] (+ x Long/MAX_VALUE))\n\n(defn twice [x] (* 2 x))\n"
   "src/a/util.clj"
     (str
       "(ns a.util\n  (:require [clojure.java.io :as io] [clojure.string :as s]))\n\n(declare later)\n\n"
       "(defn helper [x] (later (inc x)))\n\n(defn- later [x] x)\n\n(defn greet [] (s/upper-case (slurp (io/resource \"greeting.txt\"))))\n\n"
       "(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n\n(defmulti kind :k)\n\n(defmethod kind :a [_] ::a)\n")
   "src/a/core.cljc"
     "(ns a.core\n  (:require [a.util :as u]))\n\n(defrecord Point [x])\n\n(defn run [x] #?(:clj (u/helper x) :cljs nil))\n\n(defn fails\n  [x]\n  ;; Is thrown through.\n  (inc x)\n  (u/boom x))\n"
   "src/a/view.cljs" "(ns a.view)\n\n(js/alert 1)\n"
   "scripts/build.clj" "(ns build (:require [no.such.lib]))\n"})

(defn- change-of
  [conn]
  (get-in (clodolt/transact conn
                            [[:changes nil
                              {:change/id :x :change/parents ["main"]}]])
          [:tempids :x]))

(deftest running-code
  (let [conn (project "clodolt_runtime_test" sources)
        db (clodolt/db conn)
        c (change-of conn)
        ;; one process for all, until it is ended
        ev (fn [ns code & [opts]]
             (runtime/eval db "main" (merge {:ns ns :code code} opts)))]
    (testing "a value, printed; resources, methods, full names and records"
      (let
        [r (ev
             "a.core"
             "(println \"hi\") [(run 1) (u/greet) (u/kind {:k :a}) (->Point 1) (a.read/twice 4) #?(:clj 1) (a.read/over 1)]")]
        (is
          (=
            "[2 \"HELLO\" :a.util/a #a.core.Point{:x 1} 8 1 -9223372036854775808]"
            (:value r))
          (pr-str r))
        (is (= "hi\n" (:out r)))
        (is (= ["a.util" "a.core" "a.read"] (:loaded r))
            "what it takes, as Clojure would")))
    (is (= "4" (:value (ev "a.util" "(later 4)")))
        "in the namespace, so its private vars too")
    (is (= "4" (:value (ev "a.read" "#my/twice 2"))))
    (testing "what is thrown, by definition"
      (let [{:keys [message data at]} (:thrown (ev "a.core" "(fails 1)"))]
        (is (= ["Boom" "{:x 1}"] [message data]))
        (is (= [["a.util/boom" 4] ["a.core/fails" 5]]
               (map (juxt :name :line) at)))
        (is (every? uuid? (map :id at)))))
    (testing "nothing is defined"
      (is (str/includes? (:refused (ev "a.util"
                                       "(let [x 1] (defn other [] x))"))
                         "(defn)"))
      (is (str/includes? (:refused (ev "a.util" "(defmethod kind :b [_] 1)"))
                         "(defmethod)"))
      (is (= "(def x 1)" (:value (ev "a.util" "'(def x 1)")))))
    (is (str/ends-with? (:value (ev "a.util" "(range)")) " ...)"))
    (is (= "timeout"
           (:type (:thrown
                    (ev "a.util" "(Thread/sleep 60000)" {:timeout-ms 3000})))))
    (is (= "ended" (:type (:thrown (ev "a.util" "(System/exit 3)")))))
    (testing "all there is on the classpath loads, and nothing else"
      (is (= [nil #{"a.read" "a.util" "a.core"}]
             ((juxt :failed (comp set :loaded))
               (runtime/eval db "main" {:fresh true})))))
    (testing
      "what does not load, once, by definition; and what is not written yet"
      (let [unit (some #(when (= "helper" (:name %)) (:unit %))
                       (vals (:vars (clodolt/graph db "main"))))
            edit (fn [text]
                   (:db-after (clodolt/with (clodolt/db conn)
                                            [[:definitions
                                              {:change/id c :definition/id unit}
                                              {:definition/code text}]])))]
        (is (= [["a.util/helper" unit 4]]
               (map (juxt :name :id :line)
                 (:failed
                   (runtime/eval
                     (edit "(defn helper\n  [x]\n  ;; Helps.\n  (if x 1 2 3))")
                     c
                     {}))))
            "once, whatever requires it")
        (is (= "20"
               (:value (runtime/eval (edit "(defn helper [x] (* 10 x))")
                                     c
                                     {:ns "a.core" :code "(run 2)"})))
            "the value `with` answered runs like any other")))
    (testing "asked for wrongly"
      (is (= :not-found
             (try (ev "no.such" "1")
                  (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
      (is (= :forbidden
             (try
               (runtime/eval (assoc db :role-of (constantly :reader)) "main" {})
               (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))

;; ---------------------------------------------------------------------------
;; A process kept from one evaluation to the next
(def ^:private kept-sources
  {"deps.edn"
     "{:paths [\"src\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
   "src/b/low.clj"
     (str
       "(ns b.low)\n\n(defn base [x] (+ x 1))\n\n(def table (mapv base [1 2]))\n\n(def size (count table))\n\n"
       "(def seen (atom 0))\n\n(defn see [] (swap! seen inc))\n\n(defn build [x] (list 'inc x))\n\n(defmacro made [x] (build x))\n\n"
       "(defmulti kind :k)\n\n(defmethod kind :a [_] (base 1))\n\n(defn spare [] 1)\n\n(def ^:dynamic *mode* :low)\n")
   "src/b/top.clj"
     (str
       "(ns b.top\n  (:require [b.low :as low]))\n\n(defn sum [] (reduce + low/table))\n\n(def total (sum))\n\n(defn compiled [] (low/made 5))\n\n"
       "(defrecord Box [w])\n\n(defn boxed [] (:w (->Box total)))\n\n(defmethod low/kind :b [_] total)\n\n(defn mode [] (binding [low/*mode* :top] low/*mode*))\n")
   "src/b/apart.clj" "(ns b.apart)\n\n(defn one [] 1)\n"})

(def ^:private everything
  "[low/table total (compiled) (boxed) (low/see) (low/kind {:k :a}) (low/kind {:k :b}) (mode)]")

(deftest keeping-a-process
  (let [conn (project "clodolt_kept_test" kept-sources)
        c (change-of conn)
        db (clodolt/db conn)
        g (clodolt/graph db c)
        unit (fn [nm]
               (some #(when (= nm (:name %)) (:unit %)) (vals (:vars g))))
        edit (fn [db nm text]
               (:db-after (clodolt/with
                            db
                            [[:definitions
                              {:change/id c :definition/id (unit nm)}
                              (when text {:definition/code text})]])))]
    ;; no process: what is to be evaluated again is told from the two graphs
    (let [facts (fn [db]
                  (redo/facts (clodolt/graph db c)
                              (#'process/code db c ["src"])))
          held (assoc (facts db) :loaded #{"b.low" "b.top" "b.apart"})
          plan (fn [db]
                 (let [now (facts db)]
                   (update (redo/plan held now)
                           :again
                           #(set (for [[_ ids] %
                                       id ids]
                                   (get-in now [:units id :name]))))))]
      (testing "nothing, of the same graph"
        (is (= {:again #{} :dropped [] :gone []} (plan db))))
      (testing "what ran the code edited as it was loaded, nothing else"
        (is (= {:again #{"b.low/base" "b.low/table" "b.low/size" "b.top/total"}
                :dropped []
                :gone []}
               (plan (edit db "base" "(defn base [x] (+ x 10))")))))
      (testing "and what a macro expanded, when what it calls is another"
        (is (contains?
              (:again (plan (edit db "build" "(defn build [x] (list 'dec x))")))
              "b.top/compiled")))
      (testing "what was removed is dropped"
        (is (= [["b.low" "spare"]] (:dropped (plan (edit db "spare" nil))))))
      (testing "where that cannot be told to be right, a new process"
        (is (:restart (plan (edit db "Box" "(defrecord Box [w h])")))))
      (testing "nor may a namespace be there that adds to those asked for"
        (is (= ["b.top" nil nil]
               (map #(redo/stranger held (facts db) [%])
                 ["b.low" "b.top" "b.apart"])))))
    (let [top {:ns "b.top" :code everything}
          ev (fn [db] ((juxt :value :restarted) (runtime/eval db c top)))
          start "[[2 3] 5 6 5 1 2 5 :top]"]
      (is (= [start nil] (ev db)))
      (testing "nothing is loaded again, and state is as loading left it"
        (is (= [start [] [] nil]
               ((juxt :value :loaded :again :restarted)
                 (runtime/eval db c top)))))
      (testing "an edit is evaluated in the process there is"
        (is (= ["[[11 12] 23 6 23 1 11 23 :top]" nil]
               (ev (edit db "base" "(defn base [x] (+ x 10))")))))
      (testing "what does not load is told, and is over once it does"
        (is (= ["b.low/base"]
               (map :name
                 (:failed (runtime/eval
                            (edit db "base" "(defn base [x] (if x 1 2 3))")
                            c
                            top)))))
        (is (= [start nil] (ev db))))
      (testing "or in a new one, which is told: here the process finds out"
        (is (:restarted (runtime/eval (edit db "*mode*" "(def *mode* :low)")
                                      c
                                      {:ns "b.top" :code "1"}))))
      (testing "nor is one kept where what was evaluated still runs"
        (ev db)
        (runtime/eval db
                      c
                      {:ns "b.top"
                       :code "(do (future (Thread/sleep 100000)) nil)"})
        (is (seq (:loaded (runtime/eval db c top))))))))

;; ---------------------------------------------------------------------------
;; Offered by a server
(def ^:private dbname "clodolt_offered_test")

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- server
  "Project t, made anew of these files and `extra` ones, on a server given
  `collections`: ann is its admin, max a member, rita a
  reader. {:root directory :as (fn [user] connection to the server) :reg}."
  ([extra] (server extra runtime/collections))
  ([extra collections]
   (let
     [registry (str dbname "_registry")
      files
        (merge
          {"src/a/util.clj"
             "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
           "src/a/core.clj"
             "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
          extra)
      _ (project dbname files)
      _ (db/drop! registry)
      as (fn [user]
           (clodolt/connect {:registry registry
                             :user (who user)
                             :founder? (= "root" user)
                             :collections collections}))]
     (clodolt/transact
       (as "root")
       [[:registry nil
         {:project/name "t" :project/database dbname :project/admin "ann"}]])
     (let [t (clodolt/connect
               {:registry registry :project "t" :user (who "ann")})]
       (doseq [[user role] {"max" :member "rita" :reader}]
         (clodolt/transact t
                           [[:grants nil {:grant/user user :grant/role role}]]))
       {:as as
        :reg (:reg (as "root"))
        :root (:directory (clodolt/settings (clodolt/db t)))}))))

(defn- puller
  "{role pattern inside the project} -> what it answers."
  [{:keys [as]}]
  (let [conns (into {}
                    (for [[role user]
                            {:admin "ann" :member "max" :reader "rita"}]
                      [role (as user)]))]
    (fn [m]
      (let [[role p] (first m)]
        (clodolt/pull (conns role) {:projects {:t p}})))))

(defn- code-of [r] (:code (first (:errors r))))

(def ^:private util-test
  "(ns a.util-test
  (:require [a.util :refer [helper]]
            [clojure.test :refer [deftest is]]))

(deftest helper-adds-one (is (= 2 (helper 1))))

(deftest helper-fails (is (= 3 (helper 1))))
")

(def ^:private run-command
  ["clojure" "-M" "-e"
   "(require 'clojure.test 'a.util-test) (let [r (clojure.test/run-tests 'a.util-test)] (shutdown-agents) (System/exit (if (clojure.test/successful? r) 0 1)))"])

(deftest running-a-changes-tests
  (let [repo (server {"deps.edn" "{:paths [\"src\" \"test\"]}\n"
                      "test/a/util_test.clj" util-test})
        pull (puller repo)
        main (:change/id
               ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        run {:change/id main :test/run? true :test/wait-ms 120000}]
    (testing "the project's directory is where it was imported from"
      (is (= (.getCanonicalPath (io/file (:root repo)))
             (:project/directory
               ('p (pull '{:reader {:project {{:project/name "t"} ?p}}}))))))
    (testing "its test command is a server admin's to set"
      (is (= :forbidden
             (code-of (pull {:admin {:project {[{:project/name "t"}
                                                {:project/test-command
                                                   run-command}]
                                                 '?project}}}))))
      (registry/add-server-admin! (:reg repo) "ann")
      (is (= run-command
             (:project/test-command
               ('project
                (pull {:admin {:project {[{:project/name "t"}
                                          {:project/test-command run-command}]
                                           '?project}}}))))))
    (testing
      "no run is kept until one is asked for, and a reader may not start one"
      (is (nil? ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))))
      (is (= :forbidden (code-of (pull {:reader {:test-runs {run '?r}}})))))
    (testing "a member runs the change's tests"
      (let [r ('r (pull {:member {:test-runs {run '?r}}}))]
        (is (m/validate runtime/tests-run r))
        (is (= :done (:test/state r)))
        (is (false? (:test/passed? r)))
        (is (= 1 (:test/exit r)))
        (is (= {:tests 2 :assertions 2 :failures 1 :errors 0} (:test/counts r)))
        (is (= [{:test/var "a.util-test/helper-fails"
                 :test/kind :fail
                 :test/file "util_test.clj"
                 :test/line 7
                 :test/expected "(= 3 (helper 1))"
                 :test/actual "(not (= 3 2))"}]
               (:test/failures r)))
        (testing "and the run is kept for the commit"
          (is (= (:test/started r)
                 (:test/started ('r
                                 (pull {:reader {:test-runs {{:change/id main}
                                                               '?r}}}))))))))))

(deftest evaluating
  (let
    [pull
       (puller
         (server
           {"deps.edn"
              "{:paths [\"src\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
            "src/a/far.clj"
              "(ns a.far)\n\n(defn far [x]\n  (throw (ex-info \"Far\" {:x x})))\n"}))
     main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}})
                  ['c :change/id])
     c (get-in (pull {:member {:changes {[nil {:change/parents [main]}] '?c}}})
               ['c :change/id])
     ev (fn [role change q]
          (pull {role {:evals {(assoc q :change/id change) '?r}}}))
     run {:eval/ns "a.core" :eval/code "(run 1)"}
     r ('r (ev :member c run))]
    (is (m/validate runtime/evaluation r))
    (is (= ["2" c] ((juxt :eval/value :eval/change) r)))
    (is (= :forbidden (code-of (ev :reader c run))))
    (is (= :invalid-mutation (code-of (ev :member c {:eval/code "1"}))))
    (is (= :not-found (code-of (ev :member c (assoc run :eval/ns "no.such")))))
    (is (nil? ('r (ev :member "ffff" run))))
    (is (:eval/refused ('r (ev :member c (assoc run :eval/code "(def x 1)")))))
    (let [r ('r (ev :member c {:eval/ns "a.far" :eval/code "(far 1)"}))]
      (is (m/validate runtime/evaluation r))
      (is (= ["Far" "{:x 1}" ["a.far/far"]]
             ((juxt :eval/message
                    :eval/data
                    (comp (partial map :eval/name) :eval/at))
               (:eval/thrown r)))))
    (testing "what is written is what runs, and what does not load is told"
      (let [d (get-in (pull {:member {:vars {{:change/id c
                                              :var/ns "a.util"
                                              :var/name "helper"}
                                               '?v}}})
                      ['v :var/definition])
            write (fn [text]
                    (pull {:member {:definitions {[{:change/id c
                                                    :definition/id d}
                                                   {:definition/code text}]
                                                    '?d}}}))]
        (write "(defn helper [x] (* 7 x))")
        (is (= "7" (:eval/value ('r (ev :member c run)))))
        (is (= "2" (:eval/value ('r (ev :member main run))))
            "each change its own")
        (write "(defn helper [x] (if x 1 2 3))")
        (let [r ('r (ev :member c {}))]
          (is (m/validate runtime/evaluation r))
          (is (= [["a.util/helper" d]]
                 (map (juxt :eval/name :eval/unit) (:eval/failed r)))))))))

(deftest not-offered
  (let [pull (puller (server {} nil))
        main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}})
                     ['c :change/id])]
    (doseq [k [:evals :test-runs]]
      (is (:errors (pull {:member {k {{:change/id main} '?r}}}))))))
