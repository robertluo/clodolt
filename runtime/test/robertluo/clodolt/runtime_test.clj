(ns robertluo.clodolt.runtime-test
  "That code runs from the graph, in processes of its own, and is offered by a
  server: how it is all connected. What is to be run again, and what is told, is
  tested without a process beside this. Makes anew databases
  clodolt_runtime_test, clodolt_offered_test and its registry."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.runtime :as runtime])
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
       "(defn boom\n  [x]\n  ;; Throws.\n  (throw (ex-info \"Boom\" {:x x})))\n\n(defmulti kind :k)\n\n(defmethod kind :a [_] ::a)\n\n(def seen (atom (helper 3)))\n")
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
        c (change-of conn)
        db (clodolt/db conn)
        unit (some #(when (= "helper" (:name %)) (:unit %)) (vals (:vars (clodolt/graph db c))))
        edit (fn [text] (:db-after (clodolt/with db [[:definitions {:change/id c :definition/id unit} {:definition/code text}]])))
        ev (fn [db ns code & [opts]] (runtime/eval db c (merge {:ns ns :code code} opts)))
        everything "(println \"hi\") [(run 1) (u/greet) (u/kind {:k :a}) (->Point 1) (a.read/twice 4) #?(:clj 1) (a.read/over 1)]"]
    (testing "a value, printed; resources, methods, full names, records and compiler settings"
      (is (= {:value "[2 \"HELLO\" :a.util/a #a.core.Point{:x 1} 8 1 -9223372036854775808]" :out "hi\n" :loaded ["a.util" "a.core" "a.read"] :again []}
             (ev db "a.core" everything))))
    (testing "in the process there is, which finds what loading left"
      (is (= ["[5 4]" []] ((juxt :value :loaded) (ev db "a.util" "[(swap! seen inc) #my/twice 2]"))))
      (is (= "5" (:value (ev db "a.util" "(swap! seen inc)")))))
    (is (= [["a.util/boom" 4] ["a.core/fails" 5]] (map (juxt :name :line) (:at (:thrown (ev db "a.core" "(fails 1)"))))))
    (is (:refused (ev db "a.util" "(let [x 1] (defn other [] x))")))
    (testing "an edit is evaluated there, with what ran it"
      (is (= ["[31 20]" ["a.util/helper" "a.util/seen"] nil]
             ((juxt :value :again :restarted) (ev (edit "(defn helper [x] (* 10 x))") "a.util" "[(swap! seen inc) (helper 2)]")))
          "seen was made by it"))
    (testing "what does not load is told, by definition, and over once it does"
      (is (= [["a.util/helper" unit 4]] (map (juxt :name :id :line) (:failed (runtime/eval (edit "(defn helper\n  [x]\n  ;; Helps.\n  (if x 1 2 3))") c {})))))
      (is (= ["2" nil] ((juxt :value :restarted) (ev db "a.util" "(helper 1)")))))
    (testing "where the process finds that it cannot, a new one is started, which is told"
      (is (= ["3" "What uses a.util/helper is compiled otherwise now"]
             ((juxt :value :restarted) (ev (edit "(defn helper ^long [^long x] (+ 2 x))") "a.util" "(helper 1)")))))
    (is (= "timeout" (:type (:thrown (ev db "a.util" "(Thread/sleep 60000)" {:timeout-ms 5000})))))
    (is (= [:not-found :forbidden]
           (map #(try (%) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))
                [#(ev db "no.such" "1") #(ev (assoc db :role-of (constantly :reader)) "a.util" "1")])))))

;; ---------------------------------------------------------------------------
;; Offered by a server
(def ^:private dbname "clodolt_offered_test")

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- server
  "Project t, made anew of these files and `extra` ones, on a server given
  `collections`: ann is its admin, max a member, rita a
  reader. {:project connection :as (fn [user] connection to the server) :reg}."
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
        :project t}))))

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

(deftest offered
  (let [repo (server {"deps.edn" "{:paths [\"src\" \"test\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
                      "test/a/util_test.clj" util-test})
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        run {:change/id main :test/run? true :test/wait-ms 60000}
        ev {:change/id main :eval/ns "a.core" :eval/code "(run 1)"}]
    (testing "a reader runs nothing"
      (is (nil? ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))))
      (is (= [:forbidden :forbidden] (map code-of [(pull {:reader {:test-runs {run '?r}}}) (pull {:reader {:evals {ev '?r}}})]))))
    (registry/add-server-admin! (:reg repo) "ann")
    (is (= run-command (:test-command (clodolt/settings (:db-after (clodolt/transact (:project repo) [[:project {:project/name "t"} {:project/test-command run-command}]]))))))
    (let [tests (future ('r (pull {:member {:test-runs {run '?r}}})))
          r ('r (pull {:member {:evals {ev '?r}}}))]
      (is (m/validate runtime/evaluation r))
      (is (= ["2" main] ((juxt :eval/value :eval/change) r)))
      (is (m/validate runtime/tests-run @tests))
      (is (= [:done false 1 {:tests 2 :assertions 2 :failures 1 :errors 0} ["a.util-test/helper-fails"]]
             ((juxt :test/state :test/passed? :test/exit :test/counts (comp (partial map :test/var) :test/failures)) @tests)))
      (is (= @tests ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))) "the run is kept for the commit"))
    (is (= :invalid-mutation (code-of (pull {:member {:evals {{:change/id main :eval/code "1"} '?r}}}))))
    (is (nil? ('r (pull {:member {:evals {{:change/id "ffff"} '?r}}}))))))

(deftest not-offered
  (let [pull (puller (server {} nil))
        main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}})
                     ['c :change/id])]
    (doseq [k [:evals :test-runs]]
      (is (:errors (pull {:member {k {{:change/id main} '?r}}}))))))
