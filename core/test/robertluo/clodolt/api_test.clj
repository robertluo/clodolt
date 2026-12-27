(ns robertluo.clodolt.api-test
  "The API: shapes, reads, writes, serving and changed paths. The shape
  tests are pure; the others make anew databases clodolt_api_test and clodolt_api_test_registry: one
  project, t, where ann is admin, max a member and rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.edit :as edit]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.corpus :as corpus]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.store :as store]
            [sg.flybot.lasagna.collection :as coll])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private shapes
  {:namespaces ::schema/namespace :vars ::schema/var :definitions ::schema/definition
   :methods ::schema/method :extensions ::schema/extension :files ::schema/file
   :assets ::schema/asset :decisions ::schema/decision :conflicts ::schema/conflict})

(defn- invalid
  "The entities of graph `g` that do not fit the schema, with why."
  [g]
  (for [[k es] (shape/entities "kchange" g)
        :let [s (schema/schema (shapes k))]
        e es
        :when (not (m/validate s e))]
    {:collection k :entity e :why (me/humanize (m/explain s e))}))

(def ^:private sample "(ns ^:no-doc a.util
  \"Utils, see [[clojure.string/join]].\"
  (:require [clojure.string :as s :refer [join]]
            [clojure.set :as-alias cs])
  (:import (java.io File)))

(set! *warn-on-reflection* true)

;; lead
(defn helper \"Helps. See [[other]].\" [x]
  (s/join [x ::s/k ::k :a/b #::s{:a 1} #:x{:b 2} #?(:clj 1 :cljs 2) #?@(:clj [3])
           #inst \"2020-01-01\" 0x10 \\a #\"re\" true nil #_ y ^:m z #^:old w
           'q `(sq ~x ~@[x]) #'join @(atom 1) #(inc %) #{1}])) ; tr

(defmulti m :k)
(defmethod m :a [x] x)

(defprotocol P (pm [this]))
(extend-protocol P String (pm [this] this))

(defrecord R [a])
")

(deftest every-shape-fits-the-schema
  (testing "every kind of node and entity"
    (let [g (graph/build [{:path "src/a/util.clj" :text sample}])
          es (shape/entities "kchange" g)]
      (is (empty? (invalid g)))
      (is (= 1 (count (:methods es))))
      (is (= 1 (count (:extensions es))))
      (let [ns (some #(when (= "a.util" (:ns/name %)) %) (:namespaces es))]
        (is (= {:node/kind :keyword :keyword/name "no-doc"} (:ns/meta ns))
            "the name's metadata, as written")
        (is (= ["s" nil] (map :require/as (:ns/requires ns))))
        (is (= ["cs"] (keep :require/as-alias (:ns/requires ns))))
        (is (= 1 (count (:ns/after ns))) "set! is attached to the ns form"))
      (let [helper (some #(when (= "helper" (:var/name %)) %) (:vars es))
            d (some #(when (= (:var/definition helper) (:definition/id %)) %) (:definitions es))]
        (is (= [{:node/kind :comment :comment/text ";; lead"}] (:definition/before d)))
        (is (= {:node/kind :name :name/var (:var/id helper)} (get-in d [:definition/form :node/items 1])))
        (is (= :doc (get-in d [:definition/form :node/items 2 :node/kind]))))
      (let [r (some #(when (= "R" (:var/name %)) %) (:vars es))
            d (some #(when (= (:var/definition r) (:definition/id %)) %) (:definitions es))]
        (is (< 1 (count (:definition/vars d))) "a defrecord defines its constructors too"))))
  (testing "this project's own code"
    (is (empty? (invalid (graph/build (corpus/project-sources)))))))

;; ---------------------------------------------------------------------------
;; Pulling

(def ^:private dbname "clodolt_api_test")
(def ^:private regname "clodolt_api_test_registry")

(defn- setup
  "Project t, imported from a directory of these files and `extra` ones."
  ([] (setup {}))
  ([extra]
  (let [root (str (Files/createTempDirectory "clodolt-project" (make-array FileAttribute 0)))]
    (doseq [[path text] (merge {"deps.edn" "{:paths [\"src\"]}\n"
                                "README.md" "# a\n"
                                "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
                                "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
                               extra)]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/drop! dbname)
    (db/drop! regname)
    (let [repo (files/import-dir (clodolt/connect {:database dbname}) root)
          reg (registry/open {:db regname})]
      (registry/create! reg {:name "t" :database dbname :admin "ann"} "root")
      (registry/grant! reg "t" "max" :member "ann")
      (registry/grant! reg "t" "rita" :reader "ann")
      (assoc repo :reg reg :root root)))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(def ^:private users {:reader (who "rita") :member (who "max") :admin (who "ann")})

(defn- puller
  "Pulls, in project t, patterns written {role pattern}: as the user who
  holds that role."
  [repo]
  (fn [p]
    (let [[role sub] (first p)]
      (api/pull (:reg repo) (users role) {:projects {:t sub}}))))

(defn- fits? [k x] (m/validate (schema/schema k) x))

(deftest pulling-history-and-code
  (let [repo (setup)
        pull (puller repo)
        {cs 'cs} (pull '{:reader {:changes ?cs}})
        main (:change/id (first cs))]
    (testing "changes"
      (is (every? #(fits? ::schema/change %) cs))
      (is (= ["main"] (:change/branches (first cs))))
      (is (:change/immutable? (first cs)))
      (is (= main (get-in (pull '{:reader {:changes {{:branch/name "main"} ?c}}}) ['c :change/id])))
      (is (= main (get-in (pull {:reader {:changes {{:change/id (subs main 0 12)} '?c}}}) ['c :change/id]))
          "a prefix is enough"))
    (testing "branches and operations"
      (is (= [{:branch/name "main" :branch/change main :branch/protected? true
               :branch/commit (:change/commit ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))}]
             ('bs (pull '{:reader {:branches ?bs}}))))
      (is (= ('bs (pull '{:reader {:branches ?bs}})) ('bs (pull '{:member {:branches ?bs}})))
          "a member reads every branch")
      (let [ops ('os (pull '{:reader {:operations ?os}}))]
        (is (every? #(fits? ::schema/operation %) ops))
        (is (= [:transact :init] (map :op/kind ops)))
        (is (= main (get-in (first ops) [:op/branches "main"])))))
    (testing "code"
      (let [helper ('v (pull {:reader {:vars {{:change/id main :var/ns "a.util" :var/name "helper"} '?v}}}))
            {d 'd refs 'refs text 'text}
            (pull {:reader {:definitions {{:change/id main :definition/id (:var/definition helper)} '?d}
                            :references {{:change/id main :var/id (:var/id helper)} '?refs}
                            :files/text {{:change/id main :file/path "src/a/util.clj"} '?text}}})]
        (is (fits? ::schema/var helper))
        (is (fits? ::schema/definition d))
        (is (= [(:var/id helper)] (:definition/vars d)))
        (is (= 2 (count refs)) "used by other and by run")
        (is (every? #(fits? ::schema/reference %) refs))
        (is (str/includes? text "(defn helper [x] (inc x))"))
        (is (= 3 (count ('fs (pull {:reader {:files {{:change/id main} '?fs}}})))) "deps.edn too")
        (is (= ["README.md"] (map :asset/path ('as (pull {:reader {:assets {{:change/id main} '?as}}})))))
        (testing "the other files listed without their bytes"
          (let [[a] ('ai (pull {:reader {:assets/index {{:change/id main} '?ai}}}))
                content (:asset/content ('a (pull {:reader {:assets {{:change/id main :asset/path "README.md"} '?a}}})))]
            (is (= {:asset/path "README.md" :asset/size (alength ^bytes content) :asset/executable? false} a))))))
    (testing "a pattern takes just what it names"
      (is (= "helper" ('n (pull {:reader {:vars {{:change/id main :var/ns "a.util" :var/name "helper"}
                                                {:var/name '?n}}}})))))))

(deftest roles-are-schemas
  (let [{:keys [reg]} (setup)
        pull (fn [user p] (api/pull reg (who user) p))
        code (fn [r] (get-in r [:errors 0 :code]))
        tree (fn [user] (-> (coll/realize (:schema ((api/api-fn reg) {:user (who user)}))) (nth 2) (nth 1) (nth 2) (nth 1)))]
    (testing "a role is the tree it holds"
      (is (seq ('cs (pull "rita" '{:projects {:t {:changes ?cs}}}))))
      (is (= :schema-violation (code (pull "rita" '{:projects {:t {:grants ?gs}}}))) "only an admin's holds grants")
      (is (= [{:grant/user "ann" :grant/role :admin} {:grant/user "max" :grant/role :member}
              {:grant/user "rita" :grant/role :reader}]
             ('gs (pull "ann" '{:projects {:t {:grants ?gs}}}))))
      (is (= :schema-violation (code (pull "ann" '{:projects {:t {:changez ?cs}}}))) "the schema says what there is"))
    (testing "and what its collections take"
      (let [takes (fn [user k] (some (fn [[ck [kind a]]]
                                       (when (= k ck) (set (map first (drop 2 (if (= :vector kind) (:ilookup a) a))))))
                                     (drop 2 (tree user))))]
        (is (= #{:read} (takes "rita" :changes) (takes "rita" :vars)))
        (is (= #{:read :create :update :delete} (takes "max" :changes)))
        (is (= #{:read :update} (takes "max" :vars)) "a var goes with its definition")
        (is (= #{:read} (takes "max" :project)))
        (is (= #{:read :update :delete} (takes "ann" :project))))
      (is (= :schema-violation (code (pull "rita" '{:projects {:t {:changes {[nil {:change/parents ["x"]}] ?changes}}}})))
          "a reader's writes are not in its schema")
      (is (= :invalid-pattern (code (pull "max" '{:projects {:t {:operations {[nil {:op/kind :undo}] ?operations}}}})))
          "a member's operations are squashes"))
    (testing "a project you hold no role in is not there"
      (is (:errors (pull "zed" '{:projects {:t {:changes ?cs}}})))
      (is (= {} ('ps (pull "zed" '{:projects ?ps}))))
      (is (:errors (pull "rita" '{:projects {:nope {:changes ?cs}}}))))
    (testing "grants"
      (is (= {:grant/user "zed" :grant/role :reader}
             ('grants (pull "ann" '{:projects {:t {:grants {[nil {:grant/user "zed" :grant/role :reader}] ?grants}}}}))))
      (is (seq ('cs (pull "zed" '{:projects {:t {:changes ?cs}}}))))
      (is (= :invalid-mutation (code (pull "ann" '{:projects {:t {:grants {[{:grant/user "ann"} {:grant/role :member}] ?grants}}}})))
          "a project keeps an admin")
      (is (true? ('grants (pull "ann" '{:projects {:t {:grants {[{:grant/user "zed"} nil] ?grants}}}}))))
      (is (:errors (pull "zed" '{:projects {:t {:changes ?cs}}}))))
    (testing "the project itself"
      (is (= "Tests" (:project/description ('project (pull "ann" '{:projects {:t {:project {[{:project/name "t"}
                                                                                               {:project/description "Tests"}] ?project}}}})))))
      (is (= "Tests" ('d (pull "rita" '{:projects {:t {:project {{:project/name "t"} {:project/description ?d}}}}}))))
      (is (= ["t"] (map :project/name ('ps (pull "rita" '{:projects {:t {:project ?ps}}}))))
          "a collection like any other: listed, its one entity")
      (is (nil? ('p (pull "rita" '{:projects {:t {:project {{:project/name "u"} ?p}}}}))))
      (is (true? ('project (pull "ann" '{:projects {:t {:project {[{:project/name "t"} nil] ?project}}}}))))
      (is (:errors (pull "ann" '{:projects {:t {:changes ?cs}}})) "deleted, it is no one's"))
    (testing "the registry is a server admin's"
      (is (= :schema-violation (code (pull "ann" '{:registry ?r}))))
      (registry/add-server-admin! reg "root")
      (is (= [true] (map :project/deleted? ('r (pull "root" '{:registry ?r}))))
          "a server admin sees deleted projects, and holds no role in them")
      (is (false? (:project/deleted? ('registry (pull "root" '{:registry {[{:project/name "t"} {:project/deleted? false}] ?registry}}))))
          "restored")
      (is (seq ('cs (pull "ann" '{:projects {:t {:changes ?cs}}}))) "grants and all")
      (is (= :invalid-mutation (code (pull "root" '{:registry {[{:project/name "t"} nil] ?registry}})))
          "only a deleted project is purged")
      (let [p ('registry (pull "root" '{:registry {[nil {:project/name "fresh" :project/database "clodolt_api_test_fresh"
                                                         :project/admin "ann"}] ?registry}}))]
        (try
          (is (= "clodolt_api_test_fresh" (:project/database p)))
          (is (= ["main"] (map :branch/name ('bs (pull "ann" '{:projects {:fresh {:branches ?bs}}}))))
              "a new database, ready for changes")
          (is (= :invalid-pattern (code (pull "root" '{:registry {[nil {:project/name "Bad name"}] ?registry}}))))
          (is (= :invalid-mutation (code (pull "root" '{:registry {[nil {:project/name "again" :project/database "clodolt_api_test"}] ?registry}})))
              "a database is one project's")
          (finally
            (pull "ann" '{:projects {:fresh {:project {[{:project/name "fresh"} nil] ?project}}}})
            (is (true? ('registry (pull "root" '{:registry {[{:project/name "fresh"} nil] ?registry}}))) "purged")))
        (is (nil? (registry/project reg "fresh")))))))

(deftest writes-are-done-on-behalf-of-the-caller
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        x (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main] :change/description "Work"}] '?changes}}})))
        author #(:change/author ('c (pull {:reader {:changes {{:change/id x} '?c}}})))
        last-op #(first ('os (pull '{:reader {:operations ?os}})))]
    (is (= {:author/name "max" :author/email "max@example.com"} (author)) "a new change is its maker's")
    (is (= "max" (:op/user (last-op))))
    (pull {:admin {:changes {[{:change/id x} {:change/description "Reworded"}] '?changes}}})
    (is (= "max" (:author/name (author))) "a rewrite keeps the author, as in jj")
    (is (= "ann" (:op/user (last-op))) "the operation is the rewriter's")
    (pull {:admin {:operations {[nil {:op/kind :undo}] '?operations}}})
    (is (= ["ann" :undo] ((juxt :op/user :op/kind) (last-op))))
    (is (:errors (api/pull (:reg repo) "ann" '{:projects ?ps})) "an identity is a name and an email")))

;; ---------------------------------------------------------------------------
;; Writing history

(defn- code-of [r] (get-in r [:errors 0 :code]))

(deftest writing-changes
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        x ('changes (pull {:member {:changes {[nil {:change/parents [main] :change/description "Work"}] '?changes}}}))]
    (testing "create: a new change, answered whole"
      (is (fits? ::schema/change x))
      (is (= [main] (:change/parents x)))
      (is (= "Work" (:change/description x)))
      (is (not (:change/immutable? x))))
    (testing "update: describe, rebase"
      (let [y ('changes (pull {:member {:changes {[nil {:change/parents [main]}] '?changes}}}))
            r ('changes (pull {:member {:changes {[{:change/id (:change/id y)}
                                                   {:change/description "Moved" :change/parents [(:change/id x)]}] '?changes}}}))]
        (is (= "Moved" (:change/description r)))
        (is (= [(:change/id x)] (:change/parents r)))
        (is (= :change (:op/kind (first ('os (pull '{:reader {:operations ?os}})))))
            "describe and rebase are one operation")
        (testing "delete: abandon"
          (is (true? ('changes (pull {:member {:changes {[{:change/id (:change/id r)} nil] '?changes}}}))))
          (is (nil? ('c (pull {:reader {:changes {{:change/id (:change/id r)} '?c}}})))))))
    (testing "refusals are data"
      (is (= :invalid-mutation (code-of (pull {:member {:changes {[{:change/id main} {:change/description "No"}] '?changes}}})))
          "an immutable change")
      (is (= :schema-violation (code-of (pull {:member {:changes {[nil {:change/parents [main] :change/oops 1}] '?changes}}})))
          "the write schema is closed")
      (is (:errors (pull {:reader {:changes {[nil {:change/parents [main]}] '?changes}}})) "a reader writes nothing"))
    (testing "a request of several parts"
      (let [n #(count ('os (pull '{:reader {:operations ?os}})))
            before (n)
            r (pull {:member {:changes {[nil {:change/parents [main]}] {:change/id '?id}}
                              :branches {[{:branch/name "main"} {:branch/change (:change/id x)}] '?b}
                              :operations '?os}})]
        (is (= [:forbidden] (map :code (:errors r))) "says what failed")
        (is (= ('id r) (:op/change (first ('os r)))) "beside what did not, a read seeing the write")
        (is (= (inc before) (n)))
        (is (= :schema-violation (code-of (pull {:member {:changes {[nil {:change/parents [main]}] '?c} :oops '?o}}))))
        (is (= (inc before) (n)) "one not in the schema writes nothing")))))

(deftest writing-branches
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        x (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main]}] '?changes}}})))]
    (is (= {:branch/name "feature" :branch/change x :branch/protected? false
            :branch/commit (:change/commit ('c (pull {:member {:changes {{:change/id x} '?c}}})))}
           ('branches (pull {:member {:branches {[nil {:branch/name "feature" :branch/change x}] '?branches}}}))))
    (is (= :invalid-mutation (code-of (pull {:member {:branches {[nil {:branch/name "feature" :branch/change x}] '?branches}}})))
        "it exists")
    (is (= :forbidden (code-of (pull {:member {:branches {[{:branch/name "main"} {:branch/change x}] '?branches}}})))
        "a member cannot move a protected branch")
    (is (= x (:branch/change ('branches (pull {:admin {:branches {[{:branch/name "main"} {:branch/change x}] '?branches}}}))))
        "an admin can, forward")
    (is (= :invalid-mutation (code-of (pull {:admin {:branches {[{:branch/name "main"} {:branch/change main}] '?branches}}})))
        "never backwards")
    (is (true? ('branches (pull {:member {:branches {[{:branch/name "feature"} nil] '?branches}}}))))
    (is (= :not-found (code-of (pull {:member {:branches {[{:branch/name "feature"} {:branch/change x}] '?branches}}}))))))

(deftest writing-operations
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        x (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main] :change/description "X"}] '?changes}}})))
        y (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [x] :change/description "Y"}] '?changes}}})))
        heads-before (:op/branches (first ('os (pull '{:reader {:operations ?os}}))))]
    (testing "a member squashes"
      (let [op ('operations (pull {:member {:operations {[nil {:op/kind :squash :op/change y}] '?operations}}}))]
        (is (fits? ::schema/operation op))
        (is (= [:squash y] [(:op/kind op) (:op/change op)]))
        (is (nil? ('c (pull {:reader {:changes {{:change/id y} '?c}}}))))
        (is (= "X\n\nY" (:change/description ('c (pull {:reader {:changes {{:change/id x} '?c}}})))))))
    (testing "only an admin undoes"
      (is (= :invalid-pattern (code-of (pull {:member {:operations {[nil {:op/kind :undo}] '?operations}}}))))
      (let [op ('operations (pull {:admin {:operations {[nil {:op/kind :undo}] '?operations}}}))]
        (is (= :undo (:op/kind op)))
        (is (= heads-before (:op/branches op)) "back to before the squash")
        (is (some? ('c (pull {:reader {:changes {{:change/id y} '?c}}}))))
        (testing "and restores"
          (let [squash (some #(when (= :squash (:op/kind %)) %) ('os (pull '{:reader {:operations ?os}})))
                r ('operations (pull {:admin {:operations {[nil {:op/kind :restore :op/restores (:op/id squash)}] '?operations}}}))]
            (is (= [:restore (:op/id squash)] [(:op/kind r) (:op/restores r)]))
            (is (nil? ('c (pull {:reader {:changes {{:change/id y} '?c}}}))))))))
    (is (= :schema-violation (code-of (pull {:admin {:operations {[{:op/id "x"} nil] '?operations}}})))
        "operations are records")))

;; ---------------------------------------------------------------------------
;; Writing code

(defn- lst [& items] {:node/kind :list :node/items (vec items)})
(defn- vect [& items] {:node/kind :vector :node/items (vec items)})
(defn- sym [s] {:node/kind :symbol :symbol/name s})
(defn- ref-to [s] {:node/kind :ref :ref/name s})
(defn- ref-id [id] {:node/kind :ref :ref/var id})
(defn- new-name [s] {:node/kind :name :name/new s})

(defn- work-on
  "A repo with a mutable change on main: [repo pull change ids]."
  []
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        x (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main]}] '?changes}}})))
        var-of (fn [ns nm] ('v (pull {:reader {:vars {{:change/id x :var/ns ns :var/name nm} '?v}}})))]
    {:repo repo :pull pull :main main :x x :var-of var-of
     :text #('t (pull {:reader {:files/text {{:change/id x :file/path %} '?t}}}))}))

(deftest writing-vars-and-definitions
  (let [{:keys [repo pull x var-of text main]} (work-on)
        helper (var-of "a.util" "helper")]
    (testing "an exact rename"
      (is (= "assist" (:var/name ('vars (pull {:member {:vars {[{:change/id x :var/id (:var/id helper)}
                                                                   {:var/name "assist"}] '?vars}}})))))
      (is (str/includes? (text "src/a/core.clj") "(u/assist x)") "every reference follows")
      (let [{:change/keys [commit]} ('c (pull {:reader {:changes {{:change/id x} '?c}}}))
            main-commit (:change/commit ('c (pull {:reader {:changes {{:change/id main} '?c}}})))]
        (is (= {:var/name {:added 1 :removed 1}}
               (apply store/changes (:conn repo) (map #(history/snapshot-of repo %) [main-commit commit])))
            "one datom"))
      (is (str/includes? (text "src/a/util.clj") "(defn other [x] (assist x))")))
    (testing "a new definition, after another"
      (let [d ('definitions (pull {:member {:definitions {[nil {:change/id x
                                                               :definition/file "src/a/util.clj"
                                                               :definition/follows (:var/definition helper)
                                                               :definition/form (lst (ref-to "clojure.core/defn") (new-name "twice")
                                                                                     (vect (sym "x"))
                                                                                     (lst (ref-id (:var/id helper))
                                                                                          (lst (ref-id (:var/id helper)) (sym "x"))))}] '?definitions}}}))]
        (is (fits? ::schema/definition d))
        (is (= 1 (count (:definition/vars d))))
        (is (re-find #"(?s)defn assist.*\(defn twice \[x\] \(assist \(assist x\)\)\).*defn other" (text "src/a/util.clj")))
        (testing "a reference to another namespace brings its require, and takes it away"
          (let [w ('definitions (pull {:member {:definitions {[nil {:change/id x
                                                                   :definition/file "src/a/util.clj"
                                                                   :definition/form (lst (ref-to "clojure.core/defn") (new-name "joined")
                                                                                         (vect (sym "xs"))
                                                                                         (lst (ref-to "clojure.string/join") (sym "xs")))}] '?definitions}}}))]
            (is (str/includes? (text "src/a/util.clj") "(:require [clojure.string :as string])"))
            (is (str/includes? (text "src/a/util.clj") "(defn joined [xs] (string/join xs))"))
            (is (true? ('definitions (pull {:member {:definitions {[{:change/id x :definition/id (:definition/id w)} nil] '?definitions}}}))))
            (is (not (str/includes? (text "src/a/util.clj") "clojure.string")) "no reference needs it")))
        (testing "a symbol stays a symbol"
          (let [u ('definitions (pull {:member {:definitions {[{:change/id x :definition/id (:definition/id d)}
                                                               {:definition/form (lst (ref-to "clojure.core/defn") {:node/kind :name :name/var (first (:definition/vars d))}
                                                                                      (vect (sym "x")) (lst (sym "inc") (sym "x")))}] '?definitions}}}))]
            (is (= (sym "inc") (get-in u [:definition/form :node/items 3 :node/items 0])))))))
    (testing "refusals"
      (is (= :invalid-mutation (code-of (pull {:member {:definitions {[{:change/id x :definition/id (:var/definition helper)} nil] '?definitions}}})))
          "deleting a var still used")
      (is (= :invalid-mutation (code-of (pull {:member {:vars {[{:change/id main :var/id (:var/id helper)} {:var/name "z"}] '?vars}}})))
          "an immutable change")
      (is (= :invalid-mutation (code-of (pull {:member {:vars {[{:change/id x :var/id (:var/id helper)} {:var/name "other"}] '?vars}}})))
          "a name taken")
      (is (= :schema-violation (code-of (pull {:member {:vars {[{:change/id x :var/id (:var/id helper)} {:var/nom "z"}] '?vars}}})))
          "the write schema is closed"))))

(deftest writing-namespaces-files-and-assets
  (let [{:keys [pull x text]} (work-on)]
    (testing "a namespace and its file"
      (let [n ('namespaces (pull {:member {:namespaces {[nil {:change/id x :ns/name "a.fresh" :ns/file "src/a/fresh.clj"
                                                             :ns/doc {:node/kind :doc :node/segments nil :doc/segments [{:doc/text "New."}]}}] '?namespaces}}}))]
        (is (nil? n) "a node with an unknown attribute is refused by the schema"))
      (let [n ('namespaces (pull {:member {:namespaces {[nil {:change/id x :ns/name "a.fresh" :ns/file "src/a/fresh.clj"
                                                             :ns/doc {:node/kind :doc :doc/segments [{:doc/text "New."}]}}] '?namespaces}}}))]
        (is (fits? ::schema/namespace n))
        (is (= "(ns a.fresh \"New.\")\n" (text "src/a/fresh.clj")) "no empty :require")
        (pull {:member {:namespaces {[{:change/id x :ns/id (:ns/id n)} {:ns/name "a.fresher"}] '?namespaces}}})
        (is (str/starts-with? (text "src/a/fresh.clj") "(ns a.fresher"))
        (is (true? ('namespaces (pull {:member {:namespaces {[{:change/id x :ns/id (:ns/id n)} nil] '?namespaces}}}))))
        (is (nil? (text "src/a/fresh.clj")))))
    (testing "reordering a file"
      (let [f ('f (pull {:reader {:files {{:change/id x :file/path "src/a/util.clj"} '?f}}}))
            [ns-id helper other] (:file/order f)
            f2 ('files (pull {:member {:files {[{:change/id x :file/path "src/a/util.clj"}
                                                {:file/order [ns-id other helper]}] '?files}}}))]
        (is (= [ns-id other helper] (:file/order f2)))
        (is (re-find #"(?s)defn other.*defn helper" (text "src/a/util.clj")))))
    (testing "assets"
      (let [a ('assets (pull {:member {:assets {[nil {:change/id x :asset/path "NOTES" :asset/content (.getBytes "hi")}] '?assets}}}))]
        (is (fits? ::schema/asset a))
        (is (= "ho" (String. ^bytes (:asset/content ('assets (pull {:member {:assets {[{:change/id x :asset/path "NOTES"}
                                                                                     {:asset/content (.getBytes "ho")}] '?assets}}}))))))
        (is (true? ('assets (pull {:member {:assets {[{:change/id x :asset/path "NOTES"} nil] '?assets}}}))))))))

(deftest resolving-conflicts
  (let [{:keys [pull main var-of text x]} (work-on)
        helper (:var/id (var-of "a.util" "helper"))
        y (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main]}] '?changes}}})))
        body (fn [n] (lst (ref-to "clojure.core/defn") {:node/kind :name :name/var helper} (vect (sym "x"))
                          (lst (ref-to "clojure.core/+") (sym "x") {:node/kind :number :literal/text (str n)})))
        d (:var/definition (var-of "a.util" "helper"))]
    (pull {:member {:definitions {[{:change/id x :definition/id d} {:definition/form (body 1)}] '?definitions}}})
    (pull {:member {:definitions {[{:change/id y :definition/id d} {:definition/form (body 2)}] '?definitions}}})
    (let [m (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [x y]}] '?changes}}})))
          [c] ('cs (pull {:reader {:conflicts {{:change/id m} '?cs}}}))]
      (is (= :unit (:conflict/kind c)))
      (is (true? ('conflicts (pull {:member {:conflicts {[{:change/id m :conflict/id (:conflict/id c)}
                                                          {:conflict/take :theirs}] '?conflicts}}}))))
      (is (empty? ('cs (pull {:reader {:conflicts {{:change/id m} '?cs}}}))))
      (is (str/includes? ('t (pull {:reader {:files/text {{:change/id m :file/path "src/a/util.clj"} '?t}}}))
                         "(defn helper [x] (+ x 2))")))
    (is (some? text))))

;; ---------------------------------------------------------------------------
;; Over HTTP, and where data changed

(deftest changed-paths-come-from-the-log
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        seen (atom [])
        stop (api/watch (:reg repo) "t" #(swap! seen conj %) {:interval 50 :on-error (fn [_])})
        wait (fn [n] (loop [i 0] (when (and (< (count @seen) n) (< i 200)) (Thread/sleep 50) (recur (inc i)))))]
    (try
      (let [x (:change/id ('changes (pull {:member {:changes {[nil {:change/parents [main]}] '?changes}}})))]
        (wait 1)
        (pull {:member {:changes {[{:change/id x} {:change/description "Named"}] '?changes}}})
        (wait 2)
        (let [[made described] @seen]
          (is (= :new (get-in made [:op :kind])))
          (is (some #{[:projects :t :definitions {:change/id x}]} (:changes made)) "code of the new change")
          (is (some #{[:projects :t :changes]} (:changes described)))
          (is (some #{[:projects :t :files/text {:change/id x}]} (:changes described)) "a rewrite changes its commit"))
        (testing "so is a named branch moved"
          (history/set-branch! repo "elsewhere" "main")
          (wait 3)
          (is (= :branch (get-in (nth @seen 2) [:op :kind])))
          (is (= [[:projects :t :changes] [:projects :t :branches] [:projects :t :operations]] (take 3 (:changes (nth @seen 2)))))
          (is (some #{[:projects :t :definitions {:change/id main}]} (:changes (nth @seen 2)))
              "the code of the change a named branch moved to")))
      (finally (stop)))))

(deftest writing-code
  (let [{:keys [pull x text var-of]} (work-on)
        helper (var-of "a.util" "helper")
        read-code #(:definition/code ('d (pull {:reader {:definitions {{:change/id x :definition/id %} '?d}}})))]
    (testing "a definition reads as code"
      (is (= "(defn helper [x] (inc x))" (read-code (:var/definition helper))))
      (is (every? :definition/code ('ds (pull {:reader {:definitions {{:change/id x} '?ds}}}))) "listed too"))
    (testing "and is written so"
      (let [d ('definitions (pull {:member {:definitions {[{:change/id x :definition/id (:var/definition helper)}
                                                           {:definition/code "(defn helper\n  \"Helps.\"\n  [x]\n  (+ x 2))"}] '?definitions}}}))]
        (is (fits? ::schema/definition d))
        (is (= "(defn helper \"Helps.\" [x] (+ x 2))" (:definition/code d)))
        (is (str/includes? (text "src/a/util.clj") "(defn helper \"Helps.\" [x] (+ x 2))"))
        (testing "and its file's text, before and after"
          (let [[d & more] ('d (pull {:reader {:files/diffs {{:change/id x} '?d}}}))]
            (is (empty? more))
            (is (= "src/a/util.clj" (:file/path d)))
            (is (str/includes? (:text/old d) "(defn helper [x] (inc x))"))
            (is (str/includes? (:text/new d) "(+ x 2)"))))))
    (testing "a new one"
      (let [d ('definitions (pull {:member {:definitions {[nil {:change/id x :definition/file "src/a/core.clj"
                                                               :definition/code "(defn twice [x] (u/helper (u/helper x)))"}] '?definitions}}}))]
        (is (= ["twice"] (mapv #(:var/name ('v (pull {:reader {:vars {{:change/id x :var/id %} '?v}}}))) (:definition/vars d))))
        (is (str/includes? (text "src/a/core.clj") "(defn twice [x] (u/helper (u/helper x)))"))))
    (testing "a refusal says what to fix"
      (let [r (pull {:member {:definitions {[nil {:change/id x :definition/file "src/a/core.clj"
                                                  :definition/code "(defn bad [x] (u/nope x))"}] '?definitions}}})]
        (is (= :invalid-mutation (code-of r)))
        (is (= "No var a.util/nope" (get-in r [:errors 0 :reason])))))))

(deftest text-diffs-of-files
  (let [g (graph/build [{:path "src/a/util.clj" :text "(ns a.util)\n\n(defn helper [x] (inc x))\n"}
                        {:path "src/a/core.clj" :text "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
                        {:path "src/a/other.clj" :text "(ns a.other)\n\n(defn alone [] 1)\n"}])
        helper (some #(when (= "helper" (:name %)) (:id %)) (vals (:vars g)))
        paths #(mapv :file/path (api/text-diffs g %))]
    (testing "a rename reaches every file that prints the var, and no other"
      (let [d (api/text-diffs g (edit/rename-var g helper "assist"))]
        (is (= ["src/a/core.clj" "src/a/util.clj"] (mapv :file/path d)))
        (is (= :changed (:diff/status (first d))))
        (is (str/includes? (:text/new (first d)) "(u/assist x)"))
        (is (str/includes? (:text/old (first d)) "(u/helper x)"))))
    (testing "an edit, its own file"
      (let [run (some #(when (= "run" (:name %)) (:unit %)) (vals (:vars g)))]
        (is (= ["src/a/core.clj"] (paths (edit/put-unit g "definition" run {:definition/code "(defn run [x] (u/helper (inc x)))"}))))))
    (testing "files added and removed; other files by their bytes"
      (let [b (-> g
                  (edit/delete-file "src/a/other.clj")
                  (edit/create-asset "NOTES" {:asset/content (.getBytes "hi\n")})
                  (edit/create-asset "logo.png" {:asset/content (byte-array [0 1 2])}))]
        (is (= [{:file/path "NOTES" :diff/status :added :text/new "hi\n"}
                {:file/path "logo.png" :diff/status :added :file/binary? true}
                {:file/path "src/a/other.clj" :diff/status :removed :text/old "(ns a.other)\n\n(defn alone [] 1)\n"}]
               (api/text-diffs g b)))))
    (is (= [] (api/text-diffs g g)) "nothing changed")))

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
  (let [repo (setup {"deps.edn" "{:paths [\"src\" \"test\"]}\n" "test/a/util_test.clj" util-test})
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        run {:change/id main :test/run? true :test/wait-ms 120000}]
    (testing "the project's directory is where it was imported from"
      (is (= (.getCanonicalPath (io/file (:root repo)))
             (:project/directory ('p (pull '{:reader {:project {{:project/name "t"} ?p}}}))))))
    (testing "its test command is a server admin's to set"
      (is (= :forbidden (code-of (pull {:admin {:project {[{:project/name "t"} {:project/test-command run-command}] '?project}}}))))
      (registry/add-server-admin! (:reg repo) "ann")
      (is (= run-command (:project/test-command ('project (pull {:admin {:project {[{:project/name "t"} {:project/test-command run-command}] '?project}}}))))))
    (testing "no run is kept until one is asked for, and a reader may not start one"
      (is (nil? ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))))
      (is (= :forbidden (code-of (pull {:reader {:test-runs {run '?r}}})))))
    (testing "a member runs the change's tests"
      (let [r ('r (pull {:member {:test-runs {run '?r}}}))]
        (is (fits? ::schema/test-run r))
        (is (= :done (:test/state r)))
        (is (false? (:test/passed? r)))
        (is (= 1 (:test/exit r)))
        (is (= {:tests 2 :assertions 2 :failures 1 :errors 0} (:test/counts r)))
        (is (= [{:test/var "a.util-test/helper-fails" :test/kind :fail :test/file "util_test.clj" :test/line 7
                 :test/expected "(= 3 (helper 1))" :test/actual "(not (= 3 2))"}]
               (:test/failures r)))
        (testing "and the run is kept for the commit"
          (is (= (:test/started r) (:test/started ('r (pull {:reader {:test-runs {{:change/id main} '?r}}}))))))))))

(deftest evaluating
  (let [pull (puller (setup {"deps.edn" "{:paths [\"src\"] :deps {org.clojure/clojure {:mvn/version \"1.12.6\"}}}\n"
                             "src/a/far.clj" "(ns a.far)\n\n(defn far [x]\n  (throw (ex-info \"Far\" {:x x})))\n"}))
        main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}}) ['c :change/id])
        c (get-in (pull {:member {:changes {[nil {:change/parents [main]}] '?c}}}) ['c :change/id])
        ev (fn [role change q] (pull {role {:evals {(assoc q :change/id change) '?r}}}))
        run {:eval/ns "a.core" :eval/code "(run 1)"}
        r ('r (ev :member c run))]
    (is (fits? ::schema/evaluation r))
    (is (= ["2" c] ((juxt :eval/value :eval/change) r)))
    (is (= :forbidden (code-of (ev :reader c run))))
    (is (= :invalid-mutation (code-of (ev :member c {:eval/code "1"}))))
    (is (= :not-found (code-of (ev :member c (assoc run :eval/ns "no.such")))))
    (is (nil? ('r (ev :member "ffff" run))))
    (is (:eval/refused ('r (ev :member c (assoc run :eval/code "(def x 1)")))))
    (let [r ('r (ev :member c {:eval/ns "a.far" :eval/code "(far 1)"}))]
      (is (fits? ::schema/evaluation r))
      (is (= ["Far" "{:x 1}" ["a.far/far"]] ((juxt :eval/message :eval/data (comp (partial map :eval/name) :eval/at)) (:eval/thrown r)))))
    (testing "what is written is what runs, and what does not load is told"
      (let [d (get-in (pull {:member {:vars {{:change/id c :var/ns "a.util" :var/name "helper"} '?v}}}) ['v :var/definition])
            write (fn [text] (pull {:member {:definitions {[{:change/id c :definition/id d} {:definition/code text}] '?d}}}))]
        (write "(defn helper [x] (* 7 x))")
        (is (= "7" (:eval/value ('r (ev :member c run)))))
        (is (= "2" (:eval/value ('r (ev :member main run)))) "each change its own")
        (write "(defn helper [x] (if x 1 2 3))")
        (let [r ('r (ev :member c {}))]
          (is (fits? ::schema/evaluation r))
          (is (= [["a.util/helper" d]] (map (juxt :eval/name :eval/unit) (:eval/failed r)))))))))

(deftest moving-a-definition
  (let [repo (setup {"src/a/text.clj" "(ns a.text)\n"})
        pull (puller repo)
        main (get-in (pull '{:member {:changes {{:branch/name "main"} ?c}}}) ['c :change/id])
        c (get-in (pull {:member {:changes {[nil {:change/parents [main]}] '?c}}}) ['c :change/id])
        d (get-in (pull {:member {:vars {{:change/id c :var/ns "a.util" :var/name "helper"} '?v}}}) ['v :var/definition])
        move (fn [role file] (pull {role {:definitions {[{:change/id c :definition/id d} {:definition/file file}] '?d}}}))
        text (fn [path] ('t (pull {:reader {:files/text {{:change/id c :file/path path} '?t}}})))]
    (is (seq (:errors (move :reader "src/a/text.clj"))) "not by a reader")
    (is (= :invalid-mutation (-> (move :member "deps.edn") :errors first :code)))
    (is (= ["src/a/text.clj" d] ((juxt :definition/file :definition/id) ('d (move :member "src/a/text.clj")))))
    (is (= "(ns a.text)\n\n(defn helper [x] (inc x))\n" (text "src/a/text.clj")))
    (is (= "(ns a.core\n  (:require [a.text :as text]))\n\n(defn run [x] (text/helper x))\n" (text "src/a/core.clj")))
    (is (= "(ns a.util\n  (:require [a.text :as text]))\n\n(defn other [x] (text/helper x))\n" (text "src/a/util.clj")))))
