(ns robertluo.clodolt.api-test
  "The API: shapes, reads, writes, serving and changed paths. The shape
  tests are pure; the others make anew databases clodolt_api_test and clodolt_api_test_registry: one
  project, t, where ann is admin, max a member and rita a reader."
  (:require [clojure.string :as str]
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
            [sg.flybot.lasagna.collection :as coll]))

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
            d (some #(when (= (:var/definition r) (:definition/id %)) %)
                    (:definitions es))]
        (is (< 1 (count (:definition/vars d)))
            "a defrecord defines its constructors too"))))
  (testing "what others write" (is (empty? (invalid @corpus/graph)))))

;; ---------------------------------------------------------------------------
;; Pulling

(def ^:private dbname "clodolt_api_test")
(def ^:private regname "clodolt_api_test_registry")

(defn- setup
  "Project t, imported from a directory of these files and `extra` ones."
  ([] (setup {}))
  ([extra]
   (let
     [repo
        (files/stored
          dbname
          (merge
            {"conf.edn" "{:paths [\"src\"]}\n"
             "README.md" "# a\n"
             "src/a/util.clj"
               "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
             "src/a/core.clj"
               "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
            extra))
      _ (db/drop! regname)
      reg (registry/open {:db regname})]
     (registry/create! reg {:name "t" :database dbname :admin "ann"} "root")
     (registry/grant! reg "t" "max" :member "ann")
     (registry/grant! reg "t" "rita" :reader "ann")
     (assoc repo :reg reg))))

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

;; ---------------------------------------------------------------------------
;; Writing history

(defn- code-of [r] (get-in r [:errors 0 :code]))

(deftest writes-are-connected
  ;; what each does is tested in `writes-test` and `api.edits-test`
  (let [repo (setup)
        pull (puller repo)
        written (fn [role k q v] (let [r (pull {role {k {[q v] '?w}}})] (get r 'w (code-of r))))
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        {x :change/id :as change} (written :member :changes nil {:change/parents [main] :change/description "Work"})
        helper ('v (pull {:reader {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}}}))]
    (testing "each answers what is there now"
      (is (fits? ::schema/change change))
      (is (= {:author/name "max" :author/email "max@example.com"} (:change/author change)) "on behalf of the caller")
      (is (= "Named" (:change/description (written :admin :changes {:change/id x} {:change/description "Named"}))))
      (is (= x (:branch/change (written :member :branches nil {:branch/name "b" :branch/change x}))))
      (is (= "assist" (:var/name (written :member :vars {:change/id x :var/id (:var/id helper)} {:var/name "assist"}))))
      (is (fits? ::schema/definition (written :member :definitions nil {:change/id x :definition/file "src/a/util.clj" :definition/code "(defn more [x] (assist x))"})))
      (is (fits? ::schema/asset (written :member :assets nil {:change/id x :asset/path "NOTES" :asset/content (.getBytes "hi")})))
      (is (true? (written :member :branches {:branch/name "b"} nil)))
      (is (= [:undo "ann"] ((juxt :op/kind :op/user) (written :admin :operations nil {:op/kind :undo})))))
    (testing "a refusal is an error of its type"
      (is (= :forbidden (written :member :branches {:branch/name "main"} {:branch/change x})))
      (is (= :invalid-mutation (written :member :changes {:change/id main} {:change/description "No"})))
      (is (= :schema-violation (written :member :changes nil {:change/parents [main] :change/oops 1}))))
    (testing "in a request of several parts, a read sees the write"
      (let [r (pull {:member {:changes {[nil {:change/parents [main]}] {:change/id '?id}} :operations '?os}})]
        (is (= ('id r) (:op/change (first ('os r)))))))))

;; ---------------------------------------------------------------------------
;; Over HTTP, and where data changed

(deftest changed-paths-come-from-the-log
  (let [repo (setup)
        pull (puller repo)
        main (:change/id ('c (pull '{:reader {:changes {{:branch/name "main"} ?c}}})))
        seen (atom [])
        stop (api/watch (:reg repo)
                        "t"
                        #(swap! seen conj %)
                        {:interval 50 :on-error (fn [_])})
        wait (fn [n]
               (loop [i 0]
                 (when (and (< (count @seen) n) (< i 200))
                   (Thread/sleep 50)
                   (recur (inc i)))))]
    (try
      (let [x (:change/id ('changes
                           (pull {:member {:changes {[nil
                                                      {:change/parents [main]}]
                                                       '?changes}}})))]
        (wait 1)
        (pull {:member {:changes {[{:change/id x} {:change/description "Named"}]
                                    '?changes}}})
        (wait 2)
        (let [[made described] @seen]
          (is (= :new (get-in made [:op :kind])))
          (is (some #{[:projects :t :definitions {:change/id x}]}
                    (:changes made))
              "code of the new change")
          (is (some #{[:projects :t :changes]} (:changes described)))
          (is (some #{[:projects :t :files/text {:change/id x}]}
                    (:changes described))
              "a rewrite changes its commit"))
        (testing "so is a named branch moved"
          (history/set-branch! repo "elsewhere" "main")
          (wait 3)
          (is (= :branch (get-in (nth @seen 2) [:op :kind])))
          (is (= [[:projects :t :changes] [:projects :t :branches]
                  [:projects :t :operations]]
                 (take 3 (:changes (nth @seen 2)))))
          (is (some #{[:projects :t :definitions {:change/id main}]}
                    (:changes (nth @seen 2)))
              "the code of the change a named branch moved to")))
      (finally (stop)))))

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

(deftest collections-a-server-is-given
  (let [repo (setup)
        reads (fn [db {:keys [n]}]
                (when (= 0 n) (throw (ex-info "No zero" {:type :not-found})))
                {:n (count (:files (clodolt/graph db "main"))) :role (clodolt/role db)})
        reg (assoc (:reg repo) :collections {:counts {:schema [:map-of [:map {:closed true} [:n :int]] [:map {:closed true} [:n :int] [:role :keyword]]]
                                                      :read reads}})
        pull (fn [reg user q] (api/pull reg (who user) {:projects {:t {:counts {q '?r}}}}))]
    (is (= '{r {:n 3 :role :reader}} (pull reg "rita" {:n 1})) "asked as the caller's role")
    (is (= :not-found (code-of (pull reg "max" {:n 0}))) "a refusal is an error of its type")
    (is (:errors (pull reg "max" {:m 1})) "by its schema")
    (is (:errors (pull (:reg repo) "max" {:n 1})) "and only there")
    (is (some #{[:projects :t :counts {:change/id "x"}]}
              (api/changed-paths "t" {:changes [["clodolt/change/x" nil "c"]]} (constantly nil) [:counts])))))

