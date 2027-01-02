(ns robertluo.clodolt.api-test
  "That the API is connected: reads, writes, roles, what a server is given, and
  changed paths, on databases made anew, clodolt_api_test and
  clodolt_api_test_registry: one project, t, where ann is admin, max a member and
  rita a reader. What it answers is tested in `api.reads-test`."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [sg.flybot.lasagna.pattern.schema :as pattern-schema]))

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
(defn- code-of [r] (get-in r [:errors 0 :code]))

(defn- reading [repo]
  ;; what each collection answers is tested in `api.reads-test`
  (let [pull (puller repo)
        ask (fn [k q] ('x (pull {:reader {k {q '?x}}})))
        main (:change/id (ask :changes {:branch/name "main"}))]
    (testing "every collection is read from a database"
      (is (= [main] (map :change/id (take 1 ('x (pull '{:reader {:changes ?x}}))))))
      (is (= [:transact :init] (map :op/kind ('x (pull '{:reader {:operations ?x}})))))
      (is (= ["main"] (map :branch/name ('x (pull '{:reader {:branches ?x}})))))
      (is (every? some? (for [k [:namespaces :vars :definitions :methods :extensions :files :assets :decisions :platforms :conflicts :assets/index
                                 :diffs :files/diffs :affected :dead-names :untested :unused :stale-uses :violations]]
                          (ask k {:change/id main}))))
      (is (= [main] (map :change/id (ask :changes/found {:branch/name "main" :change/matching (subs main 0 8)}))))
      (is (= 4 (count (ask :files/diffs {:change/id main}))))
      (is (= [main] (map :history/change (ask :history {:change/id main :asset/path "README.md"}))))
      (is (= (:change/commit (ask :changes {:change/id main})) (:commit/id (ask :commits {:commit/id (:change/commit (ask :changes {:change/id main}))})))))
    (testing "a pattern takes just what it names"
      (is (= "helper" ('n (pull {:reader {:vars {{:change/id main :var/ns "a.util" :var/name "helper"} {:var/name '?n}}}})))))))

(defn- writes-are-connected [repo]
  ;; what each does is tested in `writes-test` and `api.edits-test`
  (let [pull (puller repo)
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

(defn- changed-paths-come-from-the-log [repo]
  (let [pull (puller repo)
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
          (is (= [[:projects :t :changes] [:projects :t :changes/found] [:projects :t :branches]
                  [:projects :t :remotes] [:projects :t :operations] [:projects :t :totals]]
                 (take 6 (:changes (nth @seen 2)))))
          (is (some #{[:projects :t :definitions {:change/id main}]}
                    (:changes (nth @seen 2)))
              "the code of the change a named branch moved to"))
        (testing "and what no operation records"
          (ops/set-setting! (:conn repo) :trusted? false)
          (wait 4)
          (ops/set-setting! (:conn repo) :trusted? nil)
          (is (= {:changes [[:projects :t :project] [:projects :t :remotes]]} (nth @seen 3 nil)))))
      (finally (stop)))))

(defn- collections-a-server-is-given [repo]
  (let [reads (fn [db {:keys [n]}]
                (when (= 0 n) (throw (ex-info "No zero" {:type :not-found})))
                {:n (count (:files (clodolt/graph db "main"))) :role (clodolt/role db)})
        reg (assoc (:reg repo) :collections {:counts {:schema [:map-of [:map {:closed true} [:n :int]] [:map {:closed true} [:n :int] [:role :keyword]]]
                                                      :read reads}})
        pull (fn [reg user q] (api/pull reg (who user) {:projects {:t {:counts {q '?r}}}}))]
    (is (= '{r {:n 3 :role :reader}} (pull reg "rita" {:n 1})) "asked as the caller's role")
    (is (= :not-found (code-of (pull reg "max" {:n 0}))) "a refusal is an error of its type")
    (is (:errors (pull reg "max" {:m 1})) "by its schema")
    (is (:errors (pull (:reg repo) "max" {:n 1})) "and only there")
    (testing "a project of it has them, no server asked"
      (let [server (clodolt/connect {:registry {:reg (:reg repo)} :user (who "ann") :collections (:collections reg)})
            db (fn [user to] (clodolt/db (clodolt/connect (merge {:project "t" :user (who user)} to))))
            counted (fn [db q] (clodolt/pull db {:counts {q '?r}}))]
        (is (= '{r {:n 3 :role :reader}} (counted (db "rita" {:registry server}) {:n 1})))
        (is (= '{r {:n 3 :role :member}} (counted (db "max" {:registry {:reg (:reg repo)} :collections (:collections reg)}) {:n 1})) "or is given them itself")
        (is (= :not-found (code-of (counted (db "max" {:registry server}) {:n 0}))))
        (is (:errors (counted (db "max" {:registry server}) {:m 1})))
        (is (= #{'r 'bs} (set (keys (clodolt/pull (db "max" {:registry server}) '{:counts {{:n 1} ?r} :branches ?bs})))) "beside its own")
        (is (:errors (counted (db "max" {:registry {:reg (:reg repo)}}) {:n 1})) "one of a server without them has none")))))

(defn- roles-are-schemas [repo]
  (let [{:keys [reg]} repo
        pull (fn [user p] (api/pull reg (who user) p))
        code (fn [r] (get-in r [:errors 0 :code]))
        tree (fn [user] (-> (pattern-schema/form (:schema ((api/api-fn reg) {:user (who user)}))) (nth 2) (nth 1) (nth 2) (nth 1)))]
    (testing "a role is the tree it holds"
      (is (seq ('cs (pull "rita" '{:projects {:t {:changes ?cs}}}))))
      (is (= :schema-violation (code (pull "rita" '{:projects {:t {:grants ?gs}}}))) "only an admin's holds grants")
      (is (= [{:grant/user "ann" :grant/role :admin} {:grant/user "max" :grant/role :member}
              {:grant/user "rita" :grant/role :reader}]
             ('gs (pull "ann" '{:projects {:t {:grants ?gs}}}))))
      (is (= :schema-violation (code (pull "ann" '{:projects {:t {:changez ?cs}}}))) "the schema says what there is"))
    (testing "and what its collections take"
      (let [takes (fn [user k] (some (fn [[ck s]]
                                       (when (= k ck) (set (map first (rest (second (if (= :or (first s)) (last s) s)))))))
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

(deftest an-api-over-a-registry
  ;; one project, made once: each part goes on with what is left
  (let [repo (setup)]
    (reading repo)
    (collections-a-server-is-given repo)
    (changed-paths-come-from-the-log repo)
    (writes-are-connected repo)
    (roles-are-schemas repo)))

(deftest a-project-that-cannot-be-read
  (let [{:keys [reg]} (setup)
        gone (str dbname "_gone"), torn (str dbname "_torn")
        as (fn [user pattern] (api/pull reg (who user) pattern))
        projects (fn [names] {:projects (into {} (for [n names] [(keyword n) {:project {{:project/name n} (symbol (str "?" n))}}]))})]
    (registry/add-server-admin! reg "ann" "root")
    (run! #(registry/create! reg {:name % :database (str dbname "_" %) :admin "ann"} "root") ["gone" "torn"])
    (run! db/drop! [gone torn])
    ;; said to be there, and nothing of it is
    (let [f (io/file (db/data-dir) torn "clodolt.edn")] (io/make-parents f) (spit f (pr-str {:id (random-uuid)})))
    (try
      (testing "the others are as they were"
        (is (= "main" (:branch/name ('b (as "ann" '{:projects {:t {:branches {{:branch/name "main"} ?b}}}}))))))
      (testing "it is listed, and says why"
        (let [found (as "ann" (projects ["t" "gone" "torn"]))]
          (is (= [nil true true] (map (comp #(some-> % string?) :project/unreadable found) '[t gone torn])))
          (is (= [true false false] (map (comp :project/trusted? found) '[t gone torn])))
          (is (every? #(fits? :robertluo.clodolt.api.schema/project %) (vals found))))
        (is (= #{"gone" "torn"} (set (map :project/name (filter :project/unreadable ('ps (as "ann" '{:registry ?ps}))))))))
      (testing "what is asked of it is an error, and so is a write"
        (is (= :unreadable (code-of (as "ann" '{:projects {:gone {:changes {{:change/id "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk"} ?c}}}}))))
        (is (:errors (as "ann" '{:projects {:gone {:changes ?cs}}})))
        (is (= :unreadable (code-of (as "ann" '{:projects {:gone {:changes {[nil {:change/parents ["main"]}] ?c}}}})))))
      (testing "it can be deleted"
        (is (true? ('x (as "ann" '{:projects {:gone {:project {[{:project/name "gone"} nil] ?x}}}})))))
      (finally (run! #(io/delete-file % true) (reverse (file-seq (io/file (db/data-dir) torn))))))))
