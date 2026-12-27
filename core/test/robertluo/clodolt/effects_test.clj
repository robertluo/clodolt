(ns robertluo.clodolt.effects-test
  "Values and effects: `db`, `with`, `transact`. Makes anew databases
  clodolt_effects_test and clodolt_effects_test_registry: project t, ann its
  admin, max a member, rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.api :as api])
  (:import (clojure.lang ExceptionInfo)))

(def ^:private dbname "clodolt_effects_test")
(def ^:private regname (str dbname "_registry"))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- setup
  "A connection to a fresh project."
  []
  (files/stored
    dbname
    {"conf.edn" "{:paths [\"src\"]}\n"
     "NOTES" "notes\n"
     "src/a/util.clj"
       "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
     "src/a/core.clj"
       "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"})
  (clodolt/connect {:database dbname :user (who "ann")}))

(defn- files
  "What is on disk of the database: {path [size time]}."
  []
  (into {} (for [^java.io.File f (file-seq (io/file (db/data-dir) dbname)) :when (.isFile f)]
             [(str f) [(.length f) (.lastModified f)]])))

(defn- text [db change path] ('t (clodolt/pull db {:files/text {{:change/id change :file/path path} '?t}})))
(defn- change-of [db branch] ('c (clodolt/pull db {:changes {{:branch/name branch} '?c}})))
(defn- main [db] (:change/id (change-of db "main")))
(defn- var-id [db nm] (:var/id ('v (clodolt/pull db {:vars {{:change/id (main db) :var/ns "a.util" :var/name nm} '?v}}))))
(defn- ops [db] ('os (clodolt/pull db '{:operations ?os})))
(defn- refusal [f] (try (f) nil (catch ExceptionInfo e (assoc (ex-data e) :message (ex-message e)))))

(defn- rename-on-main
  "The effects renaming helper to `nm` in a change that main moves to."
  [db nm]
  [[:changes nil {:change/id :fix :change/parents ["main"] :change/description "Rename helper"}]
   [:vars {:change/id :fix :var/id (var-id db "helper")} {:var/name nm}]
   [:branches {:branch/name "main"} {:branch/change :fix}]])

(deftest trying-effects
  (let [conn (setup)
        db (clodolt/db conn)
        was (main db)
        on-disk (files)
        {:keys [db-before db-after tempids operation]} (clodolt/with db (rename-on-main db "assist"))]
    (testing "the value after holds what they did"
      (is (= (:fix tempids) (main db-after)))
      (is (= "Rename helper" (:change/description (change-of db-after "main"))))
      (is (= {:author/name "ann" :author/email "ann@example.com"} (:change/author (change-of db-after "main"))))
      (is (str/includes? (text db-after (:fix tempids) "src/a/core.clj") "(u/assist x)")))
    (testing "as one operation"
      (is (= operation (first (ops db-after))))
      (is (= [:transact "ann" (:fix tempids)] ((juxt :op/kind :op/user :op/change) operation)))
      (is (= (count (ops db-after)) (inc (count (ops db))))))
    (testing "its code is queried like any other"
      (is (= #{["helper" "assist"]}
             (d/q '[:find ?was ?is :in $a $b
                    :where [$a ?v :var/name ?was] [$b ?v :var/name ?is] [(not= ?was ?is)]]
                  (clodolt/code db "main") (clodolt/code db-after "main")))))
    (testing "more is tried on it"
      (let [again (:db-after (clodolt/with db-after (rename-on-main db "aid")))]
        (is (str/includes? (text again (main again) "src/a/util.clj") "(defn aid"))
        (is (str/includes? (text db-after (main db-after) "src/a/util.clj") "(defn assist"))
        (is (= (+ 2 (count (ops db))) (count (ops again))))))
    (testing "nothing is written, and no value changed"
      (is (= on-disk (files)))
      (is (= was (main db) (main db-before) (main (clodolt/db conn))))
      (is (str/includes? (text db was "src/a/util.clj") "(defn helper")))))

(deftest a-value-stays
  (let [conn (setup)
        db (clodolt/db conn)
        was (main db)
        n (count (ops db))]
    (clodolt/transact conn (rename-on-main db "assist"))
    (is (= was (main db)))
    (is (= n (count (ops db))))
    (is (not= was (main (clodolt/db conn))))
    (testing "and takes no commands"
      (is (= :forbidden (:type (refusal #(history/describe! db was "x")))))
      (is (= :forbidden (:type (refusal #(clodolt/transact db (rename-on-main db "x")))))))
    (is (:errors (clodolt/pull db {:branches {[nil {:branch/name "b" :branch/change was}] '?branches}})) "a pull writes nothing")))

(deftest doing-effects
  (let [conn (setup)
        db (clodolt/db conn)
        was (main db)
        {:keys [db-before db-after tempids operation]}
        (clodolt/transact conn {:tx-data (into (rename-on-main db "assist")
                                               [[:changes nil {:change/id :next :change/parents [:fix]}]
                                                [:definitions nil {:change/id :next :definition/file "src/a/util.clj"
                                                                   :definition/code "(defn more [x] (assist x))"}]
                                                [:assets {:change/id :next :asset/path "NOTES"} {:asset/content (.getBytes "more\n")}]
                                                [:branches nil {:branch/name "next" :branch/change :next}]])
                                :tx-meta {:description "Helpers"}})
        now (clodolt/db conn)]
    (is (= was (main db-before)))
    (is (= (:fix tempids) (main db-after) (main now)))
    (is (= [:transact "Helpers"] ((juxt :op/kind :op/description) operation)))
    (is (= operation (first (ops db-after)) (first (ops now))))
    (is (= (inc (count (ops db))) (count (ops now))) "one operation")
    (testing "what is stored is what was held"
      (reset! @#'store/cache {})
      (is (str/includes? (text now (:next tempids) "src/a/util.clj") "(defn more [x] (assist x))"))
      (is (str/includes? (text now (:fix tempids) "src/a/core.clj") "(u/assist x)"))
      (is (= "more\n" (String. ^bytes (:asset/content ('a (clodolt/pull now {:assets {{:change/id (:next tempids) :asset/path "NOTES"} '?a}}))))))
      (is (= #{["helper" "assist"]}
             (d/q '[:find ?was ?is :in $a $b
                    :where [$a ?v :var/name ?was] [$b ?v :var/name ?is] [(not= ?was ?is)]]
                  (clodolt/code db "main") (clodolt/code now "main")))))
    (testing "undone as one"
      (clodolt/transact conn [[:operations nil {:op/kind :undo}]])
      (is (= was (main (clodolt/db conn))))
      (is (nil? (change-of (clodolt/db conn) "next")))
      (is (= [:undo (:op/id operation)] ((juxt :op/kind :op/undoes) (first (ops (clodolt/db conn)))))))
    (testing "effects changing nothing are no operation"
      (let [n (count (ops (clodolt/db conn)))]
        (is (nil? (:operation (clodolt/transact conn [[:branches {:branch/name "main"} {:branch/change "main"}]]))))
        (is (nil? (:operation (clodolt/transact conn []))))
        (is (= n (count (ops (clodolt/db conn)))))))))

(deftest a-held-snapshot-is-what-is-read-back
  (let [conn (setup)
        db (clodolt/db conn)
        effects (into (pop (rename-on-main db "assist"))
                      [[:namespaces nil {:change/id :fix :ns/name "a.fresh" :ns/file "src/a/fresh.clj"}]
                       [:definitions nil {:change/id :fix :definition/file "src/a/fresh.clj"
                                          :definition/code "(defn fresh\n  \"See [[a.util/assist]].\"\n  [x]\n  (a.util/assist (str x)))"}]
                       [:assets nil {:change/id :fix :asset/path "bin" :asset/content (byte-array [0 1 2])}]])
        {:keys [db-after tempids]} (clodolt/with db effects)
        plain (fn [g] (update g :assets update-vals #(update % :content vec)))
        held (clodolt/graph db-after (:fix tempids))
        snapshot (history/snapshot-of db-after (:commit (first (filter #(= (:fix tempids) (:change %)) (clodolt/log db-after)))))]
    ;; the Datahike value has the bytes' hash only: compare the rest, then all once stored
    (is (= (dissoc held :assets)
           (dissoc (:graph (with-redefs-fn {#'store/read-blob (constantly nil)}
                             #(#'store/load-snapshot (:store @(:conn db)) (store/snapshot-db (:conn db-after) snapshot))))
                   :assets)))
    (let [{:keys [db-after tempids]} (clodolt/transact conn effects)
          change (:fix tempids)
          names (fn [g] [(set (map :name (vals (:vars g)))) (:assets (plain g)) (set (map :path (vals (:files g))))])]
      (reset! @#'store/cache {})
      (is (= (names held) (names (clodolt/graph db-after change)))))))

(deftest refusals
  (let [conn (setup)
        db (clodolt/db conn)
        was (main db)
        commit (:change/commit (change-of db "main"))
        on-disk (files)
        refused (fn [& effects] (dissoc (refusal #(clodolt/transact conn (vec effects))) :effect))
        create [:changes nil {:change/id :x :change/parents ["main"]}]]
    (testing "one refused, none done; it says which"
      (let [bad [:branches nil {:branch/name "b" :branch/change "nope"}]
            r (refusal #(clodolt/transact conn [create bad]))]
        (is (= [1 bad] ((juxt :index :effect) r)))
        (is (str/includes? (:message r) "nope"))))
    (testing "not effects"
      (is (= :invalid-mutation (:type (refused [:changes nil nil]))))
      (is (= :invalid-mutation (:type (refused [:changes nil {:change/parents ["main"] :change/colour 1}]))))
      (is (= :forbidden (:type (refused [:colours nil {:x 1}]))))
      (is (= :invalid-mutation (:type (refusal #(clodolt/transact conn (constantly nil)))))))
    (testing "temporary ids"
      (is (re-find #"creates :y" (:message (refused create [:branches nil {:branch/name "b" :branch/change :y}]))))
      (is (re-find #"Two effects" (:message (refused create create)))))
    (testing "undo stands alone"
      (is (re-find #"of their own" (:message (refused create [:operations nil {:op/kind :undo}])))))
    (is (= on-disk (files)) "nothing was written")
    (testing "computed from what is not there any more"
      (let [at [:branches {:branch/name "main" :branch/commit commit} {:branch/change :fix}]
            effects (conj (pop (rename-on-main db "assist")) at)
            x (get-in (clodolt/transact conn [create]) [:tempids :x])
            x-commit (:change/commit ('c (clodolt/pull (clodolt/db conn) {:changes {{:change/id x} '?c}})))
            describe [:changes {:change/id x :change/commit x-commit} {:change/description "once"}]]
        (is (:operation (clodolt/transact conn [describe [:vars {:change/id x :change/commit x-commit :var/id (var-id db "other")} {:var/name "o"}]]))
            "it is about before the transaction, not between its effects")
        (is (= :conflict (:type (refused describe))))
        (is (:operation (clodolt/transact conn effects)))
        (is (= :conflict (:type (refused [:branches {:branch/name "main" :branch/commit commit} {:branch/change was}]))))))))

(deftest how-a-project-is-kept
  (let [conn (setup)
        db (clodolt/db conn)
        settings #(ops/settings (:conn %))
        command [:project {:project/name dbname} {:project/test-command ["true"]}]
        {:keys [db-after operation]} (clodolt/with db [command])]
    (is (= ["true"] (:test-command (settings db-after))))
    (is (nil? operation) "it is outside the history")
    (is (nil? (:test-command (settings (clodolt/db conn)))) "tried, not done")
    (testing "with others, all or none"
      (is (refusal #(clodolt/transact conn [command [:branches nil {:branch/name "b" :branch/change "nope"}]])))
      (is (nil? (:test-command (settings (clodolt/db conn)))))
      (clodolt/transact conn [command [:branches nil {:branch/name "b" :branch/change "main"}]])
      (is (= ["true"] (:test-command (settings (clodolt/db conn)))))
      (is (= (main db) (:change/id (change-of (clodolt/db conn) "b")))))
    (clodolt/transact conn [[:project {:project/name dbname} {:project/test-command nil}]])
    (is (nil? (:test-command (settings (clodolt/db conn)))))
    (is (= :forbidden (:type (refusal #(clodolt/transact conn [[:project {:project/name dbname} {:project/description "x"}]])))))))

(deftest by-the-registry
  (setup)
  (db/drop! regname)
  (let [reg (doto (registry/open {:db regname})
              (registry/create! {:name "t" :database dbname :admin "ann"} "root")
              (registry/grant! "t" "max" :member "ann")
              (registry/grant! "t" "rita" :reader "ann"))
        as #(clodolt/connect {:project "t" :registry regname :user (who %)})
        create [[:changes nil {:change/parents ["main"]}]]
        to-main [[:changes nil {:change/id :x :change/parents ["main"]}] [:branches {:branch/name "main"} {:branch/change :x}]]]
    (is (= "a.util" (:ns/name ('n (clodolt/pull (clodolt/db (as "rita")) {:namespaces {{:change/id (main (clodolt/db (as "rita"))) :ns/name "a.util"} '?n}})))))
    (is (= :forbidden (:type (refusal #(clodolt/transact (as "rita") create)))) "a reader does nothing")
    (is (= :forbidden (:type (refusal #(clodolt/with (clodolt/db (as "rita")) create)))) "nor tries it")
    (is (= "max" (:op/user (:operation (clodolt/transact (as "max") create)))))
    (is (= :forbidden (:type (refusal #(clodolt/transact (as "max") to-main)))) "main is an admin's to move")
    (is (:operation (clodolt/transact (as "ann") to-main)))
    (is (= :not-found (:type (refusal #(as "zed")))))
    (is (= :forbidden (:type (refusal #(clodolt/transact (as "ann") [[:project {:project/name "t"} {:project/test-command ["true"]}]]))))
        "commands on the server's machine are a server admin's to set")
    (testing "the role held now counts, not that of when it connected"
      (let [conn (as "max")]
        (registry/revoke! reg "t" "max" "ann")
        (is (= :forbidden (:type (refusal #(clodolt/transact conn create)))))))))

(deftest effects-on-one-change
  (let [conn (setup)
        db (clodolt/db conn)
        x (get-in (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"]}]]) [:tempids :x])
        id (random-uuid)
        code (fn [id text] [:definitions nil {:definition/id id :change/id x :definition/file "src/a/util.clj" :definition/code text}])
        rename (fn [from to] [:vars {:change/id x :var/id (var-id db from)} {:var/name to}])]
    (testing "that follow each other are one amend, each seeing those before it"
      (let [{:keys [operation db-after tempids]}
            (clodolt/transact conn [(rename "helper" "assist")
                                    (code id "(defn given [x] (a.util/assist x))")
                                    (code :d "(defn more [x] (a.util/given x))")
                                    [:definitions {:change/id x :definition/id :d} {:definition/code "(defn more [x] (a.util/given (a.util/given x)))"}]])]
        (is (= [:amend x] ((juxt :op/kind :op/change) operation)))
        (is (str/starts-with? (:op/description operation) "4 writes (Write var, Create definition, Write definition)"))
        (is (str/includes? (text db-after x "src/a/util.clj") "(defn more [x] (a.util/given (a.util/given x)))"))
        (is (str/starts-with? (text db-after x "src/a/util.clj") "(ns a.util)\n") "a namespace does not require itself")
        (is (= id (:definition/id ('d (clodolt/pull db-after {:definitions {{:change/id x :definition/id id} '?d}})))) "a UUID is the id it gets")
        (is (uuid? (:d tempids)))))
    (testing "a refusal says which"
      (let [r (refusal #(clodolt/transact conn [(rename "helper" "a") (rename "helper" "b") [:definitions {:change/id x :definition/id (random-uuid)} nil]]))]
        (is (= [:not-found 2] ((juxt :type :index) r))))
      (let [r (refusal #(clodolt/transact conn [(rename "helper" "a") (code :e "(defn e [])") (assoc-in (rename "helper" "b") [2 :var/id] id)]))]
        (is (= [:invalid-mutation 2] ((juxt :type :index) r)) "what is not written"))
      (is (= :not-found (:type (refusal #(clodolt/transact conn [[:vars {:change/id "zzz" :var/id id} {:var/name "b"}]])))))
      (is (str/includes? (text (clodolt/db conn) x "src/a/util.clj") "(defn assist")))))

(deftest a-server-and-what-it-keeps
  (let [_ (setup)
        reg-db (str dbname "_registry")
        _ (db/drop! reg-db)
        ann (clodolt/connect {:registry reg-db :user (who "ann") :founder? true})
        max (clodolt/connect {:registry reg-db :user (who "max") :founder? true})
        make [[:registry nil {:project/name "t" :project/database dbname :project/admin "ann"}]]
        project (fn [server user] (clodolt/connect {:project "t" :registry server :user (who user)}))
        names (fn [server] (map :project/name ('ps (clodolt/pull server '{:registry ?ps}))))]
    (testing "its first user is its admin, and only the first"
      (is (refusal #(clodolt/transact max make)))
      (is (= "t" (:project/name (:registry (clodolt/transact ann make)))))
      (is (= ["t"] (names ann)))
      (is (empty? (names max))))
    (testing "who may do what in a project is written alone"
      (is (= :not-found (:type (refusal #(project ann "max")))))
      (let [conn (project ann "ann")
            grant [:grants nil {:grant/user "max" :grant/role :member}]]
        (is (= :invalid-mutation (:type (refusal #(clodolt/transact conn [grant grant])))))
        (is (nil? (:operation (clodolt/transact conn [grant]))) "it is not the project's history")
        (is (= :member (clodolt/role (project ann "max"))))
        (is (refusal #(clodolt/transact (project ann "max") [[:grants {:grant/user "ann"} nil]])))
        (clodolt/transact conn [[:project {:project/name "t"} {:project/description "Tea"}]])
        (is (= "Tea" (:project/description (first ('ps (clodolt/pull ann '{:registry ?ps}))))))
        (testing "a project deleted is no one's to connect to, until restored"
          (clodolt/transact conn [[:project {:project/name "t"} nil]])
          (is (= :not-found (:type (refusal #(project ann "ann")))))
          (clodolt/transact ann [[:registry {:project/name "t"} {:project/deleted? false}]])
          (is (= :admin (clodolt/role (project ann "ann")))))))
    (testing "it is no value"
      (is (= :forbidden (:type (refusal #(clodolt/db ann)))))
      (is (= :invalid-mutation
             (:type (refusal #(clodolt/transact ann [[:changes nil {}]]))))))))

(deftest one-operation-through-the-api
  (let [conn (setup)
        pull (api/local conn (who "ann"))
        ask (fn [tree] (pull {:projects {(keyword dbname) tree}}))
        send-all (fn [effects]
                   (ask {:operations {[nil
                                       {:op/kind :transact
                                        :op/description "Assist, not help"
                                        :op/effects effects}]
                                        '?op}}))
        before (clodolt/db conn)
        {op 'op} (send-all (rename-on-main before "assist"))
        after (clodolt/db conn)]
    (is (= [:transact "Assist, not help" "ann"]
           ((juxt :op/kind :op/description :op/user) op)))
    (is (= (inc (count (ops before))) (count (ops after))))
    (is (= (main after) (:fix (:op/tempids op))) "what it made is told")
    (is (str/includes? (text after (main after) "src/a/core.clj")
                       "(u/assist x)"))
    (testing "all or none, and the refusal says which"
      (let [{[{:keys [reason]}] :errors}
              (send-all [[:changes nil {:change/id :x :change/parents ["main"]}]
                         [:vars {:change/id :x :var/id (random-uuid)}
                          {:var/name "y"}]])]
        (is (str/starts-with? reason "Nothing was done. Effect 1, on :vars: "))
        (is (= (ops after) (ops (clodolt/db conn))))))
    (is (:errors (send-all [[:operations nil
                             {:op/kind :transact
                              :op/description "x"
                              :op/effects [[:branches nil
                                            {:branch/name "b"
                                             :branch/change (main after)}]]}]]))
        "one is no effect of another")
    (is (:errors (send-all [[:grants nil
                             {:grant/user "max" :grant/role :admin}]]))
        "nor is what the registry holds")))
