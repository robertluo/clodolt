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
            [robertluo.clodolt.things :as things]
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

(deftest effects-are-connected
  ;; what they do is tested in `writes-test`
  (let [conn (setup)
        db (clodolt/db conn)
        was (main db)
        effects (conj (rename-on-main db "assist") [:project {:project/name dbname} {:project/test-command ["true"]}])
        told (fn [db] [(text db (main db) "src/a/core.clj") (:test-command (ops/settings (:conn db))) (count (ops db))])
        on-disk (files)
        tried (clodolt/with db effects)]
    (testing "tried, nothing is written"
      (is (= (:fix (:tempids tried)) (main (:db-after tried))))
      (is (str/includes? (first (told (:db-after tried))) "(u/assist x)"))
      (is (= on-disk (files)))
      (is (refusal #(clodolt/transact conn (conj effects [:branches nil {:branch/name "b" :branch/change "nope"}]))))
      (is (= on-disk (files)) "nor when one is refused"))
    (testing "done, it is what was tried, as one operation"
      (let [{:keys [db-before db-after operation tempids]} (clodolt/transact conn {:tx-data effects :tx-meta {:description "Helpers"}})]
        (reset! @#'store/cache {})
        (is (= (told (:db-after tried)) (told db-after) (told (clodolt/db conn))))
        (is (= [(:fix tempids) operation] [(main db-after) (first (ops (clodolt/db conn)))]))
        (is (= [:transact "Helpers" "ann"] ((juxt :op/kind :op/description :op/user) operation)))
        (is (= was (main db) (main db-before)) "a value stays")))
    (testing "a value takes no commands"
      (is (= :forbidden (:type (refusal #(history/describe! db was "x")))))
      (is (= :forbidden (:type (refusal #(clodolt/transact db effects))))))
    (testing "undone as one; what changes nothing is no operation"
      (clodolt/transact conn [[:operations nil {:op/kind :undo}]])
      (is (= was (main (clodolt/db conn))))
      (is (nil? (:operation (clodolt/transact conn [])))))))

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
           (dissoc (:graph (things/read-back (constantly nil) (d/datoms (store/snapshot-db (:conn db-after) snapshot) :eavt)))
                   :assets)))
    (let [{:keys [db-after tempids]} (clodolt/transact conn effects)
          change (:fix tempids)
          names (fn [g] [(set (map :name (vals (:vars g)))) (:assets (plain g)) (set (map :path (vals (:files g))))])]
      (reset! @#'store/cache {})
      (is (= (names held) (names (clodolt/graph db-after change)))))))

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
    (testing "its admins say who else is one"
      (is (refusal #(clodolt/transact max [[:admins nil {:admin/user "max"}]])))
      (is (= {:admin/user "max"} (:admins (clodolt/transact ann [[:admins nil {:admin/user "max"}]]))))
      (is (= [{:admin/user "ann"} {:admin/user "max"}] ('as (clodolt/pull max '{:admins ?as}))))
      (clodolt/transact max [[:admins {:admin/user "ann"} nil]])
      (is (:errors (clodolt/pull ann '{:admins ?as})) "it is one no more")
      (is (= :invalid-mutation (:type (refusal #(clodolt/transact max [[:admins {:admin/user "max"} nil]])))))
      (clodolt/transact max [[:admins nil {:admin/user "ann"}]]))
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
        "nor is what the registry holds")
    (testing "what new code is without is told, of one write and of several"
      (let [id (random-uuid)
            made (:op/tempids ('op (send-all [[:changes nil {:change/id :x :change/parents ["main"]}]
                                              [:definitions nil {:change/id :x :definition/id id :definition/file "src/a/util.clj"
                                                                 :definition/code ";; Why\n(defn more [x] x)\n(comment (more 1))"}]])))
            q {:change/id (:x made) :definition/id id}
            {[text] :definition/left-out} ('w (ask {:definitions {[q {:definition/code "(defn more [x] [x])\n(comment (more 2))"}] '?w}}))]
        (is (= ";; Why" text))
        (is (= {id ["(comment\n  (more 2))"]}
               (:op/left-out ('op (send-all [[:definitions q {:definition/code "(defn more [x] x)"}]])))))
        (is (not (contains? ('d (ask {:definitions {q '?d}})) :definition/left-out)) "and not kept")))))

(deftest kinds-a-project-declares-are-connected
  ;; what they do is tested in `kinds-test`
  (db/drop! (str dbname "_clone"))
  (let [conn (setup)
        attributes {:ticket/title {:type :string :required? true} :ticket/votes {:type :int} :ticket/labels {:type :string}}
        ask (fn [db pattern] ('x (clodolt/pull db pattern)))
        {:keys [db-after tempids]}
        (clodolt/transact conn [[:changes nil {:change/id :c :change/parents ["main"]}]
                                [:kinds nil {:change/id :c :kind/name :tickets :kind/attributes attributes}]
                                [:tickets nil {:change/id :c :ticket/id :t :ticket/title "Crash" :ticket/labels "ui"}]])
        {:keys [c t]} tempids
        all {:tickets {{:change/id c} '?x}}
        titles {:tickets {{:change/id c :ticket/id t} {:ticket/title '?x}}}
        lost (clodolt/pull (clodolt/db conn) {:tickets {{:change/id c :entity/only [:ticket/lost]} '?x}})
        anew (fn [] (reset! @#'store/cache {}) (clodolt/db conn))
        crash {:change/id c :ticket/id t :ticket/title "Crash" :ticket/labels "ui"}]
    (is (= [crash] (ask db-after all) (ask (anew) all)))
    (is (= "Crash" (ask (anew) titles)))
    (is (re-find #"no attribute :ticket/lost" (str (:reason (first (:errors lost))))) "a lookup that is refused says why")
    (testing "an attribute is another thing once nothing has it"
      (clodolt/transact conn [[:tickets {:change/id c :ticket/id t} {:ticket/labels nil}]
                              [:kinds {:change/id c :kind/name :tickets} {:kind/attributes (assoc attributes :ticket/labels {:type :string :many? true} :ticket/votes {:type :double})}]
                              [:tickets {:change/id c :ticket/id t} {:ticket/labels ["a" "b"] :ticket/votes 2}]])
      (is (= [(assoc crash :ticket/labels ["a" "b"] :ticket/votes 2.0)] (ask (anew) all))))
    (testing "Datalog has them as attributes"
      (is (= #{["Crash" "a"] ["Crash" "b"]}
             (d/q '[:find ?t ?l :where [?e :ticket/title ?t] [?e :ticket/labels ?l]]
                  (clodolt/code (anew) c)))))
    (testing "a reference is Datahike's own, and gone with what it is to"
      (let [v (ask (anew) {:vars {{:change/id c :var/ns "a.util" :var/name "helper"} {:var/id '?x}}})
            {{:keys [r u]} :tempids}
            (clodolt/transact conn [[:changes nil {:change/id :r :change/parents [c]}]
                                    [:kinds {:change/id :r :kind/name :tickets}
                                     {:kind/attributes {:ticket/title {:type :string} :ticket/labels {:type :string :many? true} :ticket/votes {:type :double}
                                                        :ticket/about {:type [:ref :var/id] :many? true} :ticket/after {:type [:ref :ticket/id]}}}]
                                    [:tickets nil {:change/id :r :ticket/id :u :ticket/title "Slow" :ticket/after {:ticket/id t} :ticket/about [{:var/id v}]}]])
            slow (fn [] (dissoc (ask (anew) {:tickets {{:change/id r :ticket/id u} '?x}}) :change/id))]
        (is (= {:ticket/id u :ticket/title "Slow" :ticket/after {:ticket/id t} :ticket/about [{:var/id v}]} (slow)))
        (is (= #{["Slow" "helper" "Crash"]}
               (d/q '[:find ?t ?n ?o :where [?e :ticket/title ?t] [?e :ticket/about ?v] [?v :var/name ?n] [?e :ticket/after ?a] [?a :ticket/title ?o]]
                    (clodolt/code (anew) r))))
        (is (= [["Slow" [:ticket/about]]]
               (map (juxt (comp :ticket/title :mention/entity) :mention/attributes) (ask (anew) {:mentions {{:change/id r :var/id v} '?x}}))))
        (is (= [u] (map :ticket/id (ask (anew) {:tickets {{:change/id r :ticket/about {:var/id v}} '?x}}))))
        (clodolt/transact conn [[:tickets {:change/id r :ticket/id t} nil]])
        (is (= {:ticket/id u :ticket/title "Slow" :ticket/about [{:var/id v}]} (slow)))))
    (testing "a conflict is stored"
      (let [title (fn [x s] [[:changes nil {:change/id x :change/parents [c]}] [:tickets {:change/id x :ticket/id t} {:ticket/title s}]])
            {{:keys [z]} :tempids} (clodolt/transact conn (concat (title :x "a") (title :y "b") [[:changes nil {:change/id :z :change/parents [:x :y]}]]))
            now (fn [] (map (juxt :kind :subject) (clodolt/conflicts (anew) z)))]
        (is (= [[:entity (str "tickets " (subs (str t) 0 8) ", :ticket/title")]] (now)))
        (clodolt/transact conn [[:conflicts {:change/id z :conflict/id (:id (first (clodolt/conflicts (anew) z)))} {:conflict/take :theirs}]])
        (is (= [] (now)))
        (is (= "b" (ask (anew) {:tickets {{:change/id z :ticket/id t} {:ticket/title '?x}}})))))
    (testing "through the API, as over HTTP, and in another database"
      (let [there (clodolt/connect {:url "http://in.process" :project dbname :pull (api/local conn)})
            other (clodolt/connect {:database (str dbname "_clone")})]
        (is (= "Crash" ('x (clodolt/pull there titles))))
        (clodolt/transact there [[:tickets {:change/id c :ticket/id t} {:ticket/title "Crash 2"}]])
        (is (= "Crash 2" (ask (anew) titles)))
        (clodolt/transact there [[:branches {:branch/name "main"} {:branch/change c}]])
        (clodolt/transact other (clodolt/incoming (clodolt/db other) (clodolt/db there)))
        (is (= (ask (anew) all) (ask (clodolt/db other) all)))))))
