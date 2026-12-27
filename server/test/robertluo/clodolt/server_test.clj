(ns robertluo.clodolt.server-test
  "The API served with Jetty, and clone, fetch and push over it. Makes anew
  databases clodolt_server_test (project t: ann its admin, max a member, rita
  a reader), its _registry, and the clones' _a and _b."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.registry :as registry]
            [robertluo.clodolt.server :as server]
            [sg.flybot.pullable.remote.client :as client])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_server_test")
(def ^:private a-db (str dbname "_a"))
(def ^:private b-db (str dbname "_b"))

(defn- setup
  "The registry of project t, imported from a directory."
  []
  (let [root (str (Files/createTempDirectory "clodolt-server" (make-array FileAttribute 0)))]
    (doseq [[path text] {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (with-open [o (io/output-stream (io/file root "logo.bin"))] (.write o (byte-array (map unchecked-byte (range 256)))))
    (run! db/drop! [dbname a-db b-db (str dbname "_registry")])
    (clodolt/import! (clodolt/repo {:db dbname}) root)
    (doto (registry/open {:db (str dbname "_registry")})
      (registry/create! {:name "t" :database dbname :admin "ann"} "root")
      (registry/grant! "t" "max" :member "ann")
      (registry/grant! "t" "rita" :reader "ann"))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- user-param [request] (some->> (:query-string request) (re-find #"user=([^&]+)") second who))

(deftest serving-over-http
  (let [reg (setup)
        srv (server/start! reg {:port 0 :identity-of user-param
                               :web (fn [{:keys [uri]}] {:status 200 :body (str "page " uri)})})
        as (fn [user] (client/connect (str "http://127.0.0.1:" (server/port srv) "/api?user=" user)))
        status (fn [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (:status (ex-data e)))))]
    (try
      (let [as-member (as "max")
            as-reader (as "rita")
            main (:change/id ('c (as-reader '{:projects {:t {:changes {{:branch/name "main"} ?c}}}})))]
        (testing "reads"
          (is (string? main))
          (is (= "helper" (:var/name ('v (as-reader {:projects {:t {:vars {{:change/id main :var/ns "a.util" :var/name "helper"} '?v}}}}))))))
        (testing "each caller its schema"
          (let [held (fn [user]
                       (let [c (java.net.http.HttpClient/newHttpClient)
                             r (.build (doto (java.net.http.HttpRequest/newBuilder
                                              (java.net.URI/create (str "http://127.0.0.1:" (server/port srv) "/api/_schema?user=" user)))
                                         (.header "Accept" "application/edn")))]
                         (.body (.send c r (java.net.http.HttpResponse$BodyHandlers/ofString)))))]
            (is (str/includes? (held "ann") ":grants"))
            (is (not (str/includes? (held "rita") ":grants")))
            (is (not (str/includes? (held "zed") ":changes")) "no project, no tree")))
        (testing "a handler of pages beside the API"
          (let [c (java.net.http.HttpClient/newHttpClient)
                fetch (fn [path accept]
                        (.send c (.build (doto (java.net.http.HttpRequest/newBuilder
                                                (java.net.URI/create (str "http://127.0.0.1:" (server/port srv) path)))
                                           (.header "Accept" accept)))
                               (java.net.http.HttpResponse$BodyHandlers/ofString)))]
            (is (= "page /p/t" (.body (fetch "/p/t?user=rita" "text/html"))) "every other path is its")
            (is (str/includes? (.body (fetch "/api/_schema?user=rita" "text/html,application/edn;q=0.9")) ":projects")
                "the API is the API's, whatever is asked")))
        (testing "it speaks transit+json and EDN"
          (let [answer (fn [headers]
                         (let [r (java.net.http.HttpRequest/newBuilder
                                  (java.net.URI/create (str "http://127.0.0.1:" (server/port srv) "/api?user=rita")))]
                           (doseq [[k v] headers] (.header r k v))
                           (.POST r (java.net.http.HttpRequest$BodyPublishers/ofString "{:pattern {:projects ?ps}}"))
                           (.send (java.net.http.HttpClient/newHttpClient) (.build r)
                                  (java.net.http.HttpResponse$BodyHandlers/ofString))))]
            (is (= 200 (.statusCode (answer {"Content-Type" "application/edn" "Accept" "application/edn"}))))
            (is (<= 400 (.statusCode (answer {"Content-Type" "application/transit+msgpack"})) 499) "refused, not failed on")
            (is (= 200 (.statusCode (answer {"Content-Type" "application/edn" "Accept" "application/transit+msgpack"})))
                "answered in one it speaks")))
        (testing "writes, bytes and all"
          (let [x (:change/id ('changes (as-member {:projects {:t {:changes {nil {:change/parents [main]}}}}})))
                a ('assets (as-member {:projects {:t {:assets {nil {:change/id x :asset/path "NOTES" :asset/content (.getBytes "hi")}}}}}))]
            (is (= "hi" (String. ^bytes (:asset/content a))))))
        (testing "refusals carry their HTTP status"
          (is (= 404 (status #(as-reader {:projects {:t {:changes {nil {:change/parents [main]}}}}})))
              "a reader's collections take no writes")
          (is (= 403 (status #(as-reader '{:projects {:t {:grants ?gs}}}))) "nor hold grants")
          (is (= 422 (status #(as-member {:projects {:t {:changes {{:change/id main} {:change/description "No"}}}}}))))))
      (is (thrown? clojure.lang.ExceptionInfo (api/handler reg {})) "no identity-of, no handler")
      (finally (server/stop! srv)))))

(defn- said
  "The graph at `rev`, its bytes comparable."
  [repo rev]
  (update (clodolt/graph repo rev) :assets update-vals #(update % :content vec)))
(defn- head [repo b] (get (ops/heads (:conn repo)) b))

(defn- rename
  "Renames var `from`, as a new change on `branch`, which moves to it."
  [repo branch from to]
  (let [{:keys [change]} (clodolt/new! repo [branch] {:description (str from " -> " to)})]
    (clodolt/amend! repo change (fn [g] (let [id (some (fn [[id v]] (when (= from (:name v)) id)) (:vars g))]
                                          (assoc-in g [:vars id :name] to))))
    (clodolt/set-branch! repo branch change)
    change))

(defn- var-names [repo rev] (set (map :name (remove :external? (vals (:vars (clodolt/graph repo rev)))))))

(deftest a-project-elsewhere-over-http
  (let [reg (setup)
        srv (server/start! reg {:port 0 :identity-of (fn [r] (when-let [u (get-in r [:headers "x-user"])]
                                                               {:user/name u :user/email (str u "@example.com")}))})
        origin (:conn (registry/repo reg "t"))
        there (fn [u] (clodolt/connect {:url (str "http://127.0.0.1:" (server/port srv)) :project "t" :headers {"X-User" u}}))]
    (try
      (db/drop! a-db)
      (let [a (clodolt/connect {:database a-db})
            sent (fn [u opts] (clodolt/transact (there u) (clodolt/outgoing (clodolt/db a) (clodolt/db (there u)) opts)))
            {:keys [db-after]} (clodolt/transact a (clodolt/incoming (clodolt/db a) (clodolt/db (there "rita"))))]
        (is (= (get (ops/heads origin) "main") (head db-after "main") (head db-after "main@origin")))
        (is (= (said (clodolt/repo {:db dbname}) "main") (said db-after "main")))
        (testing "known by name from then on, without the credentials"
          (is (= #{:url :project} (set (keys (get (clodolt/remotes db-after) "origin")))))
          (is (= [] (:tx-data (clodolt/incoming db-after (clodolt/db (clodolt/connect (assoc (get (clodolt/remotes db-after) "origin")
                                                                                           :headers {"X-User" "rita"}))))))))
        (rename a "main" "helper" "assist")
        (clodolt/set-branch! a "topic" "main")
        (testing "roles there say who sends what"
          (is (thrown? ExceptionInfo (sent "rita" {})))
          (is (thrown-with-msg? ExceptionInfo #"protected" (sent "max" {})))
          (is (= :push (:op/kind (:operation (sent "max" {:branches ["topic"]})))))
          (let [{:keys [operation db-after]} (sent "ann" {})]
            (is (= [:push "ann"] ((juxt :op/kind :op/user) operation)))
            (is (= (head a "main") (get (ops/heads origin) "main")))
            (is (= (head a "main") (head (:db-after (clodolt/transact a (clodolt/incoming (clodolt/db a) db-after))) "main@origin")))))
        (testing "a project that is not there, or not one's to see"
          (is (thrown? ExceptionInfo (clodolt/db (clodolt/connect {:url (str "http://127.0.0.1:" (server/port srv)) :project "nope" :headers {"X-User" "ann"}}))))
          (is (thrown? ExceptionInfo (clodolt/db (there "zed"))))))
      (finally (server/stop! srv)))))

(deftest cloning-over-http
  (let [reg (setup)
        srv (server/start! reg {:port 0 :identity-of (fn [r] (when-let [u (get-in r [:headers "x-user"])]
                                                               {:user/name u :user/email (str u "@example.com")}))})
        origin (:conn (registry/repo reg "t"))
        as (fn [u] {:headers {"X-User" u}})
        there (clodolt/repo {:db dbname})]
    (try
      (let [{a :repo :keys [commits branches]}
            (clodolt/clone! a-db (merge (as "rita") {:url (str "http://127.0.0.1:" (server/port srv)) :project "t"}))]
        (testing "a clone holds the same commits, under the same ids"
          (is (= 1 commits))
          (is (= [["main" :moved]] (map (juxt :branch :local) branches)))
          (is (= (get (ops/heads origin) "main") (head a "main") (head a "main@origin")))
          (is (= (said there "main") (said a "main"))))
        (testing "credentials are not stored"
          (is (= #{:url :project} (set (keys (get (clodolt/remotes a) "origin"))))))
        (testing "who may push: roles say so"
          (rename a "main" "helper" "assist")
          (clodolt/set-branch! a "topic" "main")
          (is (thrown? ExceptionInfo (clodolt/push! a (as "rita"))) "a reader pushes nothing")
          (is (thrown-with-msg? ExceptionInfo #"protected" (clodolt/push! a (as "max"))) "a member not to main")
          (is (= [{:branch "topic" :from nil :to (head a "topic")}] (:branches (clodolt/push! a (assoc (as "max") :branches ["topic"])))))
          (is (= [(head a "main@origin")] [(get (ops/heads origin) "main")]) "main is where it was")
          (is (= 1 (count (:branches (clodolt/push! a (as "ann")))))))
        (is (= (head a "main") (head a "main@origin") (get (ops/heads origin) "main")))
        (is (= #{"assist" "run"} (var-names there "main")))
        (is (= "ann" (:user (first (ops/log origin 1)))) "recorded there as done by who pushed"))
      (testing "a clone that fails leaves nothing"
        (is (thrown? ExceptionInfo (clodolt/clone! b-db (merge (as "rita") {:url (str "http://127.0.0.1:" (server/port srv)) :project "nope"}))))
        (is (not (db/exists? b-db))))
      (finally (server/stop! srv)))))
