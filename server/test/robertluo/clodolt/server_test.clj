(ns robertluo.clodolt.server-test
  "The API served with Jetty, and clone, fetch and push over it. Makes anew
  databases clodolt_server_test (project t: ann its admin, max a member, rita
  a reader), its _registry, and the clones' _a and _b."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.http :as http]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.server :as server]
            [sg.flybot.lasagna.remote.client :as client])
  (:import (clojure.lang ExceptionInfo)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_server_test")
(def ^:private a-db (str dbname "_a"))
(def ^:private b-db (str dbname "_b"))

(defn- import-dir [dbname root]
  (let [conn (clodolt/connect {:database dbname})]
    (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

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
    (import-dir dbname root)
    (let [server (clodolt/connect {:registry (str dbname "_registry") :user (who "root") :founder? true})
          _ (clodolt/transact server [[:registry nil {:project/name "t" :project/database dbname :project/admin "ann"}]])
          conn (clodolt/connect {:project "t" :registry server :user (who "ann")})]
      (clodolt/transact conn [[:grants nil {:grant/user "max" :grant/role :member}]])
      (clodolt/transact conn [[:grants nil {:grant/user "rita" :grant/role :reader}]])
      server)))

(defn- user-param [request] (some->> (:query-string request) (re-find #"user=([^&]+)") second who))

(deftest serving-over-http
  (let [server (setup)
        srv (server/start! server {:port 0 :identity-of user-param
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
          (let [x (:change/id ('changes (as-member {:projects {:t {:changes {[nil {:change/parents [main]}] '?changes}}}})))
                a ('assets (as-member {:projects {:t {:assets {[nil {:change/id x :asset/path "NOTES" :asset/content (.getBytes "hi")}] '?assets}}}}))]
            (is (= "hi" (String. ^bytes (:asset/content a))))
            (testing "in EDN too"
              (let [asked (fn [pattern]
                            (let [r (.send (java.net.http.HttpClient/newHttpClient)
                                           (.build (doto (java.net.http.HttpRequest/newBuilder
                                                          (java.net.URI/create (str "http://127.0.0.1:" (server/port srv) "/api?user=max")))
                                                     (.header "Content-Type" "application/edn") (.header "Accept" "application/edn")
                                                     (.POST (java.net.http.HttpRequest$BodyPublishers/ofString (str "{:pattern {:projects {:t {:assets " pattern "}}}}")))))
                                           (java.net.http.HttpResponse$BodyHandlers/ofString))]
                              [(.statusCode r) (second (re-find #":asset/content (#\S+ \"[^\"]*\")" (.body r)))]))]
                (is (= [200 "#clodolt/bytes \"aGk=\""] (asked (str "{{:change/id \"" x "\" :asset/path \"NOTES\"} ?a}"))))
                (is (= [200 "#clodolt/bytes \"eW8=\""]
                       (asked (str "{[{:change/id \"" x "\" :asset/path \"NOTES\"} {:asset/content #clodolt/bytes \"eW8=\"}] ?a}"))))
                (is (= 400 (first (asked (str "{[{:change/id \"" x "\" :asset/path \"NOTES\"} {:asset/content #clodolt/bytes \"%\"}] ?a}")))))))))
        (testing "refusals carry their HTTP status"
          (is (= 403 (status #(as-reader {:projects {:t {:changes {[nil {:change/parents [main]}] '?changes}}}})))
              "a reader's collections take no writes")
          (is (= 404 (status #(as-member {:projects {:t {:branches {[{:branch/name "nope"} nil] '?branches}}}}))))
          (is (= 403 (status #(as-reader '{:projects {:t {:grants ?gs}}}))) "nor hold grants")
          (is (= 422 (status #(as-member {:projects {:t {:changes {[{:change/id main} {:change/description "No"}] '?changes}}}}))))))
      (is (thrown? clojure.lang.ExceptionInfo (http/handler server {})) "no identity-of, no handler")
      (finally (server/stop! srv)))))

(defn- said
  "The graph at `rev`, its bytes comparable."
  [repo rev]
  (update (clodolt/graph repo rev) :assets update-vals #(update % :content vec)))
(defn- head [repo b] (get (ops/heads (:conn repo)) b))

(defn- rename
  "Renames var `from`, as a new change on `branch`, which moves to it."
  [conn branch from to]
  (let [id (some (fn [[id v]] (when (= from (:name v)) id)) (:vars (clodolt/graph conn branch)))]
    (clodolt/transact conn [[:changes nil {:change/id :c :change/parents [branch] :change/description (str from " -> " to)}]
                            [:vars {:change/id :c :var/id id} {:var/name to}]
                            [:branches {:branch/name branch} {:branch/change :c}]])))

(deftest a-project-elsewhere-over-http
  (let [server (setup)
        srv (server/start! server {:port 0 :identity-of (fn [r] (when-let [u (get-in r [:headers "x-user"])]
                                                               {:user/name u :user/email (str u "@example.com")}))})
        origin (:conn (clodolt/connect {:database dbname}))
        there (fn [u] (clodolt/connect {:reach http/pull :url (str "http://127.0.0.1:" (server/port srv)) :project "t" :headers {"X-User" u}}))]
    (try
      (db/drop! a-db)
      (let [a (clodolt/connect {:database a-db})
            sent (fn [u opts] (clodolt/transact (there u) (clodolt/outgoing (clodolt/db a) (clodolt/db (there u)) opts)))
            {:keys [db-after]} (clodolt/transact a (clodolt/incoming (clodolt/db a) (clodolt/db (there "rita"))))]
        (is (= (get (ops/heads origin) "main") (head db-after "main") (head db-after "main@origin")))
        (is (= (said (clodolt/connect {:database dbname}) "main") (said db-after "main")))
        (testing "known by name from then on, without the credentials"
          (is (= #{:url :project} (set (keys (get (clodolt/remotes db-after) "origin")))))
          (is (= [] (:tx-data (clodolt/incoming db-after (clodolt/db (clodolt/connect (assoc (get (clodolt/remotes db-after) "origin")
                                                                                           :reach http/pull :headers {"X-User" "rita"}))))))))
        (rename a "main" "helper" "assist")
        (clodolt/transact a [[:branches nil {:branch/name "topic" :branch/change "main"}]])
        (testing "roles there say who sends what"
          (is (thrown? ExceptionInfo (sent "rita" {})))
          (is (thrown-with-msg? ExceptionInfo #"protected" (sent "max" {})))
          (is (= :push (:op/kind (:operation (sent "max" {:branches ["topic"]})))))
          (let [{:keys [operation db-after]} (sent "ann" {})]
            (is (= [:push "ann"] ((juxt :op/kind :op/user) operation)))
            (is (= (head a "main") (get (ops/heads origin) "main")))
            (is (= (head a "main") (head (:db-after (clodolt/transact a (clodolt/incoming (clodolt/db a) db-after))) "main@origin")))))
        (testing "a project that is not there, or not one's to see"
          (is (thrown? ExceptionInfo (clodolt/db (clodolt/connect {:reach http/pull :url (str "http://127.0.0.1:" (server/port srv)) :project "nope" :headers {"X-User" "ann"}}))))
          (is (thrown? ExceptionInfo (clodolt/db (there "zed")))))
        (testing "what serves it, its projects and registry"
          (let [at (fn [u] (clodolt/connect {:reach http/pull :url (str "http://127.0.0.1:" (server/port srv)) :headers {"X-User" u}}))]
            (is (= "u" (:project/name (:registry (clodolt/transact (at "root") [[:registry nil {:project/name "u" :project/database b-db :project/admin "max"}]])))))
            (is (= #{:t :u} (set (keys ('ps (clodolt/pull (at "max") '{:projects ?ps}))))))
            (is (thrown? ExceptionInfo (clodolt/transact (at "max") [[:registry nil {:project/name "v"}]]))))))
      (finally (server/stop! srv)))))
