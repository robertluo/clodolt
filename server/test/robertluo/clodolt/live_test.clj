(ns robertluo.clodolt.live-test
  "Editing a change live, over HTTP with the JVM client. Makes anew databases clodolt_live_test and
  clodolt_live_test_registry: project t, max a member, rita a reader."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.live :as live]
            [robertluo.clodolt.server :as server]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.sync.lww :as lww])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private dbname "clodolt_live_test")

(defn- import-dir [dbname root]
  (let [conn (clodolt/connect {:database dbname})]
    (clodolt/transact conn (clodolt/edits (clodolt/db (clodolt/connect {:directory root})) (clodolt/db conn)))))

(defn- who [user] {:user/name user :user/email (str user "@example.com")})

(defn- setup []
  (let [root (str (Files/createTempDirectory "clodolt-live" (make-array FileAttribute 0)))]
    (doseq [[path text] {"deps.edn" "{:paths [\"src\"]}\n"
                         "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"
                         "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}]
      (io/make-parents (io/file root path))
      (spit (io/file root path) text))
    (db/drop! dbname)
    (db/drop! (str dbname "_registry"))
    (import-dir dbname root)
    (let [server (clodolt/connect {:registry (str dbname "_registry") :user (who "root") :founder? true})]
      (clodolt/transact server [[:registry nil {:project/name "t" :project/database dbname :project/admin "max"}]])
      (clodolt/transact (clodolt/connect {:project "t" :registry server :user (who "max")}) [[:grants nil {:grant/user "rita" :grant/role :reader}]])
      server)))

(defn- eventually
  "Waits until `(f)` is truthy, at most 10 s; answers it."
  [f]
  (loop [i 0]
    (or (f) (when (< i 200) (Thread/sleep 50) (recur (inc i))))))

(defn- answer
  "Calls `(op cb)` and waits for what the callback gets."
  [op]
  (let [p (promise)]
    (op #(deliver p %))
    (deref p 10000 {:error {:type :timeout}})))

(defn- client [url actor]
  (remote-sync/connect (sse/transport url) {:replica (lww/replica (assoc live/layout :actor actor))
                                             :handlers live/handlers
                                             :retry-ms [100 1000]}))

(defn- subscribe [c]
  (answer #(conn/subscribe! c :code '{:vars ?vs :definitions ?ds} {:mode :replica} (fn [_]) %)))

(defn- live-get [url]
  (let [c (java.net.http.HttpClient/newHttpClient)
        r (.send c (.build (java.net.http.HttpRequest/newBuilder (java.net.URI/create url)))
                 (java.net.http.HttpResponse$BodyHandlers/discarding))]
    {:status (.statusCode r)}))

(deftest editing-a-change-live
  (let [server (setup)
        as-max (clodolt/connect {:registry (str dbname "_registry") :user (who "max")})
        pull (fn [p] (clodolt/pull as-max {:projects {:t p}}))
        main (:change/id ('c (pull '{:changes {{:branch/name "main"} ?c}})))
        x (:change/id ('changes (pull {:changes {[nil {:change/parents [main]}] '?changes}})))
        text #('t (pull {:files/text {{:change/id x :file/path %} '?t}}))
        helper (:var/id ('v (pull {:vars {{:change/id x :var/ns "a.util" :var/name "helper"} '?v}})))
        srv (server/start! server {:port 0 :identity-of #(some->> (:query-string %) (re-find #"user=([^&]+)") second who)})
        live (str "http://127.0.0.1:" (server/port srv) "/live/")
        url (str live "t/" x "?user=max")
        a (client url "a")
        b (client url "b")]
    (try
      (testing "a replica of the change's code"
        (is (:result (subscribe a)))
        (is (:result (subscribe b)))
        (is (= "helper" (:var/name (get (:vars (conn/data a :code)) {:var/id helper})))))
      (testing "an edit is one amend, and every client sees it"
        (is (:result (answer #(conn/change! a :code (fn [d] (assoc-in d [:vars {:var/id helper} :var/name] "assist")) %))))
        (is (str/includes? (text "src/a/core.clj") "(u/assist x)"))
        (is (eventually #(= "assist" (:var/name (get (:vars (conn/data b :code)) {:var/id helper})))))
        (is (= [:amend "max"] ((juxt :op/kind :op/user) (first ('ops (pull '{:operations ?ops})))))
            "the client's user's"))
      (testing "refusals roll back"
        (let [d (:var/definition (get (:vars (conn/data a :code)) {:var/id helper}))]
          (is (= :forbidden (get-in (answer #(conn/change! a :code (fn [data] (assoc-in data [:definitions {:definition/id d} :definition/vars] [])) %))
                                    [:error :type]))
              "a read-only attribute")
          (is (= :invalid-mutation (get-in (answer #(conn/change! a :code (fn [data] (assoc-in data [:definitions {:definition/id d}] nil)) %))
                                           [:error :type]))
              "deleting a var still used")
          (is (eventually #(get (:definitions (conn/data a :code)) {:definition/id d})) "rolled back")))
      (testing "creating a definition, its id the client's"
        (let [id (random-uuid)
              form {:node/kind :list :node/items [{:node/kind :ref :ref/name "clojure.core/defn"}
                                                  {:node/kind :name :name/new "twice"}
                                                  {:node/kind :vector :node/items [{:node/kind :symbol :symbol/name "x"}]}
                                                  {:node/kind :list :node/items [{:node/kind :ref :ref/var helper}
                                                                                 {:node/kind :list :node/items [{:node/kind :ref :ref/var helper}
                                                                                                                {:node/kind :symbol :symbol/name "x"}]}]}]}]
          (is (:result (answer #(conn/change! a :code (fn [d] (update d :definitions conj {:definition/id id
                                                                                         :definition/file "src/a/util.clj"
                                                                                         :definition/form form}))
                                              %))))
          (is (str/includes? (text "src/a/util.clj") "(defn twice [x] (assist (assist x)))"))
          (is (eventually #(seq (:definition/vars (get (:definitions (conn/data b :code)) {:definition/id id}))))
              "what the server worked out reaches the clients")))
      (testing "assets, bytes and all"
        (let [asset-of (fn [c] (get (:assets (conn/data c :assets)) {:asset/path "NOTES"}))]
          (is (:result (answer #(conn/subscribe! a :assets '{:assets ?as} {:mode :replica} (fn [_]) %))))
          (is (:result (answer #(conn/subscribe! b :assets '{:assets ?as} {:mode :replica} (fn [_]) %))))
          (is (:result (answer #(conn/change! a :assets (fn [d] (update d :assets conj {:asset/path "NOTES" :asset/content (.getBytes "hi")
                                                                                          :asset/executable? false}))
                                              %))))
          (is (eventually #(some-> (asset-of b) :asset/content (String.) (= "hi"))))
          (is (= "hi" (String. ^bytes (:asset/content ('a (pull {:assets {{:change/id x :asset/path "NOTES"} '?a}}))))))
          (let [ops (count ('ops (pull '{:operations ?ops})))]
            (is (= {:result nil} (answer #(conn/change! a :assets (fn [d] (assoc-in d [:assets {:asset/path "NOTES"} :asset/content] (.getBytes "hi"))) %)))
                "the same bytes again are no change, sent nowhere")
            (Thread/sleep 500)
            (is (= ops (count ('ops (pull '{:operations ?ops})))) "the same bytes again write nothing"))))
      (testing "a reader reads only"
        (let [r (client (str live "t/" x "?user=rita") "r")]
          (try
            (is (:result (subscribe r)))
            (is (= :forbidden (get-in (answer #(conn/change! r :code (fn [d] (assoc-in d [:vars {:var/id helper} :var/name] "no")) %))
                                      [:error :type])))
            (finally (remote-sync/close! r)))))
      (testing "a write from elsewhere reaches the clients"
        (pull {:definitions {[nil {:change/id x :definition/file "src/a/util.clj"
                                   :definition/form {:node/kind :list
                                                     :node/items [{:node/kind :ref :ref/name "clojure.core/def"}
                                                                  {:node/kind :name :name/new "limit"}
                                                                  {:node/kind :number :literal/text "3"}]}}] '?definitions}})
        (is (eventually #(some (fn [v] (= "limit" (:var/name v))) (:vars (conn/data b :code))))))
      (testing "an unknown change, and a project held no role in"
        (is (= 404 (:status (live-get (str live "t/nochange?user=max&client=z")))))
        (is (= 404 (:status (live-get (str live "t/" x "?user=zed&client=z"))))))
      (finally
        (remote-sync/close! a)
        (remote-sync/close! b)
        (server/stop! srv)))))
