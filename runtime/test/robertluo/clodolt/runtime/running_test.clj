(ns robertluo.clodolt.runtime.running-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [robertluo.clodolt.runtime.running :as running])
  (:import (java.lang ProcessHandle)
           (java.util.concurrent TimeUnit)))

(deftest examples-hold
  (doseq [v [#'running/begun #'running/ended #'running/to-end #'running/bound #'running/loading]]
    (is (= [] (:failures (examples/result @v (fn [t] {:type "" :message (ex-message t)}) (:examples (meta v))))))))

(defn- started ^Process [& command]
  (.start (doto (ProcessBuilder. ^java.util.List (running/bound command)) (.redirectErrorStream true))))

(deftest a-command-is-bound-to-what-started-it
  (let [said (fn [& command] (let [p (apply started command), out (slurp (.getInputStream p))] [(.waitFor p) (str/trim out)]))]
    (is (= [3 "a b\nerr"] (said "sh" "-c" "echo \"$1\"; cat; echo err >&2; exit 3" "sh" "a b")) "it ends and prints as it does alone")
    (is (= 127 (first (said "no-such-command-there-is")))))
  (testing "what it reads being closed, as when the server is killed, it ends with what it started"
    (let [p (started "sh" "-c" "sleep 100 & echo ready; wait")
          _ (.readLine (java.io.BufferedReader. (java.io.InputStreamReader. (.getInputStream p))))
          all (vec (.toList (.descendants p)))]
      (is (< 2 (count all)))
      (.close (.getOutputStream p))
      (is (.waitFor p 10 TimeUnit/SECONDS))
      (run! #(.get (.onExit ^ProcessHandle %) 10 TimeUnit/SECONDS) all)
      (is (not-any? #(.isAlive ^ProcessHandle %) all)))))
