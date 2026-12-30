(ns robertluo.clodolt.app-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.app :as app]
            [robertluo.clodolt.cli :as cli]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.registry :as registry])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest all-there
  (let [{:keys [email-of served formats]} app/given
        {:keys [collections web]} (served)
        email (email-of)]
    (is (= [:markdown] (map :format/name (formats))))
    (is (= #{:evals :test-results :test-runs :excerpts} (set (keys collections))))
    (is (or (nil? email) (string? email)))
    (is (= 200
           (:status (web {:request-method :get
                          :uri "/"
                          :headers {"accept" "text/html"}}))))))

(deftest backed-up-and-restored
  (let [d "clodolt_app_test", reg (str d "_registry"), place (str (Files/createTempDirectory "clodolt-app" (make-array FileAttribute 0)))
        run (fn [& args] (with-redefs [registry/database (constantly reg)] (cli/run (vec args) app/given)))
        said (fn [& args] (let [[code text] (apply run args)] (is (= 0 code) text) text))]
    (run! db/drop! [d reg (str d "_new")])
    (clodolt/connect {:database d})
    (is (re-find #"(?s)server: no projects.*Not in it.*clodolt_app_test" (said "backup" place)))
    (is (str/includes? (said "backup" place d) (str "project " d)))
    (is (str/starts-with? (said "backup" place d) "Nothing changed since"))
    (is (= 2 (count (str/split-lines (said "backup" "list" place)))))
    (is (str/includes? (said "backup" "check" place d) "as it was"))
    (is (thrown-with-msg? Exception #"to be called" (run "backup" "restore" place d)))
    (is (= (str "Restored as project " d "_new, database " d "_new") (said "backup" "restore" place d (str d "_new"))))
    (is (str/includes? (said "backup" place) (str "server: " d "_new")))
    (run! db/drop! [d reg (str d "_new")])
    (is (str/ends-with? (said "backup" "restore" place "server") (str ": " d "_new")))
    (is (thrown-with-msg? Exception #"No `?backup|no `backup`" (cli/run ["backup" place])) "without the component")))
