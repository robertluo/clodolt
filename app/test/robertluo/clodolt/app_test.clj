(ns robertluo.clodolt.app-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.app :as app]))

(deftest all-there
  (let [{:keys [email-of served formats]} app/given
        {:keys [collections web]} (served)
        email (email-of)]
    (is (= [:markdown] (map :format/name (formats))))
    (is (= #{:evals :test-results :test-runs} (set (keys collections))))
    (is (or (nil? email) (string? email)))
    (is (= 200
           (:status (web {:request-method :get
                          :uri "/"
                          :headers {"accept" "text/html"}}))))))
