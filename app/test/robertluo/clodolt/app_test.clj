(ns robertluo.clodolt.app-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.app :as app]))

(deftest all-there
  (let [{:keys [collections web email-of]} (app/given)]
    (is (= #{:evals :test-runs} (set (keys collections))))
    (is (every? ifn? [web email-of]))
    (is (= 200 (:status (web {:request-method :get :uri "/" :headers {"accept" "text/html"}}))))))
