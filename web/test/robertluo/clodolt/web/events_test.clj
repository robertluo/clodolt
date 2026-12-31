(ns robertluo.clodolt.web.events-test
  (:require [clojure.test :refer [are deftest is]]
            [robertluo.clodolt.web.events :as events]))

(deftest what-the-api-said
  (is (= {:ok {'c 1}} (events/answer true 200 {'c 1})))
  (is (= {:fail {:code :forbidden :status 403}} (events/answer false 403 {:errors [{:code :forbidden} {:code :other}]})))
  (is (= {:fail {:code :unknown :status 502}} (events/answer false 502 nil)))
  (let [write {:pattern 'p :what "Undo" :then [:next]} e {:code :conflict}]
    (is (= [:wrote "Undo" {'c 1} [:next]] (events/wrote write {:ok {'c 1}})))
    (is (= [:write-failed "Undo" e] (events/wrote write {:ok {:errors [e]}}) (events/wrote write {:fail e})) "refused in part or whole")
    (is (= [:write-failed "Undo" e [:back]] (events/wrote (assoc write :else [:back]) {:fail e})))))

(deftest where-to-go
  (let [here {:page :code :project "p" :rev "x" :file "f"}]
    (is (= {:page :log :project "p" :rev "x"} (events/target here {:page :log})))
    (is (= {:page :change :project "p" :rev "y"} (events/target here {:page :change :rev "y"})))))

(deftest toasts (is (= [3] (events/new-toasts [{:id 1} {:id 2}] [{:id 2} {:id 3}]))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.events)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest clicks
  (is (= [:x "v" {:key "a"} 1] (events/fill [:x :event.target/value :event/key 1] "v" {:key "a"})))
  (let [link {:path "/p/t" :origin "o" :button 0}]
    (is (= "/p/t" (events/own-path link "o")))
    (is (= "/apis" (events/own-path (assoc link :path "/apis") "o")))
    (is (nil? (events/own-path nil "o")) "no link")
    (are [m] (nil? (events/own-path (merge link m) "o"))
      {:button 1} {:modified? true} {:target? true} {:download? true} {:origin "x"} {:path "/api"} {:path "/live/t/x"} {:path "/sync"})))
