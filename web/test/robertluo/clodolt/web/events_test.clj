(ns robertluo.clodolt.web.events-test
  (:require [clojure.test :refer [are deftest is testing]]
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

(deftest live-editing
  (testing "what each effect does to the replica"
    (are [after fx] (= after ((:edit (events/live-edit fx)) {}))
      {:definitions {{:definition/id 1} {:definition/form 2 :definition/file 3}}} [:live/change [:definitions 1] {:definition/form 2 :definition/file 3}]
      {:methods {{:method/id 1} nil}} [:live/delete [:methods 1]]
      {:extensions [{:extension/id 1}]} [:live/create :extensions {:extension/id 1}]
      {:vars {{:var/id 1} {:var/name "f"}}} [:live/rename 1 "f"]
      {:files {{:file/path "a"} {:file/order [1 2]}}} [:live/order "a" [1 2]]))
  (testing "and what follows"
    (are [saved refused fx] (= [saved refused] (map (:done (events/live-edit fx)) [nil :e]))
      [:live/saved [:methods 1]] [:live/refused [:methods 1] :e] [:live/change [:methods 1] {}]
      nil [:live/failed "Delete" :e] [:live/delete [:methods 1]]
      nil [:live/failed "New definition" :e] [:live/create :definitions {}]
      nil [:live/failed "Rename" :e] [:live/rename 1 "f"]
      nil [:live/failed "Move" :e] [:live/order "a" []]))
  (is (= {:namespaces [] :vars [1] :definitions [] :methods [] :extensions [] :files [] :conflicts []} (events/live-data {:vars '(1) :other [2]})))
  (is (= [[:live/status :open] [:live/status :closed]] (map events/live-status [:open :connecting]))))

(deftest keys-and-clicks
  (is (= [:edit/type "v" {:key "a"} 1] (events/fill [:edit/type :event.target/value :event/key 1] "v" {:key "a"})))
  (is (= [true true false false] (map (partial events/ours? "keydown") [[:edit/choose 1] [:edit/input-key {:key "Tab"}] [:edit/input-key {:key "a"}] [:edit/type {:key "Tab"}]])))
  (is (events/ours? "submit" [:view/set :a 1]))
  (are [ours k] (= ours (events/editor-key? k))
    true {:key "Delete"}
    true {:key "Enter" :ctrl? true}
    true {:key "a"}
    true {:key "s" :meta? true}
    false {:key "c" :meta? true}
    false {:key "r" :ctrl? true}
    false {:key "Shift"})
  (let [link {:path "/p/t" :origin "o" :button 0}]
    (is (= "/p/t" (events/own-path link "o")))
    (is (= "/apis" (events/own-path (assoc link :path "/apis") "o")))
    (is (nil? (events/own-path nil "o")) "no link")
    (are [m] (nil? (events/own-path (merge link m) "o"))
      {:button 1} {:modified? true} {:target? true} {:download? true} {:origin "x"} {:path "/api"} {:path "/live/t/x"} {:path "/sync"})))
