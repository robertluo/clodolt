(ns robertluo.clodolt.live.edits-test
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.live.edits :as edits]
            [sg.flybot.lasagna.sync :as sync]))

(def ^:private writes
  (into {} (for [k [:namespaces :vars :definitions :files :assets :decisions :platforms :conflicts] :let [w (schema/writes :member k)] :when w] [k w])))
(def ^:private change (apply str (repeat 32 "x")))
(def ^:private v (random-uuid))
(def ^:private d (random-uuid))
(def ^:private n (random-uuid))
(def ^:private form {:node/kind :number :literal/text "3"})
(def ^:private before
  {:vars [{:var/id v :var/name "f"}] :definitions [{:definition/id d :definition/file "a.clj" :definition/form form :definition/vars [v]}]
   :namespaces [] :assets [{:asset/path "N" :asset/content (byte-array 1) :asset/executable? false}]})

(defn- proposed
  "The effects of making `before` be `after`, which says so at `paths`."
  [after & paths]
  (:tx-data (edits/effects change writes {:paths paths :before before :after after
                                          :removed (filterv #(= ::none (sync/get-path after % ::none)) paths)})))
(defn- refused [f] (try (f) nil (catch clojure.lang.ExceptionInfo e ((juxt :type :message) (edits/error-of e)))))

(deftest an-edit-is-effects
  (is (= [[:vars {:change/id change :var/id v} {:var/name "g"}]]
         (proposed (assoc-in before [:vars 0 :var/name] "g") [:vars {:var/id v} :var/name])))
  (is (= [[:definitions {:change/id change :definition/id d} nil]] (proposed (assoc before :definitions []) [:definitions {:definition/id d}])))
  (is (= [[:definitions {:change/id change :definition/id d} nil]] (proposed (assoc before :definitions []) [:definitions {:definition/id d} :definition/form])) "told by what it held")
  (testing "what is new keeps the id its maker gave it"
    (let [id (random-uuid)]
      (is (= [[:definitions nil {:change/id change :definition/id id :definition/file "a.clj" :definition/form form}]]
             (proposed (update before :definitions conj {:definition/id id :definition/file "a.clj" :definition/form form}) [:definitions {:definition/id id}])))))
  (testing "several attributes of one entity are one effect"
    (is (= [[:assets {:change/id change :asset/path "N"} {:asset/executable? true :asset/content "bytes"}]]
           (map (fn [e] (update-in e [2 :asset/content] #(when (bytes? %) "bytes")))
                (proposed (assoc before :assets [{:asset/path "N" :asset/content (byte-array 2) :asset/executable? true}])
                          [:assets {:asset/path "N"} :asset/content] [:assets {:asset/path "N"} :asset/executable?])))))
  (testing "a platform is known by its name"
    (is (= [[:platforms nil {:change/id change :platform/name :cljs :platform/in ["web"]}]]
           (proposed (assoc before :platforms [{:platform/name :cljs :platform/in ["web"]}]) [:platforms {:platform/name :cljs}])))
    (is (= [[:platforms {:change/id change :platform/name :bb} nil]] (proposed before [:platforms {:platform/name :bb}]))))
  (testing "namespaces before what goes in them, deletes last, the other way round"
    (let [id (random-uuid)
          after (-> before
                    (assoc :vars [] :namespaces [{:ns/id n :ns/name "b" :ns/file "b.clj"}] :assets [])
                    (assoc :definitions [{:definition/id id :definition/file "b.clj" :definition/form form}]))]
      (is (= [[:namespaces true] [:definitions true] [:assets false] [:definitions false]]
             (map (fn [[k _ v]] [k (some? v)])
                  (proposed after [:assets {:asset/path "N"}] [:definitions {:definition/id d}] [:definitions {:definition/id id}] [:namespaces {:ns/id n}]))))))
  (testing "it is one operation, called so"
    (is (= {:description "Live edit in change xxxxxxxxxxxx"}
           (:tx-meta (edits/effects change writes {:paths [[:vars {:var/id v} :var/name]] :removed [] :before before :after (assoc-in before [:vars 0 :var/name] "g")})))))
  (is (nil? (edits/effects change writes {:paths [] :removed [] :before before :after before}))))

(deftest what-may-not-be
  (is (= [:forbidden "Read-only: :definition/vars"]
         (refused #(proposed (assoc-in before [:definitions 0 :definition/vars] []) [:definitions {:definition/id d} :definition/vars]))))
  (is (= [:forbidden "Read-only: :definition/vars"]
         (refused #(proposed (update before :definitions conj {:definition/id n :definition/file "a.clj" :definition/form form :definition/vars []}) [:definitions {:definition/id n}]))))
  (is (= [:forbidden "Nothing is created in vars here"] (refused #(proposed (update before :vars conj {:var/id n :var/name "h"}) [:vars {:var/id n}]))))
  (let [c {:conflict/id n :conflict/kind :unit}]
    (is (= [:forbidden "Read-only: :conflict/kind"]
           (refused #(edits/effects change (update writes :conflicts dissoc :update)
                                    {:paths [[:conflicts {:conflict/id n} :conflict/kind]] :removed [] :before {:conflicts [c]} :after {:conflicts [(assoc c :conflict/kind :decision)]}})))
        "where nothing is changed, neither"))
  (is (= [:forbidden "Not an entity: [:vars]"] (refused #(proposed before [:vars]))))
  (is (= :invalid-mutation (first (refused #(proposed (assoc-in before [:vars 0 :var/name] 1) [:vars {:var/id v} :var/name]))))))

(deftest errors
  (is (= {:type :unavailable :message "Another CloDolt operation is on"} (edits/error-of (ex-info "Another CloDolt operation is on" {:type :x}))))
  (is (= {:type :conflict :message "M"} (edits/error-of (ex-info "M" {:type :conflict}))))
  (is (= {:type :not-found :message "No change x"} (edits/error-of (ex-info "No change x" {}))))
  (is (= {:type :rejected :message "Odd"} (edits/error-of (Exception. "Odd"))))
  (is (= {:type :rejected :message "java.lang.NullPointerException"} (edits/error-of (NullPointerException.)))))

(deftest what-is-asked-about
  (is (= ["t" "c"] (edits/asked "/live" "/live/t/c")))
  (is (= ["t" nil] (edits/asked "/live" "/live/t")))
  (is (= [nil nil nil nil] (map #(edits/asked "/live" %) ["/live" "/lively/t/c" "/api" nil])))
  (is (= ["x" "y"] (edits/changed [[:projects :t :changes] [:projects :t :vars {:change/id "x"}] [:projects :t :files {:change/id "x"}] [:projects :t :vars {:change/id "y"}]]))))
