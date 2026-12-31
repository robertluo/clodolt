(ns robertluo.clodolt.roles-test
  "Who may do what in which project, as a value."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.roles :as roles]
            [robertluo.clodolt.toy :refer [refused]])
  (:import (java.util Date)))

(def ^:private r
  {:db "reg" :admins #{"root"}
   :projects {"t" {:name "t" :db "t-db" :deleted? false} "gone" {:name "gone" :db "gone" :deleted? true}}
   :grants {"t" {"ann" :admin "max" :member} "gone" {"ann" :admin}}})
(def ^:private now (Date. 1))
(defn- create [spec & [holds]] (roles/create r spec "root" (or holds (constantly nil)) now))

(deftest who-sees-what
  (is (= {"t" :admin} (roles/visible r "ann")) "a deleted one is no one's")
  (is (= {} (roles/visible r "zed") (roles/visible r nil)))
  (is (= [{:user "ann" :role :admin} {:user "max" :role :member}] (roles/grants-in r "t")))
  (is (= [] (roles/grants-in r "none"))))

(deftest a-project-is-made
  (let [{:keys [message tx]} (create {:name "new" :admin "ann"})]
    (is (= "Create project new (root)" message))
    (is (= [{:db/id "project" :project/name "new" :project/db "new" :project/description "" :project/created now}
            {:grant/id "new ann" :grant/project "project" :grant/user "ann" :grant/role :admin}] tx)))
  (is (= "root" (:grant/user (peek (:tx (create {:name "new"}))))) "its maker's, when no one is named")
  (is (some? (create {:name "new" :database "x"} {"x" :project})) "one that is there is taken as it is")
  (doseq [[re spec] {#"Not a project name" {:name "Bad name"} #"Not a database name" {:name "new" :database "../x"} #"CloDolt's own" {:name "reg"}
                     #"Project t exists" {:name "t"} #"another project's" {:name "new" :database "t-db"} #"holds no CloDolt graph" {:name "new" :database "x"}}]
    (refused re (create spec {"x" :other}))))

(deftest a-project-is-kept
  (is (= [{:project/name "t" :project/description "Tea"}] (:tx (roles/describe r "t" "Tea" "ann"))))
  (is (= [{:project/name "t" :project/deleted now}] (:tx (roles/delete r "t" "ann" now))))
  (is (nil? (roles/delete r "gone" "ann" now)) "it is already")
  (is (= [[:db/retract [:project/name "gone"] :project/deleted]] (:tx (roles/restore r "gone" "root"))))
  (is (nil? (roles/restore r "t" "root")))
  (is (= [[:db/retractEntity [:grant/id "gone ann"]] [:db/retractEntity [:project/name "gone"]]] (:tx (roles/purge r "gone" "root"))))
  (refused #"not deleted" (roles/purge r "t" "root"))
  (doseq [f [#(roles/describe r "x" "" "a") #(roles/delete r "x" "a" now) #(roles/restore r "x" "a") #(roles/purge r "x" "a")
             #(roles/grant r "x" "a" :reader "a") #(roles/revoke r "x" "a" "a")]]
    (refused #"No project x" (f))))

(deftest roles-are-granted
  (is (= [{:grant/id "t zed" :grant/project [:project/name "t"] :grant/user "zed" :grant/role :reader}] (:tx (roles/grant r "t" "zed" :reader "ann"))))
  (is (= [[:db/retractEntity [:grant/id "t max"]]] (:tx (roles/revoke r "t" "max" "ann"))))
  (is (nil? (roles/revoke r "t" "zed" "ann")) "it held none")
  (is (some? (:tx (roles/grant r "t" "ann" :admin "ann"))))
  (refused #"No role :king" (roles/grant r "t" "max" :king "ann"))
  (refused #"needs an admin" (roles/grant r "t" "ann" :member "ann"))
  (refused #"needs an admin" (roles/revoke r "t" "ann" "ann"))
  (is (:tx (roles/revoke (assoc-in r [:grants "t" "max"] :admin) "t" "ann" "max")) "another is left"))

(deftest server-admins
  (is (= {:message "Server admin ann (root)" :tx [{:admin/user "ann"}]} (roles/add-admin r "ann" "root")))
  (is (= [[:db/retractEntity [:admin/user "root"]]] (:tx (roles/remove-admin (update r :admins conj "ann") "root" "ann"))))
  (is (= [nil nil] [(roles/add-admin r "root" "root") (roles/remove-admin r "ann" "root")]))
  (refused #"needs an admin" (roles/remove-admin r "root" "root")))
