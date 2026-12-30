(ns robertluo.clodolt.api.projects-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.api.projects :as projects]
            [robertluo.clodolt.toy :refer [refused]]))

(deftest entities
  (let [p {:name "t" :db "d" :description "T" :created 1 :deleted? false}]
    (is (= {:project/name "t" :project/description "T" :project/created 1 :project/trusted? true} (projects/entity p {})))
    (is (false? (:project/trusted? (projects/entity p {:trusted? false}))))
    (is (= {:project/name "t" :project/description "T" :project/created 1 :project/trusted? true :project/directory "/d" :project/test-command "x" :project/remotes {}}
           (projects/entity p {:directory "/d" :test-command "x" :remotes {}})))
    (is (= {:project/name "t" :project/description "T" :project/created 1 :project/database "d" :project/deleted? false :project/directory "/d"}
           (projects/registered p {:directory "/d" :test-command "x"})))))

(deftest a-project-is-written
  (let [steps (partial projects/project-steps "t")]
    (is (= [[:describe "t" "T"]] (steps false {:project/name "t"} {:project/description "T"})))
    (is (= [[:set "t" :directory "/d"] [:describe "t" nil]] (steps true {:project/name "t"} {:project/description nil :project/directory "/d"})))
    (is (= [[:delete "t"]] (steps false {:project/name "t"} nil)))
    (refused #"created in the registry" (steps true nil {}))
    (refused #"No project u" (steps true {:project/name "u"} nil))
    (refused #"server admin's to set" (steps false {:project/name "t"} {:project/test-command "rm"}))))

(deftest roles-are-written
  (let [steps (partial projects/grant-steps "t" {"ann" :admin})]
    (is (= [[:grant "t" "max" :reader]] (steps nil {:grant/user "max" :grant/role :reader})))
    (is (= [[:grant "t" "ann" :member]] (steps {:grant/user "ann"} {:grant/role :member})))
    (is (= [[:revoke "t" "ann"]] (steps {:grant/user "ann"} nil)))
    (refused #"ann holds a role in t" (steps nil {:grant/user "ann" :grant/role :reader}))
    (refused #"max holds no role in t" (steps {:grant/user "max"} nil))))

(deftest the-registry-is-written
  (let [steps (partial projects/registry-steps #{"t"})]
    (is (= [[:create {:name "n" :database "d" :description nil :admin "ann"}]] (steps nil {:project/name "n" :project/database "d" :project/admin "ann"})))
    (is (= [[:purge "t"]] (steps {:project/name "t"} nil)))
    (is (= [[:describe "t" "T"] [:restore "t"]] (steps {:project/name "t"} {:project/description "T" :project/deleted? false})))
    (is (= [] (steps {:project/name "t"} {:project/deleted? true})))
    (refused #"No project u" (steps {:project/name "u"} nil))))
