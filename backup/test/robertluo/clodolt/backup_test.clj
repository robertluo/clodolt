(ns robertluo.clodolt.backup-test
  "Backups. Makes anew databases clodolt_backup_test and its _again."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hasch.core :as hasch]
            [konserve.core :as k]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.backup :as backup]
            [robertluo.clodolt.db :as db])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.backup)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest which-point-and-which-effect
  (is (thrown-with-msg? Exception #"More than one" (backup/the-point [{:backup/id "a-1"} {:backup/id "a-2"}] "a")))
  (is (thrown-with-msg? Exception #"No backup" (backup/the-point [] "a")))
  (doseq [bad [nil [] [[:backups nil {}]] [[:backups "x" {:backup/of 1}]] [[:backups nil {:backup/of 1}] [:backups nil {:backup/of 1}]]]]
    (is (thrown-with-msg? Exception #"one effect" (backup/asked bad)))))

(deftest there-and-back
  (let [d "clodolt_backup_test", again (str d "_again"), _ (run! db/drop! [d again])
        place (str (Files/createTempDirectory "clodolt-backup" (make-array FileAttribute 0)))
        conn (clodolt/connect {:database d})
        write (fn [s] (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"] :change/description s}]
                                              [:assets nil {:change/id :x :asset/path s :asset/content (.getBytes ^String s)}]]))
        back-up (fn [] (backup/transact place [[:backups nil {:backup/of (clodolt/db conn)}]]))
        _ (write "one")
        first-one (back-up), same (back-up)
        _ (write "two")
        second-one (back-up)
        from (fn [r] (backup/source place (:backup/id (:backup r))))
        restored (clodolt/connect {:database again :from (from first-one)})]
    (is (= (:backup first-one) (:backup same)))
    (is (= [0 true] [(:copied same) (< 0 (:copied second-one) (:copied first-one))]) "only what is new")
    (is (= [(:backup second-one) (:backup first-one)] (backup/points place)))
    (is (thrown-with-msg? Exception #"is stored" (clodolt/stored (:db-after (clodolt/with (clodolt/db conn) [[:changes nil {:change/id :y :change/parents ["main"]}]])))))
    (is (thrown-with-msg? Exception #"exists" (clodolt/connect {:database again :from (from second-one)})) "never over what is there")
    (testing "what is restored is what was, sound, and a project of its own"
      (is (nil? (clodolt/unsound (clodolt/db restored))))
      (clodolt/transact restored [[:changes nil {:change/id :x :change/parents ["main"] :change/description "three"}]])
      (is (= [#{"one" "three"} #{"one" "two"}] (map #(disj (set (map :change/description (get (clodolt/pull (clodolt/db %) '{:changes ?cs}) 'cs))) "") [restored conn]))))
    (testing "what is not as it was is told"
      (db/drop! again)
      (let [bad (io/file place "bad"), {:keys [files] :as source} (from second-one)
            db-of (fn [files] (db/drop! again) (clodolt/connect {:database again :from (assoc source :files files)}))
            n (str (hasch/uuid (hasch/uuid (.getBytes "two"))) ".ksv")
            bytes (Files/readAllBytes (.toPath ^java.io.File (files n)))]
        (aset-byte bytes (dec (alength bytes)) 1)
        (io/copy bytes bad)
        (is (= [:files] (keys (clodolt/unsound (clodolt/db (db-of (assoc files n bad)))))))
        (is (nil? (clodolt/unsound (clodolt/db (db-of files)))))
        ;; its attributes: a process that has read them does not miss them
        (let [store (:store @(:conn conn)), meta-of #(str (hasch/uuid (:schema-meta-key (k/get store % nil {:sync? true}))) ".ksv")]
          (is (:log? (clodolt/unsound (clodolt/db (db-of (dissoc files (meta-of (:commit source)))))))))))))
