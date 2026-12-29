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
  (doseq [bad [nil [] [[:backups nil {}]] [[:backups "x" {:backup/of 1}]] [[:backups nil {:backup/of 1 :backup/id "a"}]] [[:backups nil {:backup/from 1}]] [[:backups nil {:backup/of 1}] [:backups nil {:backup/of 1}]]]]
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
    (is (thrown-with-msg? Exception #"already" (clodolt/connect {:database again :from (from second-one)})) "never over what is there")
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

(deftest a-server-there-and-back
  (let [d "clodolt_backup_test", reg (str d "_registry"), again (str d "_again")
        dbs [reg (str d "_p") (str d "_gone")]
        _ (run! db/drop! (conj dbs again d))
        place (str (Files/createTempDirectory "clodolt-backup" (make-array FileAttribute 0)))
        ann {:user/name "ann" :user/email "a@x"}, max-too (assoc ann :user/name "max")
        server (clodolt/connect {:registry reg :user ann :founder? true})
        made (fn [n] (clodolt/transact server [[:registry nil {:project/name n :project/database (str d "_" n)}]]))
        _ (run! made ["p" "gone"])
        conn (clodolt/connect {:project "p" :registry server :user ann})
        _ (clodolt/transact conn [[:grants nil {:grant/user "max" :grant/role :reader}]])
        _ (clodolt/transact (clodolt/connect {:project "gone" :registry server :user ann}) [[:project {:project/name "gone"} nil]])
        _ (clodolt/connect {:database d})
        back-up (fn [] (backup/transact place [[:backups nil {:backup/of server}]]))
        told (fn [server] (set (map (juxt :project/name :project/deleted?) (get (clodolt/pull server '{:registry ?ps}) 'ps))))
        before (told server)
        {{:backup/keys [id]} :backup} (back-up)]
    (is (= 0 (:copied (back-up))))
    (is (some #{d} (:besides (clodolt/stored server))) "what is in no project is told of")
    (is (thrown-with-msg? Exception #"admin" (clodolt/stored (clodolt/connect {:registry reg :user max-too}))))
    (is (nil? (clodolt/unsound (backup/source place id))) "nothing need be restored to look")
    (let [p (str d "_p"), {{{:keys [commit]} p} :projects :as from} (backup/source place id)
          with (fn [f] (clodolt/unsound (update-in from [:projects p :files] f)))]
      (is (= {p {:log? true}} (with #(select-keys % [(str (hasch/uuid commit) ".ksv")]))) "its commits cannot be read")
      (is (= {p {:log? true}} (with empty)) "nor what says where they are"))
    (is (thrown-with-msg? Exception #"already" (clodolt/connect {:registry reg :from (backup/source place id)})))
    (testing "one project of it"
      (clodolt/connect {:database again :from (backup/source place id "p")})
      (is (nil? (clodolt/unsound (clodolt/db (clodolt/connect {:database again}))))))
    (testing "all of it"
      (run! db/drop! dbs)
      (is (thrown? Exception (clodolt/connect {:registry reg :from (assoc-in (backup/source place id) [:projects (str d "_p") :files] {})})))
      (is (empty? (filter (set dbs) (db/databases))) "all or nothing")
      (let [server (clodolt/connect {:registry reg :user ann :from (backup/source place id)})]
        (is (= before (told server)))
        (is (= :reader (clodolt/role (clodolt/connect {:project "p" :registry server :user max-too}))) "with who may do what")))))

(deftest when-one-is-made
  (let [run (fn [at-most seen] (second (reduce (fn [[state made] [ms now]]
                                                 (let [{:keys [due?] :as s} (backup/look state now ms at-most)]
                                                   (if due? [{:done now} (conj made [ms now])] [s made])))
                                               [{} []] (map-indexed vector seen))))]
    (is (= [[1 :a] [5 :c]] (run 60 [:a :a :a :b :c :c :c :c])) "once it pauses, and never twice")
    (is (= [[3 3] [7 7]] (run 3 (range 9))) "however long work goes on")
    (is (= [[1 :a]] (run 60 [:a :a :b :a :a])) "as it was at the last one, again")))

(deftest by-itself
  (let [reg "clodolt_backup_test_kept", _ (run! db/drop! [reg (str reg "_p")])
        place (str (Files/createTempDirectory "clodolt-backup" (make-array FileAttribute 0)))
        server (clodolt/connect {:registry reg :founder? true})
        told (java.util.concurrent.LinkedBlockingQueue.)
        next-told #(.poll told 20 java.util.concurrent.TimeUnit/SECONDS)
        _ (is (thrown-with-msg? Exception #"not there" (backup/keep-up server (str place "/nope") {})))
        end (backup/keep-up server place {:every-ms 50 :tell #(.put told %)})]
    (try
      (is (= {} (:backup/projects (:backup (next-told)))))
      (clodolt/transact server [[:registry nil {:project/name "p" :project/database (str reg "_p")}]])
      (is (= [(str reg "_p")] (keys (:backup/projects (:backup (next-told))))))
      (.renameTo (io/file place) (io/file (str place "-away")))
      (is (re-find #"not there" (:failed (next-told))))
      (is (not (.exists (io/file place))) "nothing is made in place of a disk that is away")
      (finally (end)))
    (is (nil? (.poll told)) "told once")))

(deftest elsewhere
  (let [d "clodolt_backup_test_sent", there "clodolt_backup_test_there", again (str d "_again")
        _ (run! db/drop! [d there again])
        temp #(str (Files/createTempDirectory "clodolt-backup" (make-array FileAttribute 0)))
        dir (temp), here (temp), ann {:user/name "ann" :user/email "a@x"}
        place (clodolt/connect {:registry there :user ann :founder? true :server-collections (backup/collections dir)})
        conn (clodolt/connect {:database d})
        _ (clodolt/transact conn [[:changes nil {:change/id :x :change/parents ["main"] :change/description "sent"}]])
        back-up (fn [] (backup/transact place [[:backups nil {:backup/of (clodolt/db conn)}]]))
        {:keys [backup copied]} (back-up)
        bring (fn [] (backup/transact here [[:backups nil {:backup/from place :backup/id (:backup/id backup)}]]))]
    (is (< 0 copied))
    (is (= {:backup backup :copied 0} (back-up)))
    (is (= [backup] (backup/points place) (backup/points dir)) "as if it were here")
    (is (thrown-with-msg? Exception #"directory first" (backup/source place (:backup/id backup))))
    (is (= {:backup backup :copied copied} (bring)))
    (is (= {:backup backup :copied 0} (bring)))
    (is (nil? (clodolt/unsound (clodolt/db (clodolt/connect {:database again :from (backup/source here (:backup/id backup))})))))
    (testing "what is refused"
      (doseq [server [(clodolt/connect {:registry there :user ann})
                      (clodolt/connect {:registry there :user (assoc ann :user/name "max") :server-collections (backup/collections dir)})]]
        (is (thrown-with-msg? Exception #"takes no backups" (backup/points server))))
      (let [store (:backup/store backup)
            errors (fn [k v] (:errors (clodolt/pull place {k {[nil v] '?r}})))]
        (is (seq (errors :backup-files {:backup/store store :backup/files {"../../x" (byte-array 1)}})) "a name that leads elsewhere")
        (is (seq (errors :backups (assoc backup :backup/id "../x-20260101-000000-000")))))
      (.renameTo (io/file dir) (io/file (str dir "-away")))
      (is (thrown-with-msg? Exception #"not there" (back-up)))
      (is (not (.exists (io/file dir)))))))
