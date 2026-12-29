(ns robertluo.clodolt.runtime.test-run
  "Running a change's tests (docs/ai.md, section 6). The files of the
  change's commit are written to a run directory of their own, where the
  project's test command runs (`clojure -X:test` by default, setting
  :test-command). Its deps.edn resolves as it does in the project's own
  directory (setting :directory, where it was imported from): a relative
  :local/root naming something the run directory lacks is made absolute
  against that directory. What is told of a run is `report`'s.

  A run is kept by database, commit and namespaces, so a commit is not run
  twice while the server runs; two run at a time, the rest wait their turn.
  The run directory is removed once the run is over."
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.directory :as directory]
            [robertluo.clodolt.runtime.report :as report]
            [robertluo.clodolt.runtime.running :as running])
  (:import (java.io File)
           (java.util.concurrent Semaphore TimeUnit)))

(def ^:private timeout-minutes 30)

(defn- run-command
  "Runs `argv` in `dir`, at most `timeout-minutes`: {:exit :output}, no :exit when
  it was stopped."
  [argv ^File dir]
  (let [out (File/createTempFile "clodolt-run-" ".log")
        p (-> (ProcessBuilder. ^java.util.List (running/bound argv))
              (.directory dir)
              (.redirectErrorStream true)
              (.redirectOutput out)
              (running/process!))
        done? (try (.waitFor p timeout-minutes TimeUnit/MINUTES) (finally (running/end! p)))]
    (try {:exit (when done? (.exitValue p)) :output (slurp out)}
         (finally (.delete out)))))

(defn- run-tests
  "Runs the tests of the change at `rev` of `db`: the run's result."
  [db rev nses]
  (let [{:keys [directory test-command]} (clodolt/settings db)
        dir (directory/write! (clodolt/files db rev) directory)]
    (try (report/result (run-command (report/command (or test-command report/default-command) nses) dir) timeout-minutes)
         (finally (running/end! dir)))))

(def ^:private runs
  "Runs by [database commit namespaces]: {:started :over}, a promise of
  {:finished :result} delivered once it is over."
  (atom {}))

(def ^:private slots (Semaphore. 2))

(defn- start!
  "Runs the tests in the background, delivering `over`."
  [db rev nses over]
  (future
    (let [r (try
              (.acquire slots)
              (try (run-tests db rev nses) (finally (.release slots)))
              (catch Throwable t (report/failed t)))]
      (deliver over {:finished (java.util.Date.) :result r}))))

(defn- started
  "The run kept at `k`: one started now, unless another request was first."
  [k db rev nses]
  (when-let [[type message] (report/refusal (:db db) (clodolt/role db) (:directory (clodolt/settings db)))]
    (throw (ex-info message {:type type})))
  (let [new {:started (java.util.Date.) :over (promise)}
        run (get (swap! runs report/with-run k new) k)]
    (when (identical? run new) (start! db rev nses (:over run)))
    run))

(defn lookup
  "What `:test-runs` answers for query `q` on project value `db`: the run of the
  change's tests kept for its commit and :test/namespaces, or nil. With
  :test/run? one is started when none is kept, for who may. With
  :test/wait-ms, waits that long at most for the run to finish."
  [db q]
  (when-let [{:change/keys [id commit] :as change} ('c (clodolt/pull db {:changes {(select-keys q [:change/id]) '?c}}))]
    (let [nses (vec (sort (:test/namespaces q)))
          k [(:db db) commit nses]]
      (when-let [{:keys [over] at :started} (or (@runs k) (when (:test/run? q) (started k db id nses)))]
        (report/entity change nses at (deref over (:test/wait-ms q 0) nil))))))
