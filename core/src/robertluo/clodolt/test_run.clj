(ns robertluo.clodolt.test-run
  "Running a change's tests (docs/ai.md, section 6). The files of the
  change's commit are written to a run directory of their own, where the
  project's test command runs (`clojure -X:test` by default, setting
  :test-command). Its deps.edn resolves as it does in the project's own
  directory (setting :directory, where it was imported from): a relative
  :local/root naming something the run directory lacks is made absolute
  against that directory. What clojure.test printed is read for counts and
  failures.

  A run is kept by database, commit and namespaces, so a commit is not run
  twice while the server runs; two run at a time, the rest wait their turn.
  The run directory is removed once the run is over."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.view :as view]
            [sg.flybot.lasagna.collection :as coll])
  (:import (java.io File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent Semaphore TimeUnit)))

(def default-command ["clojure" "-X:test"])

(def ^:private timeout-minutes 30)
(def ^:private output-chars 20000)
(def ^:private field-chars 2000)

;; ---------------------------------------------------------------------------
;; The run directory

(defn- relative-root? [p]
  (and (string? p) (not (.isAbsolute (io/file p)))))

(defn rewrite-deps
  "deps.edn text `text`, of a project at directory `home`, as a run in
  directory `dir` reads it: each relative :local/root that `dir` lacks is
  made absolute against `home`. Answers the text, or nil when nothing
  changed."
  [text home dir]
  (let [deps (edn/read-string {:default tagged-literal} text)
        moved (volatile! false)
        deps' (walk/postwalk
               (fn [x]
                 (if (and (map? x) (relative-root? (:local/root x))
                          (not (.exists (io/file dir (:local/root x)))))
                   (do (vreset! moved true)
                       (assoc x :local/root (str (.normalize (.toPath (io/file home (:local/root x)))))))
                   x))
               deps)]
    (when @moved (pr-str deps'))))

(defn delete-tree! [^File f]
  (when (.isDirectory f) (run! delete-tree! (.listFiles f)))
  (.delete f))

(defn temp-dir ^File [prefix]
  (.toFile (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn write-run-dir!
  "A new run directory holding the files of graph `g`, its deps.edn
  resolving as in `home`."
  ^File [g home]
  (let [dir (temp-dir "clodolt-run-")
        deps (io/file dir "deps.edn")]
    (project/write-view! dir g view/default-options)
    (when (and home (.isFile deps))
      (when-let [text (rewrite-deps (slurp deps) home dir)]
        (spit deps text)))
    dir))

;; ---------------------------------------------------------------------------
;; What clojure.test printed

(defn- cut [s n]
  (when s
    (let [s (str/trimr s)]
      (if (> (count s) n) (str (subs s 0 n) "…") s))))

(defn- failure-block
  "A failure or error report: its header's groups and the lines after it."
  [ns [_ kind test-name file line] lines]
  (let [[before after] (split-with #(not (re-find #"^\s*expected: " %)) lines)
        expected (some->> (first after) (re-find #"^\s*expected: (.*)") second)
        actual (some->> (rest after)
                        (drop-while #(not (re-find #"^\s*actual: " %)))
                        seq
                        ((fn [[a & more]] (cons (second (re-find #"^\s*actual: (.*)" a)) more)))
                        (str/join "\n"))
        message (str/join "\n" (remove str/blank? before))]
    (cond-> {:test/var (if ns (str ns "/" test-name) test-name)
             :test/kind (if (= "FAIL" kind) :fail :error)
             :test/file file
             :test/line (parse-long line)}
      (seq message) (assoc :test/message (cut message field-chars))
      expected (assoc :test/expected (cut expected field-chars))
      actual (assoc :test/actual (cut actual field-chars)))))

(def ^:private header #"^(FAIL|ERROR) in \((\S+)\) \((.+?):(\d+)\)")

(defn read-report
  "What clojure.test printed, `output`, read: {:test/counts
  {:tests :assertions :failures :errors}, or nil when it printed none, and
  :test/failures, each {:test/var :test/kind :test/file :test/line
  :test/message :test/expected :test/actual}}."
  [output]
  (let [lines (str/split-lines output)
        stop? #(or (re-find header %) (re-find #"^Testing " %) (re-find #"^Ran \d+ tests" %))
        failures (loop [ls lines, ns nil, out []]
                   (if-let [[l & more] (seq ls)]
                     (if-let [[_ n] (re-find #"^Testing (\S+)" l)]
                       (recur more n out)
                       (if-let [h (re-find header l)]
                         (let [[body rest*] (split-with (complement stop?) more)]
                           (recur rest* ns (conj out (failure-block ns h body))))
                         (recur more ns out)))
                     out))
        ran (re-find #"Ran (\d+) tests containing (\d+) assertions\." output)
        failed (re-find #"(\d+) failures, (\d+) errors\." output)]
    {:test/counts (when (and ran failed)
                    {:tests (parse-long (ran 1)) :assertions (parse-long (ran 2))
                     :failures (parse-long (failed 1)) :errors (parse-long (failed 2))})
     :test/failures failures}))

;; ---------------------------------------------------------------------------
;; Runs

(defn- tail [s n] (if (> (count s) n) (str "…" (subs s (- (count s) n))) s))

(defn- run-command
  "Runs `argv` in `dir`, at most `timeout-minutes`: {:exit :output}."
  [argv ^File dir]
  (let [out (File/createTempFile "clodolt-run-" ".log")
        p (-> (ProcessBuilder. ^java.util.List argv)
              (.directory dir)
              (.redirectErrorStream true)
              (.redirectOutput out)
              (.start))
        done? (.waitFor p timeout-minutes TimeUnit/MINUTES)]
    (when-not done? (.destroyForcibly p) (.waitFor p))
    (try {:exit (if done? (.exitValue p) -1)
          :output (str (slurp out) (when-not done? (str "\nStopped after " timeout-minutes " minutes")))}
         (finally (.delete out)))))

(defn command
  "The argv of a run of `nses` (strings; all the tests when empty) with the
  project's test command `cmd`: the namespaces as -X's :nses."
  [cmd nses]
  (cond-> (vec cmd)
    (seq nses) (into [":nses" (str "[" (str/join " " nses) "]")])))

(defn- run-tests
  "Runs the tests of graph `g` (delayed) per `settings`: the run's result."
  [settings g nses]
  (let [home (:directory settings)
        dir (write-run-dir! @g home)]
    (try
      (let [{:keys [exit output]} (run-command (command (or (:test-command settings) default-command) nses) dir)
            {:test/keys [counts failures]} (read-report output)]
        (cond-> {:test/exit exit
                 :test/passed? (and (zero? exit) (or (nil? counts) (zero? (+ (:failures counts) (:errors counts)))))
                 :test/failures failures
                 :test/output (tail output output-chars)}
          counts (assoc :test/counts counts)))
      (finally (delete-tree! dir)))))

(def ^:private runs
  "Runs by [database commit namespaces]: {:started, and :finished and
  :result, promises delivered once it is over}."
  (atom {}))

(def ^:private slots (Semaphore. 2))

(defn- entity [change commit nses {:keys [started finished result]}]
  (merge {:test/change change :test/commit commit :test/namespaces nses
          :test/state (if (realized? result) :done :running)
          :test/started started}
         (when (realized? result) (assoc @result :test/finished @finished))))

(defn- start!
  "Runs the tests of `run` in the background, delivering its promises."
  [repo g nses {:keys [finished result]}]
  (future
    (let [r (try
              (.acquire slots)
              (try (run-tests (ops/settings (:conn repo)) g nses) (finally (.release slots)))
              (catch Throwable t {:test/passed? false :test/error (or (ex-message t) (str t))}))]
      (deliver finished (java.util.Date.))
      (deliver result r))))

(defn lookup
  "What `:test-runs` answers for change `change` at commit `commit` (graph
  `g`, delayed), lookup `q`: the run of its tests kept for the commit and
  :test/namespaces, or nil. With :test/run? one is started when none is
  kept; `may-run?` says whether the caller may start one. With
  :test/wait-ms, waits that long at most for the run to finish."
  [repo change commit g q may-run?]
  (let [nses (vec (sort (:test/namespaces q)))
        k [(:db repo) commit nses]
        kept (@runs k)]
    (cond
      (and (nil? kept) (:test/run? q) (not may-run?))
      (coll/error :forbidden "Running tests is for members and admins")

      (and (nil? kept) (:test/run? q) (nil? (:directory (ops/settings (:conn repo)))))
      (coll/error :not-found (str "Project " (:db repo) " has no directory to run its tests beside: "
                                  "a server admin sets :project/directory"))

      (and (nil? kept) (not (:test/run? q))) nil

      :else
      (let [run (or kept
                    (let [new {:started (java.util.Date.) :finished (promise) :result (promise)}
                          run (-> (swap! runs (fn [m] (if (m k) m (assoc (if (> (count m) 256) {} m) k new))))
                                  (get k))]
                      ;; only the request whose run was kept starts it
                      (when (identical? run new) (start! repo g nses run))
                      run))]
        (when-let [ms (:test/wait-ms q)]
          (deref (:result run) ms nil))
        (entity change commit nses run)))))
