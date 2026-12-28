(ns robertluo.clodolt.runtime.report
  "A run of a change's tests (`robertluo.clodolt.runtime.test-run`): the command,
  what it printed, and what is told of it. Pure."
  (:require [clojure.string :as str]))

(def default-command ["clojure" "-X:test"])

(def ^:private output-chars 20000)
(def ^:private field-chars 2000)

(defn command
  "The argv of a run of `nses` (strings; all the tests when empty) with the
  project's test command `cmd`: the namespaces as -X's :nses."
  [cmd nses]
  (cond-> (vec cmd)
    (seq nses) (into [":nses" (str "[" (str/join " " nses) "]")])))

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

(defn result
  "What a run that ended with `exit`, or was stopped after `minutes`, and printed
  `output` came to."
  [{:keys [exit output]} minutes]
  (let [{:test/keys [counts failures]} (read-report output)]
    (cond-> {:test/exit (or exit -1)
             :test/passed? (and (= 0 exit) (or (nil? counts) (zero? (+ (:failures counts) (:errors counts)))))
             :test/failures failures
             :test/output (tail (str output (when-not exit (str "\nStopped after " minutes " minutes"))) output-chars)}
      counts (assoc :test/counts counts))))

(defn failed "The result of a run that could not be: `t` was thrown." [t]
  {:test/passed? false :test/error (or (ex-message t) (str t))})

(defn entity
  "The run of the tests `nses` of `change`, `started` then, as it is told;
  `over` is {:finished :result} once it is."
  [{:change/keys [id commit]} nses started {:keys [finished result] :as over}]
  (merge {:test/change id :test/commit commit :test/namespaces nses :test/state (if over :done :running) :test/started started}
         (when over (assoc result :test/finished finished))))

(defn refusal
  "Why who has `role` may not start a run in project `db`, in `directory`, as
  [type message]; nil when they may."
  [db role directory]
  (cond (= :reader role) [:forbidden "Running tests is for members and admins"]
        (not directory) [:not-found (str "Project " db " has no directory to run its tests beside: a server admin sets :project/directory")]))

(defn with-run
  "`runs` with `run` kept at `k`, unless one is; few enough of them."
  [runs k run]
  (if (runs k) runs (assoc (if (> (count runs) 256) {} runs) k run)))
