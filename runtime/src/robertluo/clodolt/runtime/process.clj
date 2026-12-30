(ns robertluo.clodolt.runtime.process
  "The code of a graph, running (docs/ai.md, section 10). It is loaded into a
  JVM of its own from the graph: no source file is written. Evaluating is a
  function of the graph and the code evaluated; what is defined is defined in
  the graph and nowhere else.

  A process is kept, to be brought to the next graph by evaluating what differs
  (`robertluo.clodolt.runtime.redo`). That is only to be fast: it answers as a new one
  would, or gives way to one.

  What is no namespace is written to a directory, for `io/resource` and the
  classpath: assets, EDN files (deps.edn among them, resolved as for a run of
  the tests), data_readers.clj. A namespace's own source is no resource there.

  This runs the project's code: callers opt in."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.classpath :as classpath]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.directory :as directory]
            [robertluo.clodolt.runtime.kept :as kept]
            [robertluo.clodolt.runtime.redo :as redo]
            [robertluo.clodolt.runtime.running :as running]
            [robertluo.clodolt.runtime.turn :as turn])
  (:import (java.io File InputStreamReader OutputStreamWriter PushbackReader)
           (java.util.concurrent Executors ScheduledExecutorService Semaphore ThreadFactory TimeUnit)))

(def default-timeout-ms 120000)

(def ^:private idle-ms "How long a process is kept for what comes next." (* 10 60 1000))
(def ^:private at-once "Evaluations that run at the same time: more wait for their turn." (Semaphore. 4 true))
(def ^:private most-idle "How many are kept: each has the project's code in memory. As many as run
  at the same time." 4)

;; ---------------------------------------------------------------------------
;; A process

(def ^:private loader-ns "The loader's name in the process: not one a project has." "clodolt-loader.main")

(defn- write-loader!
  "The loader and what it goes by, lasagna's matcher among that, by the names they
  have there."
  [dir]
  (doseq [[from to] {"robertluo/clodolt/runtime/loader.clj" "main.clj"
                     "robertluo/clodolt/runtime/loader/rules.clj" "main/rules.clj"
                     "robertluo/clodolt/runtime/loader/tell.cljc" "main/tell.cljc"
                     "robertluo/clodolt/runtime/loader/pull.cljc" "main/pull.cljc"
                     "robertluo/clodolt/runtime/loader/examples.cljc" "main/examples.cljc"
                     "sg/flybot/lasagna/pattern/impl.cljc" "main/lasagna/impl.cljc"
                     "sg/flybot/lasagna/pattern/schema.cljc" "main/lasagna/schema.cljc"
                     "sg/flybot/lasagna/pattern/util.cljc" "main/lasagna/util.cljc"}]
    (directory/write-loader! dir {"robertluo.clodolt.runtime.loader" loader-ns, "sg.flybot.lasagna.pattern" (str loader-ns ".lasagna")} from to)))

(defn- stop! [{:keys [process dir work]}]
  (running/end! process dir work))

(defn- start!
  "A new process for the change at `rev` of `db`, nothing loaded: `:key` says what it is for
  (see `turn`)."
  [db rev {:keys [home base at key fresh]}]
  (let [dir (directory/write! (clodolt/files db rev (code/beside base)) home)
        work (directory/temp "clodolt-loader-")]
    (try
      (let [cp (classpath/of :clj dir {:home home :base base :at at :fresh fresh} clodolt/classpath)
            log (io/file work "log")
            _ (write-loader! work)
            process (-> (ProcessBuilder. ^java.util.List
                                         [(str (io/file (System/getProperty "java.home") "bin" "java"))
                                          "-cp" (str/join File/pathSeparator (cons (str work) cp))
                                          "clojure.main" "-m" loader-ns])
                        (.directory (directory/in dir at))
                        (.redirectError ^File log)
                        (running/process!))]
        (assoc turn/start
               :process process :dir dir :work work :log log :home home :base base :at at :key key
               :roots (classpath/roots dir at cp)
               :to (OutputStreamWriter. (.getOutputStream process) "UTF-8")
               :from (PushbackReader. (InputStreamReader. (.getInputStream process) "UTF-8"))))
      (catch Throwable t
        (running/end! dir work)
        (throw t)))))

(defn- ask!
  "What process `p` answers to `request`: that it was stopped or ended, too."
  [{:keys [^Process process ^OutputStreamWriter to from log]} request ms]
  (let [answer (future
                 (try
                   (.write to ^String (binding [*print-length* nil *print-level* nil *print-namespace-maps* false *print-meta* false] (pr-str request)))
                   (.write to "\n")
                   (.flush to)
                   (edn/read {:eof ::ended :default tagged-literal} from)
                   (catch java.io.IOException _ ::ended)))
        a (deref answer ms ::late)]
    (case a
      ::late (turn/late ms)
      ;; the code evaluated may have done that
      ::ended (do (.waitFor process 5 TimeUnit/SECONDS) (turn/ended (slurp log)))
      a)))

;; ---------------------------------------------------------------------------
;; Those kept

(def ^:private idle "The processes that wait, the last used last." (atom []))

(defn- let-go!
  "Stops the idle processes that `which`, of all of them, picks."
  [which]
  (let [[before after] (swap-vals! idle #(kept/without % (which %)))]
    (run! stop! (kept/without before after))))

(def ^:private keeper
  "Stops those not used for long."
  (delay
    (doto ^ScheduledExecutorService
          (Executors/newSingleThreadScheduledExecutor
           (reify ThreadFactory (newThread [_ r] (doto (Thread. r "clodolt-runtime-keeper") (.setDaemon true)))))
      (.scheduleWithFixedDelay (fn [] (let-go! #(kept/unused % (System/currentTimeMillis) idle-ms)))
                               1 1 TimeUnit/MINUTES))))

(defn- keep! [p]
  @keeper
  (swap! idle kept/back p (System/currentTimeMillis))
  (let-go! #(kept/surplus % most-idle)))

(defn- take!
  "An idle process that can become what `spec` asks for (`kept/fit`), out of
  those kept."
  [spec]
  (let [fit #(kept/fit % (fn [p] (.isAlive ^Process (:process p))) spec)
        [before after] (swap-vals! idle #(kept/without % (some-> (fit %) list)))]
    (some->> (first (kept/without before after)) list fit)))

;; ---------------------------------------------------------------------------
;; Evaluating

(defn- turn!
  "Has process `p` do what `q` asks of graph `g`: [answer p'] (`turn/answered`)."
  [p db rev g {:keys [ns text pattern most timeout-ms tests limit]}]
  (let [sources (code/by-path (:roots p) (clodolt/sources db rev (partial code/wanted? :clj (:roots p))))
        all (code/all-in sources ns)
        now (redo/facts g sources)
        {:keys [request restart] again :p} (turn/asked p sources now {:nses (cond ns [ns] tests (code/spaces-of tests) :else all) :ns ns :text text :pattern pattern :most most :tests tests :limit limit})]
    (if restart
      [{:restart restart} again]
      (turn/answered p sources now request (ask! p request timeout-ms)))))

(defn- attempt!
  "The answer of a turn with `p`, which is then kept, or stopped."
  [p db rev g {:keys [fresh] :as q}]
  (let [[a used] (try (turn! p db rev g q) (catch Throwable t (stop! p) (throw t)))]
    (if (and used (not fresh)) (keep! used) (stop! p))
    a))

(defn in-turn
  "`(f)`, which runs a project's code, when it is its turn."
  [f]
  (.acquire ^Semaphore at-once)
  (try (f) (finally (.release ^Semaphore at-once))))

(defn- with-process
  "The answer to `q` of a process for the change at `rev` of `db`, which is `g`:
  of one that is kept, unless `:fresh`, or a new one. `purpose` tells apart what
  processes of a change are kept for."
  [db rev g purpose {:keys [ns at fresh] :as q}]
  (let [;; :home is where a relative :local/root of its deps.edn may be
        spec {:home (:directory (clodolt/settings db)) :base (code/base g) :at at :key [(:db db) (str rev) purpose] :ns ns :fresh fresh}
        attempt (fn [p] (attempt! p db rev g q))]
    (in-turn #(let [p (when-not fresh (take! spec))
                    a (when p (attempt p))]
                (if (and a (not (:restart a)))
                  a
                  (turn/restarted (attempt (start! db rev spec)) p a))))))

(defn time-for "The ms a process has for `tests`, each of which has `limit`." [tests limit] (+ default-timeout-ms (* limit (count tests))))

(defn run-tests
  "Runs `tests` of the change at `rev` of `db`, each for `limit` ms at most:
  {:results}, of the first of them, in order, up to one that did not end; or
  {:thrown}, when the process ended. What was loaded before is used as by
  `evaluate`. They run in the directory `at` of the project, nil for its own."
  [db rev g tests {:keys [limit fresh at]}]
  (with-process db rev g :tests {:tests tests :at at :limit limit :fresh fresh :timeout-ms (time-for tests limit)}))

(defn evaluate
  "Loads the code of the change at `rev` of project value `db` and evaluates
  `code` in namespace `ns`. Without `code` it is loaded only: `ns`, or all there
  is. The process that ran the revision last is taken, if it is kept, and
  brought to what it is now. With `fresh` it is a new one, and not kept. It runs in
  the directory `at` of the project, nil for its own. Answers
  {:value :out :loaded :again}, :value printed, `:loaded` the namespaces loaded
  now, `:again` the definitions evaluated again. With `pattern`, text, :value is what
  its variables take of the value. In place of :value

    :too-big  {:value :out}, the shape of what is, printed: `code` did run. It is
              longer than `most-chars`, `tell/answer-chars` unless said
    :unmatched {:message :path :found}, where the value is not as `pattern` says
    :failed   [{:name :id :kind :line :message :type}], definitions that do
              not load
    :refused  why `code` is not evaluated: it would define something
    :thrown   {:message :type :data :at [{:name :id :line}]}, `:at` the
              definitions it was thrown through

  and with `:restarted`, why the process kept could not be used."
  [db rev {:keys [ns at pattern most-chars timeout-ms fresh] text :code :or {timeout-ms default-timeout-ms}}]
  (with-process db rev (clodolt/graph db rev) :evals {:ns ns :at at :text text :pattern pattern :most most-chars :timeout-ms timeout-ms :fresh fresh}))
