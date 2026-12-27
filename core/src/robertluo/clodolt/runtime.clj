(ns robertluo.clodolt.runtime
  "The code of a graph, running (docs/ai.md, section 10). It is loaded into a
  JVM of its own from the graph: no source file is written. Evaluating is a
  function of the graph and the code evaluated; what is defined is defined in
  the graph and nowhere else.

  A process is kept, to be brought to the next graph by evaluating what differs
  (`robertluo.clodolt.redo`). That is only to be fast: it answers as a new one
  would, or gives way to one.

  What is no namespace is written to a directory, for `io/resource` and the
  classpath: assets, EDN files (deps.edn among them, resolved as for a run of
  the tests), data_readers.clj. A namespace's own source is no resource there.

  This runs the project's code: callers opt in."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [datahike.blob :as blob]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.redo :as redo]
            [robertluo.clodolt.test-run :as test-run]
            [robertluo.clodolt.view :as view])
  (:import (java.io File InputStreamReader OutputStreamWriter PushbackReader)
           (java.util.concurrent Executors ScheduledExecutorService Semaphore ThreadFactory TimeUnit)))

(def default-timeout-ms 120000)

(def ^:private idle-ms "How long a process is kept for what comes next." (* 10 60 1000))
(def ^:private at-once "Evaluations that run at the same time: more wait for their turn." (Semaphore. 4 true))
(def ^:private most-idle "How many are kept: each has the project's code in memory." 3)

;; ---------------------------------------------------------------------------
;; The code

(defn- unit-name [g {:keys [var ns file]}]
  (let [ns-name #(get-in g [:namespaces % :name])
        v (get-in g [:vars var])]
    (cond v (str (ns-name (:ns v)) "/" (:name v))
          ns (ns-name ns)
          :else (str (ns-name (get-in g [:files file :ns])) " (top level)"))))

(def ^:private layouts "How texts of units are laid out, those of the last few graphs: laying out is what takes long."
  (atom {}))

(defn- laid-out [g unit]
  (let [[text layout] (view/unit-layout g unit)]
    (or (@layouts text)
        (let [t (layout)]
          (swap! layouts #(assoc (if (> (count %) 20000) {} %) text t))
          t))))

(defn- unit-code [g conflicted uid]
  (let [u (get-in g [:units uid])
        nm (unit-name g u)]
    (cond-> {:id uid :name nm :kind (:kind u)}
      (conflicted uid) (assoc :refused "It is in conflict: resolve that first")
      (not (conflicted uid)) (assoc :text (laid-out g u)))))

(defn code
  "The namespaces of graph `g` found under `roots` (directories, as paths in
  the project), as `load` asks for them: {\"/a/util\" {:ns :file :units}}. Of
  a .clj and a .cljc file for one, the .clj, as Clojure does."
  [g roots]
  (let [conflicted (into #{} (keep :unit) (vals (:conflicts g)))
        roots (sort-by (comp - count) roots)]
    (->> (for [{:keys [path ns units]} (sort-by :path #(compare %2 %1) (vals (:files g)))
               :when (and ns (re-find #"\.cljc?$" path))
               :let [root (some #(when (str/starts-with? path (str % "/")) %) roots)]
               :when root]
           [(subs path (inc (count root))) ns units])
         (pmap (fn [[file ns units]]
                 [(str "/" (str/replace file #"\.cljc?$" ""))
                  {:ns (get-in g [:namespaces ns :name]) :file file
                   :units (mapv (partial unit-code g conflicted) units)}]))
         (into {}))))

;; ---------------------------------------------------------------------------
;; The directory and the classpath

(defn- without-namespaces [g]
  (update g :files #(into {} (remove (comp :ns val)) %)))

(defn- base
  "What of graph `g` is no namespace, as a value: a process is of one."
  [g]
  [(into {} (for [{:keys [path units]} (vals (:files (without-namespaces g)))]
              [path (mapv #(view/unit-text g (get-in g [:units %])) units)]))
   (into {} (for [[path {:keys [content executable?]}] (:assets g)]
              [path [(boolean executable?) (blob/blob-id content)]]))])

(def ^:private classpaths "The last few, by what they were made of." (atom {}))

(defn- classpath
  "The classpath of the project in `dir`, a run directory for `home`, as known
  from the last time its deps.edn files read as they do, unless `fresh`."
  [^File dir home base fresh]
  (let [key [home (into {} (filter #(str/ends-with? (key %) "deps.edn")) (first base))]
        places (sort-by (comp - count) (distinct [(str dir) (.getCanonicalPath dir)]))
        here #(str/replace % "<dir>" (first places))]
    (or (when-not fresh (some->> (@classpaths key) (mapv here)))
        (when-let [cp (project/classpath dir)]
          (swap! classpaths #(assoc (if (> (count %) 16) {} %) key
                                    (mapv (fn [e] (reduce (fn [e p] (str/replace e p "<dir>")) e places)) cp)))
          cp)
        (throw (ex-info "The project has no deps.edn to run its code by" {:type :not-found})))))

(defn- roots
  "The entries of `classpath` that are of the project, in `dir`, as paths in it."
  [^File dir classpath]
  (let [top (.toPath (.getCanonicalFile dir))]
    (for [e classpath
          :let [f (io/file e)
                p (.toPath (.getCanonicalFile (if (.isAbsolute f) f (io/file dir e))))]
          :when (and (.startsWith p top) (not= p top))]
      (str (.relativize top p)))))

;; ---------------------------------------------------------------------------
;; A process

(def ^:private loader-ns "The loader's name in the process: not one a project has." "clodolt-loader.main")

(defn- write-loader! [^File dir]
  (let [f (io/file dir "clodolt_loader/main.clj")]
    (io/make-parents f)
    (spit f (str/replace-first (slurp (io/resource "robertluo/clodolt/loader.clj")) "robertluo.clodolt.loader" loader-ns))))

(defn- stop! [{:keys [^Process process dir work]}]
  (.destroyForcibly process)
  (.waitFor process 5 TimeUnit/SECONDS)
  (run! test-run/delete-tree! [dir work]))

(defn- start!
  "A new process for graph `g`, nothing loaded: `:key` says what it is for,
  `:held` what it has loaded (see `redo/plan`), `:sent` the code it was told."
  [g {:keys [home base key fresh]}]
  (let [dir (test-run/write-run-dir! (without-namespaces g) home)
        work (test-run/temp-dir "clodolt-loader-")]
    (try
      (let [cp (classpath dir home base fresh)
            log (io/file work "log")
            _ (write-loader! work)
            process (-> (ProcessBuilder. ^java.util.List
                                         [(str (io/file (System/getProperty "java.home") "bin" "java"))
                                          "-cp" (str/join File/pathSeparator (cons (str work) cp))
                                          "clojure.main" "-m" loader-ns])
                        (.directory dir)
                        (.redirectError ^File log)
                        (.start))]
        {:process process :dir dir :work work :log log :home home :base base :key key
         :roots (vec (roots dir cp)) :sent {} :held {:units {} :spaces {} :loaded #{}}
         :to (OutputStreamWriter. (.getOutputStream process) "UTF-8")
         :from (PushbackReader. (InputStreamReader. (.getInputStream process) "UTF-8"))})
      (catch Throwable t
        (run! test-run/delete-tree! [dir work])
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
      ::late {:ended true :thrown {:message (str "Stopped after " ms " ms") :type "timeout" :at []}}
      ;; the code evaluated may have done that
      ::ended (do (.waitFor process 5 TimeUnit/SECONDS)
                  {:ended true
                   :thrown {:message (str/trim (str "The process ended without an answer. " (let [s (slurp log)] (subs s (max 0 (- (count s) 2000))))))
                            :type "ended" :at []}})
      a)))

;; ---------------------------------------------------------------------------
;; Those kept

(def ^:private idle "The processes that wait, the last used last." (atom []))

(defn- let-go!
  "Stops the idle processes that `which`, of all of them, picks."
  [which]
  (let [[before after] (swap-vals! idle #(let [out (set (map :process (which %)))] (into [] (remove (comp out :process)) %)))
        kept (into #{} (map :process) after)]
    (run! stop! (remove (comp kept :process) before))))

(def ^:private keeper
  "Stops those not used for long, and at the end all."
  (delay
    (.addShutdownHook (Runtime/getRuntime) (Thread. #(let-go! identity)))
    (doto ^ScheduledExecutorService
          (Executors/newSingleThreadScheduledExecutor
           (reify ThreadFactory (newThread [_ r] (doto (Thread. r "clodolt-runtime-keeper") (.setDaemon true)))))
      (.scheduleWithFixedDelay (fn [] (let [now (System/currentTimeMillis)] (let-go! (fn [ps] (filter #(> (- now (:used %)) idle-ms) ps)))))
                               1 1 TimeUnit/MINUTES))))

(defn- keep! [p]
  @keeper
  (swap! idle conj (assoc p :used (System/currentTimeMillis)))
  (let-go! #(drop-last most-idle %)))

(defn- take!
  "An idle process that can become what is asked for, out of those kept: one
  for the same `key` first, and namespace, else the last used."
  [{:keys [home base key ns]}]
  (let [fit (fn [ps] (let [ps (filter #(and (= (first key) (first (:key %))) (= home (:home %)) (.isAlive ^Process (:process %)) (= base (:base %))) ps)]
                       (last (sort-by #(if (= key (:key %)) (if (= ns (:ns %)) 2 1) 0) ps))))
        [before _] (swap-vals! idle (fn [ps] (let [p (fit ps)] (into [] (remove #(identical? p %)) ps))))]
    (some-> (fit before) (assoc :was (:key (fit before)) :key key))))

;; ---------------------------------------------------------------------------
;; Evaluating

(defn- spoiled?
  "Whether a namespace that failed to load may have left something of it."
  [now held {:keys [failed]}]
  (some (fn [{:keys [id]}]
          (let [n (get-in now [:units id :ns])]
            (and n (not ((:loaded held) n)) (some #(seq (get-in now [:units % :marks])) (get-in now [:spaces n :order])))))
        failed))

(defn- run-in!
  "Has process `p` do `asked` on the code `sources`, of which `now` are the
  facts: [answer p], `p` nil when it is not to be used again. The answer is
  {:restart why} when it takes a new process."
  [p sources now {:keys [nses ns text timeout-ms]}]
  (let [{:keys [restart] :as plan} (redo/plan (:held p) now)
        ;; what the text names in full is loaded too
        asked (into (set nses) (filter #(and text (str/includes? text (str % "/")))) (keys (:spaces now)))
        stranger (redo/stranger (:held p) now asked)
        sent (:sent p)]
    (if (or restart stranger)
      ;; as it was, it may still serve what it is for
      [{:restart (or restart (str stranger " is loaded, which " ns " does not ask for"))}
       (when (or stranger (not= (:was p) (:key p))) (assoc p :key (:was p)))]
      (let [code (into (into {} (for [k (keys sent) :when (not (sources k))] [k nil]))
                       (remove (fn [[k c]] (= c (sent k)))) sources)
            a (ask! p (assoc plan :code code :nses nses :ns ns :text text
                             :needs (update-vals (:spaces now) :needs))
                    timeout-ms)]
        (cond
          (:ended a) [(dissoc a :ended) nil]
          (:restart a) [a nil]
          :else (let [held (redo/after (:held p) now {:again (:again plan) :loaded (:loaded a) :done (:done a)})]
                  [(-> (dissoc a :busy :done)
                       (assoc :again (mapv #(get-in now [:units % :name]) (:done a))))
                   (when-not (or (:busy a) (spoiled? now held a))
                     (assoc p :held held :sent sources :ns ns))]))))))

(defn key-of
  "The key (see `evaluate`) of revision `rev` of the project at `conn`."
  [conn rev]
  [(get-in @conn [:config :store]) (str rev)])

(defn evaluate
  "Loads the code of graph `g` and evaluates `code` in namespace `ns`. Without
  `code` it is loaded only: `ns`, or all there is. `home` is the project's
  directory, where a relative :local/root its deps.edn names may be; `key`,
  [project revision], says what `g` is a state of: the process that ran the last one is taken, if it is
  kept, and brought to `g`. With `fresh` it is a new one, and not kept. Answers
  {:value :out :loaded :again}, :value printed, `:loaded` the namespaces loaded
  now, `:again` the definitions evaluated again; in place of :value

    :failed   [{:name :id :kind :line :message :type}], definitions that do
              not load
    :refused  why `code` is not evaluated: it would define something
    :thrown   {:message :type :data :at [{:name :id :line}]}, `:at` the
              definitions it was thrown through

  and with `:restarted`, why the process kept could not be used."
  [g home key {:keys [ns code timeout-ms fresh] :or {timeout-ms default-timeout-ms}}]
  (when (and code (not ns)) (throw (ex-info "Code is evaluated in a namespace: give :ns" {:type :invalid-mutation})))
  (let [spec {:home home :base (base g) :key key :ns ns :fresh fresh}
        attempt (fn [p]
                  (let [used (volatile! nil)]
                    (try
                      (let [sources (robertluo.clodolt.runtime/code g (:roots p))
                            all (sort (map :ns (vals sources)))]
                        (when (and ns (not (some #{ns} all)))
                          (throw (ex-info (str "No namespace " ns " on the project's classpath") {:type :not-found})))
                        (let [[a p] (run-in! p sources (redo/facts g sources)
                                             {:nses (if ns [ns] all) :ns ns :text code :timeout-ms timeout-ms})]
                          (vreset! used p)
                          a))
                      ;; one that was found not to do is `used` as it was
                      (finally (if (and @used (not fresh)) (keep! @used) (stop! p))))))]
    (.acquire ^Semaphore at-once)
    (try
      (let [p (when-not fresh (take! spec))
            a (when p (attempt p))]
        (if (and a (not (:restart a)))
          a
          (cond-> (attempt (start! g spec))
            (and (:restart a) (= key (:was p))) (assoc :restarted (:restart a)))))
      (finally (.release ^Semaphore at-once)))))
