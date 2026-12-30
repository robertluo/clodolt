(ns robertluo.clodolt.runtime
  "Running a project's code, on this machine: `eval` in a change, and what a
  server is given to offer that and the runs of tests (docs/ai.md, sections 6
  and 10). It is a component of its own, and core knows nothing of it: a server
  made without `collections` runs no code."
  (:refer-clojure :exclude [eval])
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.babashka :as babashka]
            [robertluo.clodolt.runtime.clojurescript :as clojurescript]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.kept-results :as kept-results]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.results :as results]
            [robertluo.clodolt.runtime.shape :as shape]
            [robertluo.clodolt.runtime.test-run :as test-run]))

(defn- may-run! [db]
  (when (or (:directory db) (= :reader (clodolt/role db)))
    (throw (ex-info "Running code is for members and admins of a project" {:type :forbidden}))))

(def ^:private platforms "What evaluates code, by platform." 
  {:clj process/evaluate
   :bb (fn [db rev opts] (process/in-turn #(babashka/evaluate db rev opts)))
   :cljs (fn [db rev opts] (process/in-turn #(clojurescript/evaluate db rev opts)))})

(defn eval
  "Runs the code of the change at `rev` of project value `db`: evaluates `:code`,
  text, in namespace `:ns` of it, in a process that loads what that takes from
  the graph.

    (eval db change {:ns \"a.util\" :code \"(helper 3)\"})
    => {:value \"4\" :out \"\" :loaded [\"a.util\"] :again []}

  `:value` is the whole value, printed. One that is too big is not told, nor a part of
  it: `:too-big` {:value} has its shape in place of that. The code did run; ask for
  what is wanted of it, by a function of the value in `:code`, or by `:pattern`, text,
  lasagna's: then `:value` is a map of what its variables took, or `:unmatched`
  {:message :path :found} where the value is not as it says. Nothing is held between
  calls, so the code runs again for it. What was printed is `:out`, alike whole or not
  at all, `:too-big` {:out} saying so: what is wanted of it is a value. Too big is what
  is longer than 4,000 characters, or than `:most-chars`, for a program that wants more.

    (eval db change {:ns \"a.util\" :code \"(report)\"})
    => {:too-big {:value \"{:owners [:vector 214 {:name :string}]}\"} …}
    (eval db change {:ns \"a.util\" :code \"(report)\" :pattern \"{:owners [(?_ :skip 40) (?more* :take 9) ?_*]}\"})
    => {:value \"{more (…)}\" …}

  Nothing is defined by it: code that would is `:refused`, for what is
  defined is defined in the graph. In place of `:value` it may also answer
  `:failed`, the definitions that do not load, or `:thrown`, what was thrown
  and the definitions it came through. Without `:code` it only loads: `:ns`,
  or without that all namespaces, so whether the change compiles. It gives up
  after `:timeout-ms`.

  It runs by the deps.edn nearest to the file of `:ns`, and in the directory of that,
  as tests do. Without `:ns` that is the project's own: a namespace not on the
  classpath of that is not loaded.

  The process is kept for the next call, and brought to the code of that by
  evaluating `:again` what differs. It answers as a new one would: what an
  evaluation did to vars and the atoms in them is put back, and where nothing
  less is safe a new one is started, `:restarted` saying why. With `:fresh`
  true it is a new one. What evaluated code does elsewhere, to files or to the
  state of libraries, is not undone in one that is kept.

  `:platform` is what runs it, and is answered: `:clj`, Clojure on the JVM, unless
  said; `:bb`, babashka; or `:cljs`, ClojureScript in Node. Of a reader conditional
  the branch of that is taken. The latter two take a new process each time.
  Babashka goes by bb.edn, where it has :paths or :deps, or else by deps.edn.
  ClojureScript is the one the project depends on; a value that is a promise is
  waited for, and code for a page, which Node has none of, does not load.

  A project elsewhere is not run, nor a directory; and a reader may not."
  [db rev opts]
  (may-run! db)
  (let [{:keys [platform ns] :as opts} (shape/checked opts (set (keys platforms)))
        at (code/evaluated-in platform (clodolt/graph db rev) ns)]
    (assoc ((platforms platform) db rev (assoc opts :at at)) :platform platform)))

(defn- facts
  "What there is to know of the change at `rev` before its tests are run."
  [db rev]
  (let [files (clodolt/files db rev results/deps-file?)]
    {:tests (clodolt/tests db rev)
     :unpinned (into {} (map (juxt identity #(results/unpinned % files))) [:clj :bb :cljs])}))

(def ^:private runners
  "What runs tests, by platform: `:run` calls what it is given last with what answers for
  some of them. `:version` is part of its name where results are kept; nil for none."
  {:clj {:version #(System/getProperty "java.version") :run (fn [db rev g opts f] (f #(process/run-tests db rev g % opts)))}
   :bb {:version babashka/version :run (fn [& more] (process/in-turn #(apply babashka/run-tests more)))}
   :cljs {:version clojurescript/version :run (fn [& more] (process/in-turn #(apply clojurescript/run-tests more)))}})

(def ^:private known-facts "Those of the last few commits." (atom {}))

(defn- facts-at
  "`facts` of a `change`: once for its commit, as whoever looks asks again."
  [db {:change/keys [id commit]}]
  (let [k [(:db db) commit]]
    (or (@known-facts k)
        (get (swap! known-facts code/remember k (facts db id)) k))))

(defn- results-of [db rev {:keys [tests unpinned]} {:keys [limit-ms fresh run?] :or {limit-ms 60000 run? true} :as opts}]
  (when run? (may-run! db))
  (let [tests (results/asked tests opts)
        g (clodolt/graph db rev)
        paths (map :path (vals (:files g)))
        by-platform (select-keys (group-by :platform tests) (keys runners))
        versions (into {} (map (fn [p] [p ((:version (runners p)))])) (keys by-platform))
        known (into {} (mapcat (fn [[p ts]] (kept-results/known (versions p) (distinct (map :key ts))))) by-platform)
        plan (results/sorted-out tests known opts)
        run (fn [[[platform directory] ts]]
              (let [opts {:tests ts :limit limit-ms :fresh fresh :at (code/runs-in platform paths directory)}
                    all-told #(results/all-told % ts)]
                (if (versions platform) ((:run (runners platform)) db rev g opts all-told) (all-told (partial results/no-runner platform)))))
        ran (into [] (mapcat run) (results/batches (:run plan)))]
    (run! (fn [[p rs]] (kept-results/keep! (versions p) rs)) (results/to-keep ran unpinned))
    (results/answer plan ran unpinned (clodolt/platforms-ignored db rev))))

(defn test-results
  "What the tests of the change at `rev` of project value `db` come to
  (`robertluo.clodolt/tests`): each `deftest`, and the examples of each definition
  that gives some. What is known of the code a test reaches is not run again.

    (test-results db change {})
    => {:passed? false
        :tests [{:in :name :file :platform :clj :kept? true :passed? true :assertions 3 :failures []}
                {:in :name :file :platform :clj :examples? true :kept? false :passed? false :assertions 2
                 :failures [{:arguments \"[3]\" :expected \"2\" :actual \"3/2\"}]}]
        :left [{:in :name :file :platform :impure}]}

  `:only` is the names of those asked for, where not all. The tests that ask the
  world are `:left`, `:impure` saying by what, unless `:impure` is true; their
  results are not kept. Mind that no `:jvm-opts` of the project hold there. With
  `:fresh` true all are run, in a new process; with `:run?` false none is, and those
  not known are `:unknown`: that a reader may ask, too.

  Each runs on every platform the project says it is for (`:platforms`), or only on
  `:platform`: on the JVM, in babashka, `bb` of the PATH, and ClojureScript in Node,
  `node` of the PATH. `:nowhere` are those of no platform it is for: of a .cljs
  file, say, where it does not say that it is for ClojureScript. `:ignored` are platforms it says it
  is for that nothing runs on here, as `:cljr`: that is no failure.

  A failure of examples is {:arguments :expected}, with :actual, or :thrown, and
  :path and :found, where in it what differs is; `:threw` are the calls that threw
  as expected. One of a `deftest` is {:message :expected :line}, with :actual or
  :thrown. In place of failures a test may have `:failed`, the definition that does
  not load; `:late`, the ms it was given (`:limit-ms`, 60,000 unless said); or
  `:ended`, that the process ended with it. `:seed` is what trials were made up
  from, `:out` what was printed. `:unpinned` are libraries that may change with
  nothing in the project saying so: with any, no result is kept.

  A project elsewhere is not run, nor a directory; and a reader may not."
  [db rev opts]
  (results-of db rev (facts db rev) (shape/results-checked opts)))

;; ---------------------------------------------------------------------------
;; What a server offers

(def evaluation "What `:evals` answers." shape/evaluation)
(def tests-run "What `:test-runs` answers." shape/tests-run)

(def results "What `:test-results` answers." shape/results)

(defn- change-of [db q] ('c (clodolt/pull db {:changes {(select-keys q [:change/id]) '?c}})))

(defn- evaluated [db q]
  (when-let [{:change/keys [id] :as change} (change-of db q)]
    (shape/evaluated change (eval db id (shape/options q)))))

(defn- resulted [db q]
  (when-let [{:change/keys [id] :as change} (change-of db q)]
    (shape/resulted change (results-of db id (facts-at db change) (shape/results-options q)))))

(def collections
  "`:evals`, `:test-results` and `:test-runs`, for `robertluo.clodolt/connect` to a server."
  {:evals {:schema [:map-of shape/evaluation-asked [:maybe evaluation]]
           :read evaluated}
   :test-results {:schema [:map-of shape/results-asked [:maybe results]]
                  :read resulted
                  :follows-code? true}
   :test-runs {:schema [:map-of shape/tests-asked [:maybe tests-run]]
               :read test-run/lookup
               :follows-code? true}})
