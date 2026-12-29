(ns robertluo.clodolt.runtime.running
  "What there is of this process outside it, processes and the directories they run
  in: ended with it, whatever they are doing then."
  (:import (java.lang ProcessHandle)
           (java.util.concurrent TimeUnit)))

(defn begun
  "`running`, [thing end] in the order they began, with `thing` too; nil, when all
  was ended, stays nil."
  {:examples {[[] :a :end] [[:a :end]], [[[:a :end]] :b :stop] [[:a :end] [:b :stop]], [nil :a :end] nil}}
  [running thing end]
  (some-> running (conj [thing end])))

(defn ended
  "`running` without `things`."
  {:examples {[[[:a :end] [:b :end] [:c :end]] [:a :c]] [[:b :end]], [[[:a :end]] [:b]] [[:a :end]], [nil [:a]] nil}}
  [running things]
  (some->> running (filterv (comp not (set things) first))))

(defn to-end
  "What of `running`, all or `things`, is to be ended, the last begun first: a process
  before the directory it runs in."
  {:examples {[[[:dir 1] [:process 2] [:other 3]] [:dir :process]] [[:process 2] [:dir 1]]
              [[[:dir 1] [:process 2]]] [[:process 2] [:dir 1]], [nil [:a]] [], [nil] []}}
  ([running] (vec (rseq (or running []))))
  ([running things] (filterv (comp (set things) first) (to-end running))))

(def ^:private running (atom []))

(defn- end-each! [things] (run! (fn [[thing end]] (end thing)) things))

(def ^:private at-the-end
  (delay (.addShutdownHook (Runtime/getRuntime)
                           (Thread. #(end-each! (to-end (first (reset-vals! running nil))))))))

(defn begin!
  "`thing`, which `end` ends: by `end!`, or with this process. When that is ending, at
  once, and throws."
  [thing end]
  @at-the-end
  (when-not (swap! running begun thing end)
    (end thing)
    (throw (ex-info "The server is stopping" {:type :unavailable})))
  thing)

(defn end! "Ends `things` that were begun; one that has ended is left." [& things]
  (end-each! (to-end (first (swap-vals! running ended things)) things)))

(defn- kill! [^Process process]
  (run! #(.destroyForcibly ^ProcessHandle %) (.toList (.descendants process)))
  (.destroyForcibly process)
  (.waitFor process 5 TimeUnit/SECONDS))

(defn process! "The process of `builder`, started." ^Process [^ProcessBuilder builder]
  (begin! (.start builder) kill!))
