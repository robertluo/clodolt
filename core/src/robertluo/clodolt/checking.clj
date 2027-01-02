(ns robertluo.clodolt.checking
  "Working out what checks find (docs/checks.md, 4), beside everything else:
  once for the same thing, however many ask. A job is `{:over promise}` while
  it goes on, and `{:error why}` when it came to nothing; one that did what it
  was for is none.")

(defn with-job
  "`jobs` with `job` at `k`, unless one there goes on. Of too many the failed
  go."
  {:examples {[{} :a {:over 1}] {:a {:over 1}}, [{:a {:over 1}} :a {:over 2}] {:a {:over 1}}, [{:a {:error "x"}} :a {:over 2}] {:a {:over 2}}}}
  [jobs k job]
  (if (:over (jobs k)) jobs (assoc (if (< 512 (count jobs)) (into {} (filter (comp :over val)) jobs) jobs) k job)))

(defn ended
  "`jobs`, the one at `k` being over, with `error` or as it should."
  {:examples {[{:a {:over 1} :b {:over 2}} :a nil] {:b {:over 2}}, [{:a {:over 1}} :a "x"] {:a {:error "x"}}}}
  [jobs k error]
  (if error (assoc jobs k {:error error}) (dissoc jobs k)))

(defn told
  "Violation `v`, whose job is `job`: one not worked out says that it is being
  so, or why it could not be."
  {:examples {[{:state :unknown} {:over 1}] {:state :running}, [{:state :unknown} {:error "x"}] {:error "x"}
              [{:state :unknown} nil] {:state :unknown}, [{:found [1]} {:error "x"}] {:found [1]}}}
  [v {:keys [over error]}]
  (cond (not= :unknown (:state v)) v
        over (assoc v :state :running)
        error (-> v (dissoc :state) (assoc :error error))
        :else v))

(defn refusal
  "Why one of `role` may not have a check worked out, nil when they may."
  {:examples {[:reader] string?, [:member] nil, [:admin] nil}}
  [role]
  (when-not (#{:member :admin} role) "A reader sees what checks found, and starts none"))

(def ^:private jobs (atom {}))

(defn job "The job at `k`, if any." [k] (@jobs k))

(defn begin!
  "Does `(work)` beside all else as the job at `k`, unless one there goes on.
  Answers what is delivered once that is over."
  [k work]
  (let [new {:over (promise)}
        {:keys [over] :as now} (get (swap! jobs with-job k new) k)]
    (when (identical? new now)
      (future
        (let [error (try (work) nil (catch Throwable t (or (ex-message t) (str (class t)))))]
          (swap! jobs ended k error)
          (deliver over true))))
    over))

(defn wait! "Waits for `overs`, `ms` at most for all of them." [overs ms]
  (let [end (+ (System/currentTimeMillis) ms)]
    (run! #(deref % (max 0 (- end (System/currentTimeMillis))) nil) overs)))
