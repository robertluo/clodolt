(ns robertluo.clodolt.runtime.turn
  "One turn with a process: what it is asked, being what it is, and what it is
  after its answer. Pure; `robertluo.clodolt.runtime.process` asks it.

  A process is {:held :sent :key :was}: what it has loaded (`redo/plan`), the
  code it was told, what it is for and, taken from those kept, was."
  (:require [clojure.string :as str]
            [robertluo.clodolt.runtime.redo :as redo]))

(def start "A process nothing was asked of." {:sent {} :held {:units {} :spaces {} :loaded #{}}})

(defn- changed
  "What of code `sources` differs from `sent`, nil where there is none any more."
  [sent sources]
  (into (into {} (for [k (keys sent) :when (not (sources k))] [k nil]))
        (remove (fn [[k c]] (= c (sent k)))) sources))

(defn asked
  "What process `p` is asked, to evaluate `text` in `ns`, telling what `pattern` takes
  of it if there is one, to load `nses`, or to
  run `tests`, of those, each for `limit` ms at most, in
  the code `sources`, of which `now` are the facts: {:request}, or {:restart why
  :p p'} when it takes a new one: `p'` is what it may still serve as, or nil."
  [p sources now {:keys [nses ns text pattern most tests limit]}]
  (let [{:keys [restart] :as plan} (redo/plan (:held p) now)
        ;; what the text names in full is loaded too
        all (into (set nses) (filter #(and text (str/includes? (str text " " pattern) (str % "/")))) (keys (:spaces now)))
        stranger (redo/stranger (:held p) now all)]
    (if (or restart stranger)
      {:restart (or restart (str stranger " is loaded, which " (or ns "what is asked for") " does not ask for"))
       ;; as it was, it may still serve what it is for
       :p (when (or stranger (not= (:was p) (:key p))) (assoc p :key (:was p)))}
      {:request (cond-> (assoc plan :code (changed (:sent p) sources) :nses nses :ns ns :text text
                               :needs (update-vals (:spaces now) :needs))
                  pattern (assoc :pattern pattern)
                  most (assoc :most most)
                  ;; one that does not load is told with its tests, and hinders no other
                  tests (assoc :nses [] :tests (mapv #(select-keys % [:name :examples?]) tests) :limit limit))})))

(defn late [ms] {:ended true :thrown {:message (str "Stopped after " ms " ms") :type "timeout" :at []}})

(defn ended "The answer of a process that ended, `log` what it wrote." [log]
  {:ended true
   :thrown {:message (str/trim (str "The process ended without an answer. " (subs log (max 0 (- (count log) 2000)))))
            :type "ended" :at []}})

(defn- spoiled?
  "Whether a namespace that failed to load may have left something of it."
  [now held {:keys [failed]}]
  (some (fn [{:keys [id]}]
          (let [n (get-in now [:units id :ns])]
            (and n (not ((:loaded held) n)) (some #(seq (get-in now [:units % :marks])) (get-in now [:spaces n :order])))))
        failed))

(defn answered
  "What the answer `a` of process `p` to `request` is for who asked, and what `p`
  is now, nil when it is not to be used again: [answer p']."
  [p sources now request a]
  (cond
    (:ended a) [(dissoc a :ended) nil]
    (:restart a) [a nil]
    :else (let [held (redo/after (:held p) now {:again (:again request) :loaded (:loaded a) :done (:done a)})]
            [(-> (dissoc a :busy :done)
                 (assoc :again (mapv #(get-in now [:units % :name]) (:done a))))
             (when-not (or (:busy a) (spoiled? now held a))
               (assoc p :held held :sent sources :ns (:ns request)))])))

(defn restarted
  "Answer `a` of a new process, saying why `p`, when it was for the same, was not
  used: `before` is what that answered."
  [a {:keys [was key]} before]
  (cond-> a (and (:restart before) (= key was)) (assoc :restarted (:restart before))))
