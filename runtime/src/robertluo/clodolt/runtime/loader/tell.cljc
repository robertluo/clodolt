(ns robertluo.clodolt.runtime.loader.tell
  "What a process that runs a change's code tells of values, and of tests: pure, and
  the same on each platform. Runs under another name there, as its loader does."
  (:require [clojure.string :as str]))

(defn cut
  {:examples {["abc" 3] "abc", ["abc" 2] "ab…"}}
  [s n]
  (if (> (count s) n) (str (subs s 0 n) "…") s))

(defn printed [x]
  (binding [*print-length* 200 *print-level* 20 *print-namespace-maps* false] (cut (pr-str x) 20000)))

(defn by-fixture "The event that `t` is, thrown around a test and not in it." [t] {:type :error :message "Thrown by a fixture" :actual t})

(defn told
  "What `events`, those clojure.test reports of a test, come to: {:passed?
  :assertions :failures}, a failure {:message :expected :actual :line}, or with
  `:thrown`; and `:seed`, what a property test's trials were made up from. `thrown`
  tells of an exception, and `line-of` where a report is from."
  [thrown line-of events]
  (let [seed (some (fn [{:keys [message actual]}] (some #(when (map? %) (:seed %)) [message actual])) events)
        asserted (filter (comp #{:pass :fail :error} :type) events)
        failures (for [{:keys [message expected actual about type] :as event} asserted :when (not= :pass type)
                       :let [line (line-of event)
                             ;; in JavaScript anything may be thrown
                             thrown? #?(:clj (instance? Throwable actual) :cljs (or (= :error type) (instance? js/Error actual)))
                             said (str/join " " (remove str/blank? (concat (reverse about) [(when message (str message))])))]]
                   (cond-> {:expected (printed expected)}
                     (seq said) (assoc :message said)
                     (and line (= :fail type)) (assoc :line line)
                     thrown? (assoc :thrown (thrown actual))
                     (not thrown?) (assoc :actual (printed actual))))]
    (cond-> {:passed? (empty? failures) :assertions (count asserted) :failures (vec failures)}
      seed (assoc :seed seed))))
