(ns robertluo.clodolt.runtime.written
  "Code written to files, for a process that reads it from there: where each
  definition is in them, and what such a process answers, told by definition
  instead of by file and line. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.loader.rules :as rules]))

(def ^:private in-conflict "(throw (ex-info \"It is in conflict: resolve that first\" {}))")

(defn- placed
  "`units` of namespace `ns` with the lines each is on, :from and :to, a line between two."
  [ns units]
  (rest (reductions (fn [{:keys [to]} {:keys [text] :as unit}]
                      (let [text (or text in-conflict)]
                        (assoc unit :text text :ns ns :from (+ to 2) :to (+ to 2 (count (filter #{\newline} text))))))
                    {:to -1} units)))

(defn written
  "`sources` (`robertluo.clodolt/sources`) as files: {:files {path {:text}}
  :places {path [{:id :name :kind :ns :from :to}]}}."
  [sources]
  (let [all (into {} (map (fn [{:keys [path ns units]}] [path (placed ns units)])) sources)]
    {:files (update-vals all (fn [units] {:text (str (str/join "\n\n" (map :text units)) "\n")}))
     :places (update-vals all (partial mapv #(select-keys % [:id :name :kind :ns :from :to])))}))

;; ---------------------------------------------------------------------------
;; What a process answers

(defn under
  "`places` by the path in that of `roots` each is in, as code is named on a
  classpath; those in none as they are."
  [roots places]
  (update-keys places #(if-let [root (code/root-of roots %)] (subs % (inc (count root))) %)))

(defn tops
  "The directories that a process may name a file by, innermost first: the `roots`
  in the run directory, by its names `dirs`, and `out` of compiled code in `works`."
  {:examples {[["/d"] ["src"] ["/w"]] ["/d/src" "/w/out" "/d"]}}
  [dirs roots works]
  (vec (sort-by (comp - count) (concat dirs (for [d dirs, r roots] (str d "/" r)) (map #(str % "/out") works)))))

(defn- place-of
  "What is on `line` of `file`, as a process that has the files in one of `dirs`
  names it: {:name :id :kind :ns :line}, the line in its own text; nil when that is
  no definition."
  [places dirs [file line]]
  (when (and file line)
    (let [path (or (some #(when (str/starts-with? file (str % "/")) (subs file (inc (count %)))) dirs) file)]
      (some (fn [{:keys [from to] :as unit}]
              (when (<= from line to) (-> unit (dissoc :from :to) (assoc :line (inc (- line from))))))
            (places path)))))

(defn- where
  "The definitions that stack `frames`, [file line], come through, innermost first:
  of one with several in a row, the first."
  [place frames]
  (->> (keep place frames) (partition-by :id) (map first) (take 20) (mapv #(select-keys % [:name :id :line]))))

(defn- not-loaded
  "What is told of namespace `ns` that did not load: the definition that was being
  evaluated, which a frame `:top?` is of, at the innermost line in it; what that
  called is no failure of its own."
  [place {:keys [ns message type frames]}]
  (let [places (keep place frames)
        {:keys [id]} (or (some (fn [[_ _ top? :as frame]] (when top? (place frame))) frames) (first places))
        at (some #(when (= id (:id %)) %) places)]
    (cond-> (merge {:name ns} at {:message message}) type (assoc :type type))))

(defn- result-told
  "Result `r` of a test, its places told by definition: `:line`, [file line], too."
  [place {:keys [failed failures] :as r}]
  (let [thrown-at (fn [t] (-> (dissoc t :frames) (assoc :at (where place (:frames t)))))
        line-in (fn [{:keys [line] :as f}] (if-let [at (:line (place line))] (assoc f :line at) (dissoc f :line)))]
    (cond-> r
      failed (assoc :failed (dissoc (not-loaded place failed) :ns))
      failures (assoc :failures (mapv #(cond-> % (:line %) line-in (:thrown %) (update :thrown thrown-at)) failures)))))

(defn told
  "Answer `a` of a process that read `places` in one of `dirs`, as
  `robertluo.clodolt.runtime/eval` tells it. A namespace is loaded when none of its
  definitions failed: the process may count it before it is."
  [places dirs {:keys [failed thrown results] :as a}]
  (let [place (partial place-of places dirs)
        failed (into [] (comp (map (partial not-loaded place)) (distinct)) failed)
        broken (into #{} (map #(:ns % (:name %))) failed)]
    (cond-> (assoc (dissoc a :ended) :loaded (into [] (remove broken) (:loaded a)) :again [])
      results (assoc :results (mapv (partial result-told place) results))
      (seq failed) (assoc :failed (mapv #(dissoc % :ns) failed))
      thrown (assoc :thrown (-> (dissoc thrown :frames) (assoc :at (where place (:frames thrown))))))))

;; ---------------------------------------------------------------------------
;; Compiling, then running

(defn for-node
  "The request `loader/node.js` reads, JavaScript: to load what was `compiled`, and
  evaluate the forms of it."
  [{:keys [compiled js]} {:keys [ours]}]
  (let [strings (fn [xs] (str "[" (str/join "," (map #(binding [*print-length* nil] (pr-str %)) xs)) "]"))]
    (str "{nses: " (strings compiled) ", ours: " (strings ours) ", js: " (strings js) "}")))

(defn left
  "Of `ms` since `start`, what is left `now`: some, so that what is late says so."
  {:examples {[100 5 25] 80, [100 0 500] 1}}
  [ms start now]
  (max 1 (- ms (- now start))))

(defn- without-compiler
  "Why compiling ended without an answer, where that is for want of ClojureScript."
  [{:keys [thrown]}]
  (when (re-find #"Could not locate cljs/" (str (:message thrown)))
    {:thrown {:type "ended" :at []
              :message "The project has no ClojureScript: its deps.edn, or an alias there that adds :extra-deps, is to name org.clojure/clojurescript"}}))

(defn in-two
  "The answer when `compiled` is that of compiling: that one, when it says what is
  wrong, or `(run)`, cut as others are."
  [compiled run]
  (if (:js compiled)
    (let [cut #(some-> % (rules/cut 20000)), r (run)]
      (cond-> r (:value r) (update :value cut) (:out r) (update :out cut)))
    (assoc (or (without-compiler compiled) (dissoc compiled :compiled)) :out "" :loaded [])))
