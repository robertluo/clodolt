(ns robertluo.clodolt.runtime.written
  "Code written to files, for a process that reads it from there: where each
  definition is in them, and what such a process answers, told by definition
  instead of by file and line. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.runtime.code :as code]
            [robertluo.clodolt.runtime.loader.tell :as tell]))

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
  "Result `r` of a test, its places told by definition: `:line`, too,
  the [file line] that may be meant, of which the first that is a definition is."
  [place {:keys [failed failures ended] :as r}]
  (let [thrown-at (fn [t] (-> (dissoc t :frames) (assoc :at (where place (:frames t)))))
        line-in (fn [{:keys [line] :as f}] (if-let [at (:line (some place line))] (assoc f :line at) (dissoc f :line)))]
    (cond-> r
      ended (update :ended thrown-at)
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
  evaluate the forms of it; `pull` is what then takes of the value,
  told where it is no longer than `most`."
  [{:keys [compiled js pull]} {:keys [ours most]}]
  (let [strings (fn [xs] (str "[" (str/join "," (map #(binding [*print-length* nil] (pr-str %)) xs)) "]"))]
    (str "{nses: " (strings compiled) ", ours: " (strings ours) ", js: " (strings js) (when pull (str ", pull: " (binding [*print-length* nil] (pr-str pull)))) (when most (str ", most: " most)) "}")))

(defn tests-asked
  "What the loader of babashka, or the compiler, is asked, to run `tests` of the code
  whose namespaces are `ours`, each for `limit` ms."
  [ours tests limit]
  {:nses [] :ours ours :limit limit :tests (mapv #(select-keys % [:name :examples?]) tests)})

(defn- as-js
  "`x` in JavaScript: maps, vectors, strings, numbers and booleans."
  {:examples {[{:a ["b\"" 1] :c? true}] "{\"a\": [\"b\\\"\", 1], \"c?\": true}"}}
  [x]
  (cond (map? x) (str "{" (str/join ", " (for [[k v] x] (str (pr-str (name k)) ": " (as-js v)))) "}")
        (sequential? x) (str "[" (str/join ", " (map as-js x)) "]")
        :else (binding [*print-length* nil] (pr-str x))))

(defn tests-for-node
  "The request `loader/node.js` reads to run `tests`, being of those that were compiled
  as `plan`, [{:name :examples? :needs :js}], or with a `:result` they have already."
  [plan tests {:keys [ours limit]}]
  (let [by (into {} (map (juxt (juxt :name (comp boolean :examples?)) identity)) plan)
        edn #(binding [*print-length* nil *print-level* nil *print-namespace-maps* false] (pr-str %))]
    (as-js {:nses [] :js [] :ours ours :limit limit
            :tests (for [t tests, :let [p (by [(:name t) (boolean (:examples? t))])]]
                     (cond-> (select-keys p [:needs :js :result]) (:examples? t) (assoc :examples true) (:result p) (update :result edn)))})))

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

(defn tests-in-two
  "The answer for tests when `compiled` is that of compiling them: `(run plan)`, or
  why there is none."
  [compiled run]
  (cond (:plan compiled) (run (:plan compiled))
        (:thrown compiled) (or (without-compiler compiled) (select-keys compiled [:thrown :ended]))
        :else {:thrown {:type "ended" :at [] :message "Compiling had no answer"}}))

(defn in-two
  "The answer when `compiled` is that of compiling: that one, when it says what is
  wrong, or `(run)`, what it printed told as others' is, by `most`."
  [compiled most run]
  (if (:js compiled)
    (let [r (run)] (cond-> r (:out r) (tell/with-out (:out r) most)))
    (assoc (or (without-compiler compiled) (dissoc compiled :compiled)) :out "" :loaded [])))
