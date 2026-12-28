(ns robertluo.clodolt.runtime.written
  "Code written to files, for a process that reads it from there: where each
  definition is in them, and what such a process answers, told by definition
  instead of by file and line. Pure."
  (:require [clojure.string :as str]))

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

(defn told
  "Answer `a` of a process that read `places` in one of `dirs`, as
  `robertluo.clodolt.runtime/eval` tells it. A namespace is loaded when none of its
  definitions failed: the process may count it before it is."
  [places dirs {:keys [failed thrown] :as a}]
  (let [place (partial place-of places dirs)
        failed (into [] (comp (map (partial not-loaded place)) (distinct)) failed)
        broken (into #{} (map #(:ns % (:name %))) failed)]
    (cond-> (assoc a :loaded (into [] (remove broken) (:loaded a)) :again [])
      (seq failed) (assoc :failed (mapv #(dissoc % :ns) failed))
      thrown (assoc :thrown (-> (dissoc thrown :frames) (assoc :at (where place (:frames thrown))))))))
