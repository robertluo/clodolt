(ns robertluo.clodolt.data
  "Values that are plain data: what an attribute of type `:data` of a project's
  kind has (docs/data-attributes.md). They are read back equal, and equal ones
  are written alike."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [robertluo.clodolt.decisions :as decisions]))

(defn printed
  "`x` as EDN on one line, whatever printing is set to."
  [x]
  (binding [*print-length* nil, *print-level* nil, *print-meta* false, *print-namespace-maps* false, *print-dup* false, *print-readably* true]
    (pr-str x)))

(defn- date [x] (java.util.Date/from (java.time.Instant/ofEpochMilli (inst-ms x))))

(defn- reads-back?
  "Whether `x`, a name, a character or a date, is one to EDN: `(keyword \"a
  b\")` is none, nor is a day after the year 9999."
  [x]
  (try (= x (edn/read-string (printed x))) (catch Exception _ false)))

(defn- leaf?
  {:examples {[1] true, [1.5] true, [##Inf] false, [##NaN] false, ["a"] true, [\a] true, [:a/b] true, ['a] true, [true] true, [3N] false, [1/2] false, [1.5M] false}}
  [x]
  (cond (or (string? x) (boolean? x) (uuid? x) (int? x)) true
        (float? x) (Double/isFinite (double x))
        (inst? x) (reads-back? (date x))
        (or (keyword? x) (symbol? x) (char? x)) (reads-back? x)
        :else false))

(defn stranger
  "Where in `x` something is that is no data, and what: {:at path :value v}; nil
  when all is."
  {:examples {[{:a [1 nil #{"b"}]}] nil, [nil] nil
              [{:a [1 1/2]}] {:at [:a 1] :value 1/2}, [{1/2 :a}] {:at [] :value 1/2}, [#{1/2}] {:at [] :value 1/2}, [1/2] {:at [] :value 1/2}}}
  [x]
  (let [within (fn [k found] (some-> found (update :at #(into [k] %))))
        among (fn [xs] (some-> (some stranger xs) (assoc :at [])))]
    (cond (nil? x) nil
          (record? x) {:at [] :value x}
          (map? x) (or (among (keys x)) (some (fn [[k v]] (within k (stranger v))) x))
          (set? x) (among x)
          (sequential? x) (first (keep-indexed (fn [i v] (within i (stranger v))) x))
          (leaf? x) nil
          :else {:at [] :value x})))

(defn made
  "Data `x` as it is kept: a list as a vector, numbers and instants of one class
  each."
  {:examples {['(1 (2) {:a (3)})] [1 [2] {:a [3]}], [-0.0] 0.0, [nil] nil}}
  [x]
  (cond (map? x) (into {} (map (fn [[k v]] [(made k) (made v)])) x)
        (set? x) (into #{} (map made) x)
        (sequential? x) (mapv made x)
        (int? x) (long x)
        (float? x) (let [d (double x)] (if (zero? d) 0.0 d))
        (inst? x) (date x)
        :else x))

;; ---------------------------------------------------------------------------
;; Written

(def ^:private by-print #(compare (printed %1) (printed %2)))

(defn ordered
  "`x` with its maps and sets in one order, so that equal data is written equal,
  on any machine. Keys that `compare` cannot tell apart or put in an order, or
  that have a map or a set in them, are in that of their printing."
  [x]
  (cond (map? x) (let [among (fn [m k-of] (into m (map (fn [[k v]] [(k-of k) (ordered v)])) x))
                       m (when-not (some (fn [k] (and (coll? k) (some #(or (map? %) (set? %)) (tree-seq coll? seq k)))) (keys x))
                           (try (among (sorted-map) identity) (catch ClassCastException _ nil)))]
                   (if (= (count m) (count x)) m (among (sorted-map-by by-print) ordered)))
        (set? x) (into (sorted-set-by by-print) (map ordered) x)
        ;; a clause of a rule; no other list is told from a vector
        (and (seq? x) (symbol? (first x))) (apply list (map ordered x))
        (sequential? x) (mapv ordered x)
        :else x))

(def ^:private width 100)

(defn laid
  "Data `x` as a file has it from column `at` on: what does not fit on a line is
  over several, each thing in it on its own; the lines of a string are kept."
  {:examples {[{:b 1 :a [2 "x"]} 0] "{:a [2 \"x\"], :b 1}", [["a\nb" 1] 2] "[\"a\nb\"\n   1]"}}
  [x at]
  (let [flat (printed (ordered x))
        over (fn [open close parts] (str open (str/join (str "\n" (apply str (repeat (+ at (count open)) " "))) parts) close))]
    (cond (string? x) (decisions/quoted x)
          (or (not (coll? x)) (and (<= (+ at (count flat)) width) (not-any? #(and (string? %) (str/includes? % "\n")) (tree-seq coll? seq x)))) flat
          (map? x) (over "{" "}" (for [[k v] (ordered x), :let [k (printed k)]] (str k " " (laid v (+ at (count k) 2)))))
          (set? x) (over "#{" "}" (map #(laid % (+ at 2)) (ordered x)))
          :else (over "[" "]" (map #(laid % (inc at)) x)))))

;; ---------------------------------------------------------------------------
;; A part of it, by its path

(defn at
  "What is at `path` in data `x`; nil when nothing is."
  {:examples {[{:a [1 {:b 2}]} [:a 1 :b]] 2, [{:a [1]} [:a 1]] nil, [#{1} [1]] nil, [{:a 1} []] {:a 1}, [nil [:a]] nil, ["ab" [0]] nil}}
  [x path]
  (reduce (fn [x k] (when (or (map? x) (vector? x)) (get x k))) x path))

(defn there?
  "Whether something is at `path` in data `x`: nil may be."
  {:examples {[{:a nil} [:a]] true, [{:a nil} [:b]] false, [[1] [0]] true, [[1] [1]] false, [#{1} [1]] false, [1 []] true}}
  [x path]
  (or (empty? path) (let [x (at x (butlast path))] (boolean (and (or (map? x) (vector? x)) (contains? x (last path)))))))

(defn- no-part [path why] (throw (ex-info (str "No part of the data to write is at " (pr-str (vec path)) ": " why) {:type :invalid-mutation})))

(defn- put
  "Data `x` with `v` at the last of path `all`, the first of it that are not in
  `path` being where `x` is; nil takes out what is there."
  [x all [k & more :as path] v]
  (let [in (fn [x] (put x all more v)), no (partial no-part all)]
    (cond (empty? path) v
          (nil? x) (when (some? v) {k (in nil)})
          (map? x) (if (and (nil? more) (nil? v))
                     (dissoc x k)
                     (let [is (in (get x k))] (if (and (nil? is) (not (contains? x k))) x (assoc x k is))))
          (set? x) (no "a set has no places")
          (not (vector? x)) (no "what is there has no parts")
          (not (and (int? k) (<= 0 k (count x)) (or more (some? v) (< k (count x))))) (no (str "a vector of " (count x)))
          (or more (some? v)) (assoc x k (in (get x k)))
          :else (into (subvec x 0 k) (subvec x (inc k))))))

(defn- within? "Whether path `b` is `a`, or in what is there." [a b] (= a (take (count a) b)))

(defn with-parts
  "Data `x`, nil for none, with `parts` written, {path value}, all at once: places in
  a vector are those it had. Nil takes a part out; maps missing on the way are
  made."
  {:examples {[{:a 1} {[:b :c] 2 [:a] nil}] {:b {:c 2}}
              [[1 2 3] {[0] nil [1] nil [2] 9}] [9]
              [[1] {[2] 3 [1] 2}] [1 2 3]
              [nil {[:a] [1]}] {:a [1]}, [nil {[:a] nil}] nil, [{:a {}} {[:a :b :c] nil}] {:a {}}
              [{:a [{:b 1}]} {[:a 0 :b] 2 [:a 1] {:b 3}}] {:a [{:b 2} {:b 3}]}}}
  [x parts]
  (let [parts (into [] (map (fn [[p v]] [(made p) (made v)])) parts)
        place (fn [k] (if (int? k) [0 k ""] [1 0 (printed (ordered k))]))
        in-order (fn [[a] [b]] (or (first (remove zero? (map #(compare (place %1) (place %2)) a b))) (compare (count a) (count b))))
        ;; what is taken out last, and from the end, moves nothing still to be found
        [out in] ((juxt filter remove) (comp nil? second) (sort in-order parts))]
    ;; in order, one that has others within it is right before them
    (doseq [[[a] [b]] (partition 2 1 (sort in-order parts)) :when (within? a b)]
      (no-part b (str "it is in " (pr-str a) ", which is written too")))
    (reduce (fn [x [p v]] (put x p p v)) x (concat in (reverse out)))))
