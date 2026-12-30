(ns robertluo.clodolt.runtime.loader.tell
  "What a process that runs a change's code tells of values, and of tests: pure, and
  the same on each platform. Runs under another name there, as its loader does."
  (:require [clojure.string :as str]))

(defn cut
  {:examples {["abc" 3] "abc", ["abc" 2] "ab…"}}
  [s n]
  (if (> (count s) n) (str (subs s 0 n) "…") s))

;; ---------------------------------------------------------------------------
;; A value, printed whole or with marks where something is left out

(def ^:private endless "More than there is of anything printed." 1000000000)

(defn- shell
  "What collection `x`, not empty, prints around its items, [open close]; nil when it is
  none, or prints in a way of its own."
  [x]
  (when (and (seqable? x) (not (string? x)))
    (some-> (re-matches #"(#?[^\s\"(\[{]*[(\[{])\.\.\.([)\]}])" (binding [*print-length* 0] (pr-str x))) rest vec)))

(defn- put "`st` with `text` printed; nil when that is more than is `:left`." [st text]
  (let [left (- (:left st) (count text))]
    (when-not (neg? left) (-> st (assoc :left left) (update :parts conj text)))))

(defn- mark
  "`st` with a mark in the place of what is left out, `about` saying what."
  [st about]
  (some-> (put st (str "#clodolt/more " (pr-str about))) (assoc :marked? true)))

(defn- counting "`about` with how many `x` has, where that is known." [about x]
  (cond-> about (counted? x) (assoc :of (count x))))

(declare write)

(defn- write-whole
  "Writes `x`, a key or the `i`th of a set, or a mark that says which: two that read
  the same could not be read back."
  [st x i limits]
  (let [r (write (assoc st :marked? false) x limits)]
    (if (:marked? r)
      (mark st (cond-> {:nth i} (coll? x) (counting x)))
      (some-> r (assoc :marked? (:marked? st))))))

(defn- write-items [st x [open close] {:keys [width] :as limits}]
  (let [in-map? (and (= "}" close) (not= "#{" open))
        limits (update limits :depth dec)
        one (cond in-map? (fn [st i e] (some-> st (write-whole (key e) i limits) (put " ") (write (val e) limits)))
                  (= "#{" open) (fn [st i e] (write-whole st e i limits))
                  :else (fn [st _ e] (write st e limits)))
        ;; the keys of a map say what there is
        width (if in-map? (* 4 width) width)]
    (loop [st (put st open), i 0, xs (seq x)]
      (let [st (if (and xs (pos? i)) (some-> st (put (if in-map? ", " " "))) st)]
        (cond (nil? st) nil
              (nil? xs) (put st close)
              (< i width) (recur (one st i (first xs)) (inc i) (next xs))
              :else (let [about (counting {:from i} x)]
                      (some-> (if in-map? (some-> (put st (str ":clodolt/more " (pr-str about))) (assoc :marked? true)) (mark st about))
                              (put close))))))))

(defn- write
  "`st`, {:left :parts}, with `x` printed: at most `:depth` levels of it, `:width` items of a
  collection, and `:chars` of what is none. nil when there is no room."
  [st x {:keys [depth chars] :as limits}]
  (let [around (shell x)]
    (cond (and around (zero? depth)) (mark st (counting {} x))
          around (write-items st x around limits)
          ;; printed it is longer yet, and may be long to print
          (and (string? x) (<= (count x) chars) (< (:left st) (count x))) nil
          :else (let [text (if (and (string? x) (< chars (count x))) x (pr-str x))]
                  (if (<= (count text) chars)
                    (put st text)
                    (some-> (mark st (let [s (if (string? x) x text)] {:starts (subs s 0 (min chars (count s))) :chars (count s)}))
                            (assoc :cut? true)))))))

(defn- most "The largest n from `low`, which does, to `high` for which `(f n)`: halving." [f low high]
  (loop [low low, high high]
    (if (< (- high low) 2) low
        (let [n (quot (+ low high) 2)] (if (f n) (recur n high) (recur low n))))))

(defn bounded
  "`x` printed in at most `limit` characters, as one form that can be read. What
  there is no room for is left out where it stands, and a mark says so:

    [0 1 #clodolt/more {:from 2 :of 214}]    from the 2nd on, of 214, if that is known
    {:a #clodolt/more {:of 97}}              a collection, all of it
    {:a 1, :clodolt/more {:from 1 :of 300}}  entries of a map, in the order it prints
    #{#clodolt/more {:nth 0 :of 9}}          the first of a set; a key alike
    #clodolt/more {:starts \"ab\" :chars 900}  a string, or another that is no collection

  The upper levels come first: as many as leave room for eight items of each
  collection; and then as many items, the same for each, as there is room for."
  {:examples {[{:a [1 2] :b "x"} 100] "{:a [1 2], :b \"x\"}"
              [(vec (range 100)) 60] "[0 1 2 3 4 5 6 7 8 9 10 #clodolt/more {:from 11, :of 100}]"
              [(apply str (repeat 900 "a")) 45] "#clodolt/more {:starts \"aaaaaaa\", :chars 900}"
              [{:a {:b (vec (range 50))}} 40] "{:a {:b #clodolt/more {:of 50}}}"}}
  [x limit]
  (binding [*print-length* 50 *print-level* 5 *print-namespace-maps* false]
    (let [at (fn [depth width chars] (write {:left limit :parts [] :marked? false} x {:depth depth :width width :chars chars}))
          text #(str/join (:parts %))
          few (min 200 (quot limit 10))]
      (if-let [whole (at 100 endless endless)]
        (text whole)
        (let [[depth width] (or (some #(when (at % 8 few) [% 8]) (range 12 0 -1)) (when (at 1 1 few) [1 1]) [0 1])
              width (if (zero? depth) 1 (most #(at depth % few) width limit))
              r (at depth width few)]
          (if (:cut? r)
            (text (at depth width (most #(at depth width %) few limit)))
            (if r (text r) "#clodolt/more {}")))))))

(defn printed [x] (bounded x 20000))

(defn- whole
  "`x` printed, with nothing left out; nil when that takes more than `limit` characters."
  [x limit]
  (binding [*print-length* 50 *print-level* 5 *print-namespace-maps* false]
    (let [r (write {:left limit :parts [] :marked? false} x {:depth 100 :width endless :chars endless})]
      (when (and r (not (:marked? r))) (str/join (:parts r))))))

;; ---------------------------------------------------------------------------
;; The shape of a value: a node is {:is :int}, {:is :fields :in {key node}}, or of a
;; collection {:is :vector :n 3 :of [node]}, one node for its items

(declare joined)

(defn- one-of "Nodes `a` and `b` as one: what is alike in kind is put together." [a b]
  (cond (= a b) a
        (= :fields (:is a)) (update a :in (partial merge-with joined) (:in b))
        :else (-> a (assoc :n (when (= (:n a) (:n b)) (:n a)))
                  (assoc :of (if (and (seq (:of a)) (seq (:of b))) (mapv joined (:of a) (:of b)) (or (seq (:of a)) (:of b)))))))

(defn- joined "The node of what is as `a` or as `b`." [a b]
  (let [each #(if (= :or (:is %)) (:of %) [%])
        by-kind (reduce (fn [m n] (update m (:is n) #(if % (one-of % n) n))) {} (concat (each a) (each b)))]
    (if (= 1 (count by-kind)) (val (first by-kind)) {:is :or :of (vec (vals by-kind))})))

(defn- field? [k] (or (keyword? k) (symbol? k) (and (string? k) (<= (count k) 40))))

(defn- node [depth x]
  (let [of (fn [xs] (when (and (pos? depth) (seq xs)) [(reduce joined (map (partial node (dec depth)) (take 8 xs)))]))
        n (when (counted? x) (count x))]
    (cond (and (map? x) (pos? depth) (<= (count x) 40) (every? field? (keys x)))
          {:is :fields :in (into {} (map (fn [[k v]] [k (node (dec depth) v)])) x)}
          (map? x) {:is :map-of :n (count x) :of (into (vec (of (keys x))) (of (vals x)))}
          (vector? x) {:is :vector :n n :of (of x)}
          (set? x) {:is :set :n n :of (of x)}
          (sequential? x) {:is :sequential :n n :of (of x)}
          :else {:is (condp #(%1 %2) x
                       nil? :nil, boolean? :boolean, int? :int, number? :number, string? :string, keyword? :keyword
                       symbol? :symbol, uuid? :uuid, inst? :inst, fn? :fn, :any)})))

(defn- drawn [{:keys [is in n of]}]
  (cond in (update-vals in drawn)
        (or n (seq of)) (-> [is] (cond-> n (conj n)) (into (map drawn) of))
        (contains? #{:map-of :vector :set :sequential} is) [is]
        :else is))

(defn shape
  "What `x` is like, as a value: for one who is to say what of it to take. A map of few
  keys is one, and a collection says how many it has, where that is known, and what its
  first eight are like, as one: of maps, every key that any has. As deep as `limit`
  characters have room for, six levels at most."
  {:examples {[{:users [{:id 1 :name "a"} {:id 2 :tags #{:x}}] :total 2} 2000]
              {:users [:vector 2 {:id :int :name :string :tags [:set 1 :keyword]}] :total :int}
              [{:a [[1 2] [3 "x" nil]]} 2000] {:a [:vector 2 [:vector [:or :int :string :nil]]]}
              [{:a [[1 2] [3 "x" nil]]} 30] {:a [:vector 2 [:vector]]}
              [{1 "a" 2 "b"} 2000] [:map-of 2 :int :string]
              ["abc" 2000] :string
              [[] 2000] [:vector 0]}}
  [x limit]
  (let [at (map #(drawn (node % x)) (range 7))
        fits? #(<= (count (binding [*print-length* nil *print-level* nil *print-namespace-maps* false] (pr-str %))) limit)]
    (or (last (take-while fits? at)) (first at))))

;; ---------------------------------------------------------------------------
;; What an evaluation answers: a result, whole, or that it is too big

(def answer-chars "What is longer printed is too big to answer, unless who asks says `most`." 4000)

(defn answered
  "What is told of value `x`: {:value}, it printed, whole; or, for one that is too big,
  {:too-big {:value}}, its `shape`, printed: who asked is to say what of it to take.
  `most` is how many characters are not too big, nil for `answer-chars`."
  {:examples {[[1 "a"] nil] {:value "[1 \"a\"]"}
              [[1 "a"] 5] {:too-big {:value "[:vector 2 [:or :int :string]]"}}
              [(vec (range 9000)) nil] {:too-big {:value "[:vector 9000 :int]"}}}}
  [x most]
  (if-let [text (whole x (or most answer-chars))]
    {:value text}
    {:too-big {:value (binding [*print-length* nil *print-level* nil *print-namespace-maps* false] (pr-str (shape x 2000)))}}))

(defn with-out
  "Answer `r` with what was printed, `text`, as `:out`: whole, or said to be too big."
  {:examples {[{:value "1"} "hi" nil] {:value "1" :out "hi"}
              [{:value "1"} "hi" 1] {:value "1" :too-big {:out ":string"}}}}
  [r text most]
  (if (<= (count text) (or most answer-chars)) (assoc r :out text) (-> r (dissoc :out) (assoc-in [:too-big :out] ":string"))))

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
