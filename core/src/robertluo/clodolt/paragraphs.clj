(ns robertluo.clodolt.paragraphs
  "How two sides of a text are merged: by its blocks, a paragraph, an item of a list, a
  row of a table, or what is fenced, whole. Pure (docs/data-model.md, Kinds)."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; Blocks

(defn- fence-after
  "The fence that is open after `line`, `fence` being so before it; nil for none."
  {:examples {[nil "a"] nil, [nil "```clj\n"] "```", [nil "```a``` b"] nil, ["```" "a"] "```", ["```" "```\n"] nil, ["````" "```"] "````", ["```" "~~~"] "```"}}
  [fence line]
  (let [[_ mark more] (re-find #"^\s*(`{3,}|~{3,})([^\n]*)" line)]
    (cond (nil? mark) fence
          (nil? fence) (when-not (and (str/starts-with? mark "`") (str/includes? more "`")) mark)
          (and (str/blank? more) (str/starts-with? mark fence)) nil
          :else fence)))

(defn- begins?
  "Whether `line` begins a block, with no empty line before it."
  {:examples {["- a"] true, ["  * a"] true, ["12. a"] true, ["| a |"] true, ["a - b"] false, ["-a"] false, ["**a**"] false}}
  [line]
  (boolean (re-find #"^\s*(?:(?:[-*+]|\d+[.)])\s|\|)" line)))

(defn- blocks
  "Text `s` as {:lead :blocks :gaps}: the empty lines it begins with, its blocks, and what
  follows each, a newline and the empty lines, or \"\"."
  {:examples {["\na\nb\n\n- c\n- d\n  e\n"] {:lead "\n" :blocks ["a\nb" "- c" "- d\n  e"] :gaps ["\n\n" "\n" "\n"]}
              ["a\n```\nb\n\n- c\n```\nd"] {:lead "" :blocks ["a" "```\nb\n\n- c\n```" "d"] :gaps ["\n" "\n" ""]}
              ["| a |\n| b |"] {:lead "" :blocks ["| a |" "| b |"] :gaps ["\n" ""]}
              ["\n"] {:lead "\n" :blocks [] :gaps []}
              [""] {:lead "" :blocks [] :gaps []}}}
  [s]
  (let [add (fn [m k line] (update m k #(conj (pop %) (str (peek %) line))))
        [m] (reduce (fn [[m fence open?] line]
                      (let [now (fence-after fence line)]
                        (cond fence [(add m :blocks line) now (some? now)]
                              (str/blank? line) [(if (seq (:blocks m)) (add m :gaps line) (update m :lead str line)) nil false]
                              (and open? (not now) (not (begins? line))) [(add m :blocks line) nil true]
                              :else [(-> m (update :blocks conj line) (update :gaps conj "")) now true])))
                    [{:lead "" :blocks [] :gaps []} nil false]
                    (re-seq #"[^\n]*\n|[^\n]+$" s))]
    ;; the newline a block ends with is of what follows it
    (reduce (fn [m i]
              (let [b (get-in m [:blocks i])]
                (if (str/ends-with? b "\n")
                  (-> m (assoc-in [:blocks i] (subs b 0 (dec (count b)))) (update-in [:gaps i] #(str "\n" %)))
                  m)))
            m (range (count (:blocks m))))))

;; ---------------------------------------------------------------------------
;; What a side did

(def ^:private at-most "How many pairs of blocks are compared; past it, none are alike." 4000000)

(defn- alike
  "Which of `xs` and `ys` are the same, as many as can be in order: [[i j]]."
  {:examples {[[1 2 3] [1 3]] [[0 0] [2 1]], [[1 2 3 4] [1 5 3 6 4]] [[0 0] [2 2] [3 4]], [[1 2] [2 1]] [[1 0]], [[] [1]] []}}
  [xs ys]
  (let [xs (vec xs), ys (vec ys), n (count xs), m (count ys)
        same (fn [xs ys] (count (take-while true? (map = xs ys))))
        from (same xs ys)
        end (min (same (rseq (conj xs nil)) (rseq (conj ys nil))) (inc (- (min n m) from)))
        end (dec end)
        n* (- n end), m* (- m end)
        ;; how many are alike from each pair on
        w (inc (- m* from))
        few? (<= (* (- n* from) (- m* from)) at-most)
        best (int-array (if few? (* w (inc (- n* from))) 0))
        at (fn [i j] (+ (* w (- i from)) (- j from)))
        most (fn [i j] (aget best (int (at i j))))]
    (when few?
      (doseq [i (range (dec n*) (dec from) -1), j (range (dec m*) (dec from) -1)]
        (aset best (int (at i j)) (int (if (= (xs i) (ys j)) (inc (most (inc i) (inc j))) (max (most (inc i) j) (most i (inc j))))))))
    (vec (concat (map #(vector % %) (range from))
                 (when few?
                   (loop [i from, j from, out []]
                     (cond (or (= i n*) (= j m*)) out
                           (= (xs i) (ys j)) (recur (inc i) (inc j) (conj out [i j]))
                           (>= (most (inc i) j) (most i (inc j))) (recur (inc i) j out)
                           :else (recur i (inc j) out))))
                 (map #(vector (+ n* %) (+ m* %)) (range end))))))

(defn- edits
  "What made `ys` of `xs`, `pairs` being alike: [[from to js]], those of `ys` in place of
  `xs` from `from` to before `to`."
  {:examples {[3 2 [[0 0] [2 1]]] [[1 2 []]], [2 3 [[0 0] [1 2]]] [[1 1 [1]]], [2 2 [[0 0]]] [[1 2 [1]]], [1 1 [[0 0]]] []}}
  [n m pairs]
  (vec (for [[[i j] [i* j*]] (partition 2 1 (concat [[-1 -1]] pairs [[n m]]))
             :when (or (< (inc i) i*) (< (inc j) j*))]
         [(inc i) i* (vec (range (inc j) j*))])))

;; ---------------------------------------------------------------------------
;; Both

(defn- clash?
  "Whether edits, of ours and of theirs, what each added and took out in them, are not both
  to be had: they are of one block, or one adds within what the other took out or wrote
  anew. What both took out is out."
  {:examples {[[1 2 ["a"] ["x"]] [1 2 ["b"] ["x"]]] true, [[1 2 ["a"] ["x"]] [2 3 ["b"] ["y"]]] false
              [[1 2 [] ["x"]] [1 2 ["b"] ["x"]]] true, [[1 3 [] ["x" "y"]] [2 4 [] ["y" "z"]]] false, [[1 3 [] ["x" "y"]] [2 2 ["b"] []]] true
              [[1 1 ["a"] []] [1 1 ["b"] []]] false, [[1 2 ["a"] ["x"]] [1 1 ["b"] []]] false
              [[1 1 ["a"] []] [3 3 ["a"] []]] true, [[1 1 ["a" "b"] []] [1 1 ["a" "c"] []]] false
              [[1 2 [] ["x"]] [3 3 ["x"] []]] true}}
  [[from to added out] [from* to* added* out*]]
  (let [any-of (fn [xs ys] (boolean (some (set xs) ys)))]
    (cond (= from to from* to*) false
          ;; one put to two places, or put elsewhere here and taken out there
          (or (any-of added added*) (any-of added out*) (any-of out added*)) true
          (and (empty? added) (empty? added*)) false
          :else (and (< from to*) (< from* to)))))

(defn- taken
  "Of what follows a block, `b` before and `o` and `t` on each side, nil where that is not
  known, what does now."
  {:examples {["a" "a" "b"] "b", ["a" "b" "a"] "b", ["a" "b" "c"] "b", ["a" nil "b"] "b", ["a" "b" nil] "b", [nil nil nil] nil}}
  [b o t]
  (cond (nil? o) t, (nil? t) o, (= o b) t, :else o))

(defn- follows
  "What follows block `i` where another does, nil when it is the last, or none."
  {:examples {[{:gaps ["a" "b"]} 0] "a", [{:gaps ["a" "b"]} 1] nil, [{:gaps ["a"]} -1] nil}}
  [{:keys [gaps]} i]
  (when (< -1 i (dec (count gaps))) (gaps i)))

(defn- joined
  "The text of `parts`, {:text :before :after} each, with what is between two as the second
  says, or the first, or an empty line where they would be one so."
  {:examples {[[]] "", [[{:text "a" :after "\n"} {:text "- b"}]] "a\n- b", [[{:text "a" :after "\n"} {:text "b"}]] "a\n\nb"
              [[{:text "a" :after "\n\n"} {:text "- b" :before "\n"}]] "a\n- b"}}
  [parts]
  (apply str (:text (first parts))
         (for [[{a :text :keys [after]} {b :text :keys [before]}] (partition 2 1 parts)
               :let [apart? #(= [a b] (:blocks (blocks (str a % b))))]]
           (str (or (first (filter apart? (remove nil? [before after]))) "\n\n") b))))

(defn merged
  "Text `b` as sides `o` and `t` made it, nil where that is for someone to say: both wrote
  one block of it, or put it elsewhere, each differently. What both added at one place is
  there, `o`'s first."
  {:examples {["a\n\nb\n" "a1\n\nb\n" "a\n\nb1\n"] "a1\n\nb1\n"
              ["a\n\nb\n" "a1\n\nb\n" "a2\n\nb\n"] nil
              ["a\n\nb\n" "a\n\nb\n\nc\n" "a\n\nb\n\nd\n"] "a\n\nb\n\nc\n\nd\n"
              ["a" "a\n\nc" "a\n\nd"] "a\n\nc\n\nd"
              ["- a\n- b\n" "- a\n- b\n- c\n" "- b\n"] "- b\n- c\n"
              ["a\n\nb\n\nc\n" "a\n\nb\n" "a\n\nb\n\nx\n\nc\n"] "a\n\nb\n\nx\n"
              ["a\n\nb\n\nc\n\nd" "d\n\na\n\nb\n\nc" "a\n\nd\n\nb\n\nc"] nil
              ["a\n\nb\n\nc" "b\n\na\n\nc" "a\n\nb\n\nc1"] "b\n\na\n\nc1"
              ["a\nb\n" "a1\nb\n" "a\nb1\n"] nil
              ["" "a" "b"] nil}}
  [b o t]
  (let [[b* o* t* :as all] (map blocks [b o t])
        n (count (:blocks b*))
        [o-alike t-alike] (map #(alike (:blocks b*) (:blocks %)) [o* t*])
        edits-of (fn [side pairs]
                   (for [[from to js] (edits n (count (:blocks side)) pairs)]
                     [from to (mapv (:blocks side) js) (subvec (:blocks b*) from to) js]))
        [o-edits t-edits] (map edits-of [o* t*] [o-alike t-alike])
        [o-did t-did] (map #(map pop %) [o-edits t-edits])
        ;; what one did as the other did is no clash
        same? (every-pred (set o-did) (set t-did))]
    (when-not (or (zero? n) (some (fn [x] (some #(and (not (and (same? x) (same? %))) (clash? x %)) t-did)) o-did))
      (let [[o-at t-at] (map #(into {} %) [o-alike t-alike])
            new-in (fn [side es] (into {} (for [[from to _ _ js] es]
                                            [[from (= from to)] (for [j js] {:text ((:blocks side) j) :before (follows side (dec j)) :after (follows side j)})])))
            [o-new t-new] (map new-in [o* t*] [o-edits t-edits])
            both (fn [k] (let [xs (o-new k)] (concat xs (remove (comp (set (map :text xs)) :text) (t-new k)))))
            kept (fn [i] (when (and (o-at i) (t-at i))
                           [{:text ((:blocks b*) i) :after (taken (follows b* i) (follows o* (o-at i)) (follows t* (t-at i)))}]))
            parts (mapcat #(concat (both [% true]) (both [% false]) (kept %)) (range (inc n)))
            lead (apply taken (map :lead all))
            s (str lead (joined parts) (when (seq parts) (apply taken (map #(or (peek (:gaps %)) "") all))))]
        ;; put together they may read as others: then it is not what either wrote
        (when (= [lead (map :text parts)] ((juxt :lead :blocks) (blocks s)))
          s)))))
