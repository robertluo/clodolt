(ns robertluo.clodolt.web.diff
  "What changed between two versions of a form (docs/web.md, Review): the
  nodes of the old that are gone or changed, and of the new that are new or
  changed, as paths (as `web.layout` gives them), so a page can mark them.
  Items of a collection are matched by a longest common subsequence;
  unmatched items facing each other are compared in turn, the rest are
  removed or added whole. Text (other files) is compared by lines."
  (:require [clojure.string :as str]))

(defn- int-table [n] #?(:clj (int-array n) :cljs (js/Int32Array. n)))

(defn aligned
  "Vector `xs` against `ys`: `[[op item]]`, op `:same`, `:del` (only in xs) or
  `:add` (only in ys); nil when comparing what differs takes more than `most`
  steps."
  [xs ys most]
  (let [p (count (take-while true? (map = xs ys)))
        q (count (take-while true? (map = (rseq (subvec xs p)) (rseq (subvec ys p)))))
        xm (subvec xs p (- (count xs) q)) ym (subvec ys p (- (count ys) q))
        n (count xm) m (count ym) w (inc m)]
    (when (<= (* n m) most)
      (let [t (int-table (* (inc n) w))
            at (fn [i j] (aget ^ints t (+ (* i w) j)))]
        (doseq [i (range (dec n) -1 -1) j (range (dec m) -1 -1)]
          (aset ^ints t (+ (* i w) j)
                (int (if (= (xm i) (ym j)) (inc (at (inc i) (inc j))) (max (at (inc i) j) (at i (inc j)))))))
        (let [mid (loop [i 0 j 0 out (transient [])]
                    (cond
                      (and (= i n) (= j m)) (persistent! out)
                      (= i n) (recur i (inc j) (conj! out [:add (ym j)]))
                      (= j m) (recur (inc i) j (conj! out [:del (xm i)]))
                      (= (xm i) (ym j)) (recur (inc i) (inc j) (conj! out [:same (xm i)]))
                      (>= (at (inc i) j) (at i (inc j))) (recur (inc i) j (conj! out [:del (xm i)]))
                      :else (recur i (inc j) (conj! out [:add (ym j)]))))
              same #(vector :same %)]
          (vec (concat (map same (subvec xs 0 p)) mid (map same (subvec xs (- (count xs) q))))))))))

(defn lines
  "Text `a` against text `b`, line by line, as `aligned` has it, either nil where
  there is none; nil when what differs is too large to compare here."
  {:examples {["a" "a\nb"] [[:same "a"] [:add "b"]], [nil "a\nb"] [[:add "a"] [:add "b"]], ["" nil] [[:del ""]]}}
  [a b]
  (let [of #(if % (str/split-lines %) [])] (aligned (of a) (of b) 4000000)))

(defn numbered
  "Line diff `ls`, each line with its number in the old and in the new text, nil
  where it is not in it."
  {:examples {[[[:same "a"] [:del "b"] [:add "c"] [:same "d"]]] [[:same "a" 1 1] [:del "b" 2 nil] [:add "c" nil 2] [:same "d" 3 3]]}}
  [ls]
  (loop [[[op x] & more :as ls] (seq ls), i 1, j 1, out []]
    (if-not ls
      out
      (let [old? (not= :add op), new? (not= :del op)]
        (recur more (cond-> i old? inc) (cond-> j new? inc) (conj out [op x (when old? i) (when new? j)]))))))

(defn- joined
  "`words`, [changed? text] each, with those alike beside each other as one, a space
  between two that changed being of them."
  [words]
  (let [spaced (map (fn [[was] [c? t] [next]] [(boolean (or c? (and was next (str/blank? t)))) t])
                    (cons nil words) words (concat (rest words) [nil]))]
    (vec (for [run (partition-by first spaced)] [(ffirst run) (apply str (map second run))]))))

(defn words
  "What differs between lines `a` and `b`, by words: [of-a of-b], each as [changed?
  text] in order; nil where too little is the same for that to tell anything."
  {:examples {["a: 400; // x" "a: 350; // x"] [[[false "a: "] [true "400"] [false "; // x"]] [[false "a: "] [true "350"] [false "; // x"]]]
              ["on the first day" "on a new day"] [[[false "on "] [true "the first"] [false " day"]] [[false "on "] [true "a new"] [false " day"]]]
              ["f(a)" "f(a, b)"] [[[false "f(a)"]] [[false "f(a"] [true ", b"] [false ")"]]]
              ["one two" "three four"] nil, ["" "a"] nil}}
  [a b]
  (let [[as bs] (map #(vec (re-seq #"(?u)[\p{L}\p{N}_]+|\s+|[^\p{L}\p{N}_\s]" %)) [a b])
        size #(transduce (comp (remove str/blank?) (map count)) + %)
        ds (aligned as bs 250000)
        same (size (keep (fn [[op x]] (when (= :same op) x)) ds))]
    (when (and ds (pos? same) (<= (* 0.4 (+ (size as) (size bs))) (* 2 same)))
      (vec (for [side [:del :add]] (joined (for [[op x] ds :when (#{:same side} op)] [(= side op) x])))))))

(defn worded
  "Lines `ls`, as `numbered`, each that took the place of another with what differs
  between the two, by `words`: of some removed and some added at one place, the
  first against the first, and so on."
  {:examples {[[[:del "a b" 1 nil] [:del "c" 2 nil] [:add "a d" nil 1] [:same "e" 3 2]]]
              [[:del "a b" 1 nil [[false "a "] [true "b"]]] [:del "c" 2 nil] [:add "a d" nil 1 [[false "a "] [true "d"]]] [:same "e" 3 2]]}}
  [ls]
  (vec (mapcat (fn [run]
                 (if (= :same (ffirst run))
                   run
                   (let [{:keys [del add]} (group-by first run), pairs (map #(words (second %1) (second %2)) del add)
                         with (fn [xs side] (map-indexed (fn [i x] (if-let [ws (nth (nth pairs i nil) side nil)] (conj x ws) x)) xs))]
                     (concat (with del 0) (with add 1)))))
               (partition-by #(= :same (first %)) ls))))

(defn hunks
  "What of line diff `ls` to show: the lines that differ with `context` lines
  around them; `[:gap n at]` for n lines left out, `at` naming the place. Of those,
  `opened`, {at how-many}, says how many more are shown next to what differs, on
  either side."
  {:examples {[[[:same "a"] [:same "b"] [:same "c"] [:add "d"] [:same "e"] [:same "f"]] 1] [[:gap 2 0] [:same "c"] [:add "d"] [:same "e"] [:gap 1 5]]
              [[[:same "a"] [:same "b"] [:same "c"] [:add "d"] [:same "e"] [:same "f"]] 1 {0 1, 5 9}] [[:gap 1 0] [:same "b"] [:same "c"] [:add "d"] [:same "e"] [:same "f"]]
              [[[:add "a"] [:same "b"] [:same "c"] [:same "d"] [:add "e"]] 0 {1 1}] [[:add "a"] [:same "b"] [:gap 1 1] [:same "d"] [:add "e"]]}}
  ([ls context] (hunks ls context {}))
  ([ls context opened]
   (let [n (count ls)
         near (into #{} (for [[i [op]] (map-indexed vector ls) :when (not= :same op)
                              k (range (max 0 (- i context)) (min n (+ i context 1)))]
                          k))]
     (vec (mapcat (fn [run]
                    (let [at (first run), end (inc (peek run)), more (get opened at 0)
                          ;; at the start and at the end of a text one side only is next to what differs
                          from (if (near at) end (min end (+ at (if (and (zero? at) (< end n)) 0 more))))
                          to (if (near at) end (max from (- end (if (= end n) 0 more))))]
                      (concat (subvec ls at from) (when (< from to) [[:gap (- to from) at]]) (subvec ls to end))))
                  (map vec (partition-by (comp boolean near) (range n))))))))

(defn- lcs
  "Index pairs [i j] of a longest common subsequence of `xs` and `ys`."
  [xs ys]
  (let [xs (vec xs) ys (vec ys) n (count xs) m (count ys)
        t (reduce (fn [t [i j]]
                    (assoc-in t [i j] (if (= (xs i) (ys j))
                                        (inc (get-in t [(inc i) (inc j)] 0))
                                        (max (get-in t [(inc i) j] 0) (get-in t [i (inc j)] 0)))))
                  {}
                  (for [i (range (dec n) -1 -1) j (range (dec m) -1 -1)] [i j]))]
    (loop [i 0 j 0 out []]
      (cond
        (or (= i n) (= j m)) out
        (= (xs i) (ys j)) (recur (inc i) (inc j) (conj out [i j]))
        (>= (get-in t [(inc i) j] 0) (get-in t [i (inc j)] 0)) (recur (inc i) j out)
        :else (recur i (inc j) out)))))

(declare walk)

(defn- mark [acc side path] (update acc side conj path))

(defn- walk-seq
  "Items `as` (at `pa`, a path to a vector) against `bs` (at `pb`)."
  [acc as bs pa pb]
  (let [matched (conj (lcs as bs) [(count as) (count bs)])]
    (loop [[[i j] & more] matched, pi 0, pj 0, acc acc]
      (if-not i
        acc
        (let [olds (range pi i) news (range pj j)
              k (min (count olds) (count news))
              acc (reduce (fn [acc [x y]] (walk acc (nth as x) (nth bs y) (conj pa x) (conj pb y)))
                          acc (map vector (take k olds) (take k news)))
              acc (reduce #(mark %1 :old (conj pa %2)) acc (drop k olds))
              acc (reduce #(mark %1 :new (conj pb %2)) acc (drop k news))]
          (recur more (inc i) (inc j) acc))))))

(def ^:private single
  {:quote [:node/form] :syntax-quote [:node/form] :unquote [:node/form] :unquote-splicing [:node/form]
   :var [:node/form] :deref [:node/form] :eval [:node/form] :discard [:node/form] :tagged [:node/form]
   :meta [:meta/value :node/form]})

(defn- walk [acc a b pa pb]
  (let [ka (:node/kind a) kb (:node/kind b)]
    (cond
      (= a b) acc
      (not= ka kb) (-> acc (mark :old pa) (mark :new pb))
      (and (contains? a :node/items) (= (dissoc a :node/items) (dissoc b :node/items)))
      (walk-seq acc (:node/items a) (:node/items b) (conj pa :node/items) (conj pb :node/items))
      (and (single ka) (= (apply dissoc a (single ka)) (apply dissoc b (single ka))))
      (reduce (fn [acc k] (walk acc (get a k) (get b k) (conj pa k) (conj pb k))) acc (single ka))
      :else (-> acc (mark :old pa) (mark :new pb)))))

(defn diff
  "What changed from node `a` to node `b`: {:old #{path} :new #{path}},
  paths from the nodes (`[]` the whole node)."
  [a b]
  (walk {:old #{} :new #{}} a b [] []))

(defn diff-unit
  "What changed from unit entity `a` to `b` (definitions, methods,
  extensions: `prefix` \"definition\"…): paths from the entity, as
  `web.code/unit-parts` names its parts."
  [prefix a b]
  (let [k #(keyword prefix %)
        acc {:old #{} :new #{}}
        acc (walk-seq acc (get a (k "before") []) (get b (k "before") []) [(k "before")] [(k "before")])
        acc (walk-seq acc (get a (k "after") []) (get b (k "after") []) [(k "after")] [(k "after")])
        fa (get a (k "form")) fb (get b (k "form"))]
    (cond
      (and fa fb) (walk acc fa fb [(k "form")] [(k "form")])
      fa (mark acc :old [(k "form")])
      fb (mark acc :new [(k "form")])
      :else acc)))

(defn marked?
  "Whether `path` is marked in `paths` (it, or a node holding it)."
  [paths path]
  (boolean (some #(= % (subvec path 0 (min (count path) (count %)))) (filter #(<= (count %) (count path)) paths))))
