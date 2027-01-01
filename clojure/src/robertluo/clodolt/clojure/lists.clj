(ns robertluo.clodolt.clojure.lists
  "Lists whose order counts, each item in them once, and how two sides of one are merged:
  pure (docs/data-model.md, Kinds).")

(defn- longest-rising
  "The longest part of the numbers `xs` that rises, as a set."
  {:examples {[[0 1 2]] #{0 1 2}, [[1 2 0]] #{1 2}, [[3 0 4 1 2]] #{0 1 2}, [[]] #{}}}
  [xs]
  ;; what the best part of each length ends with, and that part
  (let [ends (reduce (fn [ends x]
                       (let [part (conj (or (some-> (first (rsubseq ends < x)) val) ()) x)
                             more (some-> (first (subseq ends > x)) key)]
                         (assoc (cond-> ends more (dissoc more)) x part)))
                     (sorted-map) xs)]
    (set (some-> (last ends) val))))

(defn- moved
  "Which items of `side`, all of them in `base`, do not stand there as in
  `base`."
  {:examples {[[:a :b :c] [:a :b :c]] #{}, [[:a :b :c] [:c :a :b]] #{:c}, [[:a :b :c] [:b :c]] #{}}}
  [base side]
  (let [at (zipmap base (range)), stay (longest-rising (map at side))]
    (into #{} (remove (comp stay at)) side)))

(defn- before-each
  "What each item of `xs` stands after: {item item}, nil for the first."
  {:examples {[[:a :b]] {:a nil, :b :a}, [[]] {}}}
  [xs]
  (zipmap xs (cons nil xs)))

(defn- put-after
  "`xs` with `x` after `item`, at the start for nil, and after those `ours?`
  that follow it."
  {:examples {[[:a :b] #{} :x :a] [:a :x :b], [[:a :b] #{} :x nil] [:x :a :b], [[:a :o :b] #{:o} :x :a] [:a :o :x :b]}}
  [xs ours? x item]
  (let [[before after] (split-at (if (nil? item) 0 (inc (count (take-while #(not= item %) xs)))) xs)
        [first-ones rest-ones] (split-with ours? after)]
    (vec (concat before first-ones [x] rest-ones))))

(defn moved-apart
  "What both sides of list `b` moved, to stand after different items: runs of
  items, one that both have right after another being in its run."
  {:examples {[[1 2 3 4] [4 1 2 3] [1 4 2 3]] [[4]]
              [[1 2 3 4] [4 1 2 3] [4 1 2 3]] []
              [[1 2 3 4] [4 1 2 3] [1 3 2 4]] []
              [[1 2 3 4 5 6 7] [6 7 1 2 3 4 5] [1 2 6 7 3 4 5]] [[6 7]]
              [nil [1 2] [2 1]] []}}
  [b o t]
  (let [[b? o? t?] (map set [b o t])
        [b* o* t*] (map (fn [xs] (filterv #(and (b? %) (o? %) (t? %)) xs)) [b o t])
        [o-moved t-moved] (map (partial moved b*) [o* t*])
        [o-after t-after] (map before-each [o* t*])]
    (reduce (fn [runs x]
              (cond (not (and (o-moved x) (t-moved x))) runs
                    (not= (o-after x) (t-after x)) (conj runs [x])
                    (and (seq runs) (= (o-after x) (peek (peek runs)))) (conj (pop runs) (conj (peek runs) x))
                    :else runs))
            [] o*)))

(defn merged
  "What two sides made of list `b`: [list clash?]. What either added is there,
  after what it stands after, `o`'s before `t`'s; what either took out is not;
  what one moved is where it moved it. One both moved, to stand after
  different items, is a clash, `o`'s place standing."
  {:examples {[[1 2 3] [1 4 2 3] [1 2 3 5]] [[1 4 2 3 5] false]
              [[1 2] [1 3 2] [1 4 2]] [[1 3 4 2] false]
              [[1 2 3] [1 3] [3 1 2]] [[3 1] false]
              [[1 2 3 4] [4 1 2 3] [1 3 2 4]] [[4 1 3 2] false]
              [[1 2 3 4] [4 1 2 3] [1 4 2 3]] [[4 1 2 3] true]
              [[1 2] [] [1 2 3]] [[3] false]
              [nil [1 2] [3 1]] [[3 1 2] false]}}
  [b o t]
  (let [[b? o? t?] (map set [b o t])
        out? (fn [x] (and (b? x) (not (and (o? x) (t? x)))))
        of-all (fn [xs] (filterv #(and (b? %) (o? %) (t? %)) xs))
        [b* o* t*] (map of-all [b o t])
        [o-moved t-moved] (map (partial moved b*) [o* t*])
        ;; what both sides have is placed by `o`, unless only `t` moved it
        by-t? (fn [x] (if (b? x) (and (t-moved x) (not (o-moved x))) (not (o? x))))
        ours? (complement t?)
        there (vec (remove #(or (out? %) (by-t? %)) o))]
    [(first (reduce (fn [[xs item] x]
                      (cond (out? x) [xs item]
                            (by-t? x) [(put-after xs ours? x item) x]
                            :else [xs x]))
                    [there nil] t))
     (boolean (seq (moved-apart b o t)))]))
