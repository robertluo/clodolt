(ns robertluo.clodolt.web.graph
  "The change graph drawn as jj draws it (docs/web.md, History workbench):
  changes newest first, one row each, every line of descent in a lane of
  its own. Pure: rows of lanes and the lines between them; the page draws
  them.")

(defn line
  "The ids of the changes after `from` up to `to`, newest first, when they are
  one line, each with one parent; nil otherwise. `changes` as `rows` has them."
  [changes from to]
  (let [parents (into {} (map (juxt :change/id :change/parents)) changes)
        [above below] (split-with #(not= from %)
                                  (take-while some? (iterate #(let [[p & more] (parents %)] (when-not more p)) to)))]
    (when (and (seq above) (seq below)) (vec above))))

(defn rows
  "The rows of `changes` (newest first, each {:change/id :change/parents}).
  A row is {:change c :lane i :lanes n :lines [[from to] ...]}: the change's
  lane, how many lanes the row spans, and its lines, each from a point to
  another, a point [lane y] with y 0 (the row's top), 0.5 (the change) or
  1 (its bottom). A parent not among `changes` ends its line at the
  change."
  [changes]
  (let [shown (set (map :change/id changes))]
    (loop [[c & more] changes, lanes [], out []]
      (if-not c
        out
        (let [id (:change/id c)
              ps (filterv shown (:change/parents c))
              hits (set (keep-indexed (fn [i l] (when (= l id) i)) lanes))
              n (if (seq hits) (apply min hits) (count lanes))
              above (if (seq hits) lanes (conj lanes id))
              ;; below: the change's lane goes on with its first parent,
              ;; unless another lane already does; its other parents get
              ;; lanes of their own, at the end; other lanes reaching the
              ;; change end there
              [p0 & others] ps
              taken (set (keep-indexed (fn [i l] (when-not (or (= i n) (hits i)) l)) above))
              slots (vec (map-indexed (fn [i l]
                                        (cond (= i n) (when (and p0 (not (taken p0))) p0)
                                              (hits i) nil
                                              :else l))
                                      above))
              extra (vec (distinct (remove (set slots) others)))
              below (into (vec (remove nil? slots)) extra)
              position (fn [i] (count (remove nil? (subvec slots 0 i))))
              at-below (fn [l] (first (keep-indexed (fn [j x] (when (= x l) j)) below)))
              lines (vec (concat
                          ;; lanes passing by, maybe moving left
                          (for [i (range (count above))
                                :when (and (not= i n) (not (hits i)))]
                            [[i 0] [(position i) 1]])
                          ;; lanes reaching the change
                          (for [i (range (count lanes)) :when (or (= i n) (hits i))]
                            [[i 0] [n 0.5]])
                          ;; the change to its parents
                          (for [p ps :let [j (at-below p)] :when j]
                            [[n 0.5] [j 1]])))]
          (recur more below (conj out {:change id :lane n :lanes (max (count above) (count below) 1) :lines lines})))))))
