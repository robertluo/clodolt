(ns robertluo.clodolt.web.graph
  "The change graph drawn as jj draws it (docs/web.md, History workbench):
  changes newest first, one row each, every line of descent in a lane of
  its own. Pure: rows of lanes and the lines between them; the page draws
  them.")

(defn line-of
  "The line of changes that `text` names, as the API looks it up: what
  `line-text` says of it. Nil, all changes, when it names none."
  {:examples {["branch main"] {:branch/name "main"}, ["change kmoq"] {:change/id "kmoq"}, [""] nil}}
  [text]
  (when-let [[_ kind at] (re-matches #"(branch|change) (.+)" text)]
    {(case kind "branch" :branch/name "change" :change/id) at}))

(defn line-text
  {:examples {[{:branch/name "main"}] "branch main", [{:change/id "kmoq"}] "change kmoq", [nil] ""}}
  [{branch :branch/name change :change/id}]
  (cond branch (str "branch " branch) change (str "change " change) :else ""))

(defn line
  "The ids of the changes after `from` up to `to`, newest first, when they are
  one line, each with one parent; nil otherwise. `changes` as `rows` has them."
  [changes from to]
  (let [parents (into {} (map (juxt :change/id :change/parents)) changes)
        [above below] (split-with #(not= from %)
                                  (take-while some? (iterate #(let [[p & more] (parents %)] (when-not more p)) to)))]
    (when (and (seq above) (seq below)) (vec above))))

(defn versions
  "`changes`, each with the `:node` it is in the graph, its id, or, of one that
  is there in several versions, its commit; and the nodes `:on` which it is, its
  parents'."
  {:examples {[[{:change/id "b" :change/parents ["a"]} {:change/id "a" :change/parents []}]]
              [{:change/id "b" :change/parents ["a"] :node "b" :on ["a"]} {:change/id "a" :change/parents [] :node "a" :on []}]
              [[{:change/id "b" :change/commit "3" :change/parents ["a"] :change/parent-commits ["1"]}
                {:change/id "a" :change/commit "2" :change/parents []} {:change/id "a" :change/commit "1" :change/parents []}]]
              [{:change/id "b" :change/commit "3" :change/parents ["a"] :change/parent-commits ["1"] :node "b" :on ["1"]}
               {:change/id "a" :change/commit "2" :change/parents [] :node "2" :on []}
               {:change/id "a" :change/commit "1" :change/parents [] :node "1" :on []}]}}
  [changes]
  (let [times (frequencies (map :change/id changes))
        node (fn [id commit] (if (< 1 (times id 0)) (or commit id) id))]
    (mapv (fn [{:change/keys [id commit parents parent-commits] :as c}]
            (assoc c :node (node id commit) :on (vec (map-indexed (fn [i p] (node p (get parent-commits i))) parents))))
          changes)))

(defn rows
  "The rows of `changes` (newest first, each {:node :on}, as `versions` has
  them). A row is {:change node :lane i :lanes n :lines [[from to] ...]}: the
  change's lane, how many lanes the row spans, and its lines, each from a point
  to another, a point [lane y] with y 0 (the row's top), 0.5 (the change) or 1
  (its bottom). A parent not among `changes` ends its line at the change, or,
  when there are `more?` changes than these, goes on below them."
  ([changes] (rows changes false))
  ([changes more?]
   (let [shown (if more? (constantly true) (set (map :node changes)))]
     (loop [[c & more] changes, lanes [], out []]
       (if-not c
         out
         (let [id (:node c)
               ps (filterv shown (:on c))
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
           (recur more below (conj out {:change id :lane n :lanes (max (count above) (count below) 1) :lines lines}))))))))
