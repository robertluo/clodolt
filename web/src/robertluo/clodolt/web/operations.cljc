(ns robertluo.clodolt.web.operations
  "What the operation log says of each operation: what it was done to, and
  which branches it moved. Pure.")

(defn- moves
  "How branches went from `before` to `after`, {name change id} each: [[name from
  to]], nil where there is none."
  {:examples {[{"a" "1" "b" "2"} {"a" "1" "b" "3" "c" "4"}] [["b" "2" "3"] ["c" nil "4"]]
              [{"a" "1"} {}] [["a" "1" nil]], [nil {"a" "1"}] [["a" nil "1"]], [{"a" "1"} {"a" "1"}] []}}
  [before after]
  (vec (for [b (sort (distinct (mapcat keys [before after]))) :let [from (get before b), to (get after b)] :when (not= from to)]
         [b from to])))

(defn told
  "`ops`, newest first, each with its `:moves`; `next` is the one before the last
  of them, nil when there is none."
  {:examples {[[{:op/id "2" :op/branches {"m" "b"}} {:op/id "1" :op/branches {"m" "a"}}] nil]
              [{:op/id "2" :op/branches {"m" "b"} :moves [["m" "a" "b"]]} {:op/id "1" :op/branches {"m" "a"} :moves [["m" nil "a"]]}]
              [[{:op/branches {"m" "b"}}] {:op/branches {"m" "b"}}] [{:op/branches {"m" "b"} :moves []}]
              [[] nil] []}}
  [ops next]
  (mapv (fn [op before] (assoc op :moves (moves (:op/branches before) (:op/branches op)))) ops (concat (rest ops) [next])))

(defn named
  "The ids of the changes that `ops`, as `told` has them, name, in order."
  {:examples {[[{:op/change "c" :moves [["m" nil "a"]]} {:moves [["m" "a" "b"]]}]] ["a" "b" "c"], [[]] []}}
  [ops]
  (into [] (comp (remove nil?) (distinct)) (sort (mapcat (fn [{:keys [moves] :op/keys [change]}] (cons change (mapcat rest moves))) ops))))
