(ns robertluo.clodolt.web.within
  "What differs within a value that is data, part by part, each by its path. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.diff :as diff]))

(declare changes)

(defn- in-map [was is]
  (for [k (sort-by pr-str (distinct (mapcat keys [was is])))
        c (cond (not (contains? was k)) [{:path [] :is (get is k)}]
                (not (contains? is k)) [{:path [] :was (get was k)}]
                :else (changes (get was k) (get is k)))]
    (update c :path #(into [k] %))))

(defn- in-set [was is]
  (concat (for [x (sort-by pr-str (remove is was))] {:path [] :was x}) (for [x (sort-by pr-str (remove was is))] {:path [] :is x})))

(defn- in-vector
  "Elements that took the place of others are compared with them; one that was taken
  out is at the place it had, all else at the place it has."
  [was is]
  (loop [ops (or (diff/aligned was is 200000) (concat (repeat (count was) [:del]) (repeat (count is) [:add]))), i 0, j 0, out []]
    (if-let [[op] (first ops)]
      (if (= :same op)
        (recur (next ops) (inc i) (inc j) out)
        (let [run (take-while #(not= :same (first %)) ops)
              n (count (filter #(= :del (first %)) run)), m (- (count run) n), k (min n m)]
          (recur (drop (+ n m) ops) (+ i n) (+ j m)
                 (-> out
                     (into (mapcat (fn [d] (map (fn [c] (update c :path #(into [(+ j d)] %))) (changes (nth was (+ i d)) (nth is (+ j d)))))) (range k))
                     (into (map (fn [d] {:path [(+ i d)] :was (nth was (+ i d))})) (range k n))
                     (into (map (fn [d] {:path [(+ j d)] :is (nth is (+ j d))})) (range k m))))))
      out)))

(defn changes
  "What differs between data `was` and `is`: [{:path :was :is}], one of the two
  absent where there was, or is, nothing. What is in a set has the set's path."
  {:examples {[{:a 1 :b [1 2]} {:a 2 :b [1 2 3]}] [{:path [:a] :was 1 :is 2} {:path [:b 2] :is 3}]
              [{:a nil} {}] [{:path [:a] :was nil}]
              [[{:x 1 :y 1} 5] [0 {:x 2 :y 1} 5]] [{:path [0] :was {:x 1 :y 1} :is 0} {:path [1] :is {:x 2 :y 1}}]
              [[1 2 3] [1 3]] [{:path [1] :was 2}]
              [#{1 2} #{2 3}] [{:path [] :was 1} {:path [] :is 3}]
              [{:a {:b 1}} {:a [1]}] [{:path [:a] :was {:b 1} :is [1]}]
              [1 1] [], [1 2] [{:path [] :was 1 :is 2}]}}
  [was is]
  (vec (cond (= was is) nil
             (and (map? was) (map? is)) (in-map was is)
             (and (set? was) (set? is)) (in-set was is)
             (and (sequential? was) (sequential? is)) (in-vector (vec was) (vec is))
             :else [{:path [] :was was :is is}])))

(defn place "`path` as it is written." {:examples {[[:checks 0 "a b"]] ":checks 0 \"a b\"", [[]] ""}}
  [path]
  (str/join " " (map pr-str path)))
