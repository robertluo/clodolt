(ns robertluo.clodolt.clojure.idle
  "Names that only code that never runs defines: `(comment (def conn …))`. They
  are none of the project's, and stay text (docs/data-model.md, Units); a graph
  read before that was so has them as vars, which these take back."
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.view :as view]))

(defn- comment-call? [g node]
  (when-let [{:keys [ns name]} (when (= :list (:tag node)) (get-in g [:vars (:target-var (first (syntax/code-children node)))]))]
    (and (= "comment" name) (contains? #{"clojure.core" "cljs.core"} (get-in g [:namespaces ns :name])))))

(defn- defined
  "What `node` of graph `g` defines: [[idle? var-id]]."
  [g idle? node]
  (let [idle? (or idle? (boolean (comment-call? g node)))]
    (concat (when (= :definition (:role node)) [[idle? (:target-var node)]])
            (mapcat (partial defined g idle?) (:children node)))))

(defn record-of
  "The name of the record that `nm` may be a constructor of."
  {:examples {["->R"] "R", ["map->R"] "R", ["R"] nil, ["->"] nil}}
  [nm]
  (second (re-matches #"(?:map)?->(.+)" nm)))

(defn names
  "Those of vars `ids` of graph `g` that only code that never runs defines: a record's
  constructors too, by their names, as another definition may be said to derive them."
  [g ids]
  (if (empty? ids)
    #{}
    (let [found (group-by first (for [u (vals (:units g)), n (:items u), [idle? id] (cons [false (:var u)] (defined g false n))] [idle? id]))
          [running idle] (map #(into #{} (map second) (found %)) [false true])
          idle (into #{} (remove running) idle)
          named (into #{} (map #((juxt :ns :name) (get-in g [:vars %]))) idle)
          made? (fn [id] (let [{:keys [ns name]} (get-in g [:vars id])] (some->> name record-of (vector ns) named)))]
      (into #{} (filter #(or (idle %) (and (not (running %)) (made? %)))) ids))))

(defn- texts-joined
  "The segments of a docstring or a comment, no two texts in a row."
  {:examples {[[{:tag :text :value "a"} {:tag :text :value "b"} {:tag :link}]] [{:tag :text :value "ab"} {:tag :link}], [[]] []}}
  [segments]
  (into [] (mapcat (fn [[{:keys [tag]} :as xs]] (if (= :text tag) [{:tag :text :value (apply str (map :value xs))}] xs)))
        (partition-by #(= :text (:tag %)) segments)))

(defn unit-as-text
  "Unit `u` of graph `g` with its names of vars `ids` as the text they are written."
  [g ids {:keys [file] :as u}]
  (let [ns-id (get-in g [:files file :ns])
        written #(view/node-text g ns-id (-> % (select-keys [:role :target-var :target-ns :spelling]) (assoc :tag :symbol)))
        go (fn go [{:keys [tag children] :as n}]
             (cond
               (and (= :definition (:role n)) (not (ids (:target-var n))))
               (let [left (into [] (remove ids) (:derived n))]
                 (cond-> (dissoc n :derived) (seq left) (assoc :derived left)))
               (some ids (graph/named n))
               (let [text (written n), i (when (< 1 (count text)) (str/index-of text "/"))]
                 (cond (= :link tag) {:tag :text :value (str "[[" text "]]")}
                       (and i (pos? i)) {:tag :symbol :value text :ns (subs text 0 i) :name (subs text (inc i))}
                       :else {:tag :symbol :value text :name text}))
               (nil? children) n
               (contains? #{:doc :comment} tag)
               (let [[{:keys [value] :as x} & more :as left] (texts-joined (map go children))]
                 (if (and (= :comment tag) (= :text (:tag x)) (empty? more))
                   (-> n (dissoc :children) (assoc :value value))
                   (assoc n :children (vec left))))
               :else (assoc n :children (mapv go children))))]
    (if (some #(some ids (graph/named %)) (mapcat #(tree-seq :children :children %) (:items u)))
      (update u :items (partial mapv go))
      u)))

(defn as-text
  "Graph `after` without vars `ids`, each of their names there the text it was
  written as in graph `g`, which has them."
  ([g ids] (as-text g g ids))
  ([g after ids]
   (if (empty? ids)
     after
     (let [refer #(if (ids %) (get-in g [:vars % :name]) %)
           spelled (assoc g :files (merge (:files g) (:files after)) :requires (merge (:requires g) (:requires after)))]
       (-> after
           (update :vars #(apply dissoc % ids))
           (update :units update-vals (partial unit-as-text spelled ids))
           (update :requires update-vals
                   (partial mapv #(cond-> % (get-in % [:edge :refers]) (update-in [:edge :refers] (partial mapv refer))))))))))
