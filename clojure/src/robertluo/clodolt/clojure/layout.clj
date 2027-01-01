(ns robertluo.clodolt.clojure.layout
  "Two texts of code: whether they say the same, and one laid out as the other is."
  (:require [rewrite-clj.node :as rn]
            [rewrite-clj.parser :as rp]
            [robertluo.clodolt.clojure.syntax :as syntax]))

(defn same-code?
  "Whether texts `a` and `b` differ in layout only."
  {:examples '{["(f x)" "(f\n  x)"] true
               ["(f x)" "(f y)"] false
               ["(f x)" ";; F\n(f x)"] false}}
  [a b]
  (= (syntax/parse a) (syntax/parse b)))

(defn- pieces
  "The top-level forms of `text`, each {:gap :form}, `:gap` being the space
  and the comments before it; the last is what follows them all, with no
  `:form`."
  [text]
  (let [form? #(not (#{:whitespace :newline :comma :comment} (rn/tag %)))]
    (loop [nodes (rn/children (rp/parse-string-all text)), out []]
      (let [[gap [form & more]] (split-with (complement form?) nodes)
            piece {:gap (apply str (map rn/string gap)) :said (mapv rn/string (filter #(= :comment (rn/tag %)) gap))}]
        (if form
          (recur more (conj out (assoc piece :form (rn/string form))))
          (conj out piece))))))

(defn- ns-form? [node] (and (= :list (:tag node)) (= "ns" (:value (first (syntax/code-children node))))))

(defn- code-in "The top-level forms of parsed `nodes`, comments and the ns form aside." [nodes]
  (remove #(or (= :comment (:tag %)) (ns-form? %)) nodes))

(defn- laid-as
  "Text `theirs` with what is in text `ours` too as `ours` writes it: each
  top-level form, and the space before it where the comments there are the
  same. `said` is what `ours` says as `theirs` would write it, where that is
  known: an ns form may be written in other ways that say the same. Nil when
  `ours` does not read."
  [ours said theirs]
  (try
    (let [own (pieces ours)
          as-said (when said (pieces said))
          code #(some-> (:form %) syntax/parse)
          same (if (= (count own) (count as-said))
                 (for [[a b] (map vector own as-said) :when (and (code b) (ns-form? (first (code a))) (ns-form? (first (code b))))] [(code b) a])
                 [])
          pool (reduce (fn [m [k piece]] (update m k (fnil conj []) piece))
                       {} (concat (map (juxt code identity) own) (remove (fn [[k a]] (= k (code a))) same)))]
      (->> (let [new (pieces theirs)]
             ;; a form that changed is where it was, as long as there are as many
             (map vector new (if (= (count own) (count new)) own (repeat nil))))
           (reduce (fn [[out pool] [{:keys [gap said form] :as piece} there]]
                     (let [k (code piece), [hit & more] (get pool k), near (or hit there)
                           gap (if (and near (= said (:said near)) (= (empty? gap) (empty? (:gap near)))) (:gap near) gap)]
                       [(conj out gap (or (:form hit) form)) (assoc pool k more)]))
                   [[] pool])
           first
           (apply str)))
    (catch Exception _ nil)))

(defn keep-layout
  "Text `theirs`, with the top-level forms it shares with text `ours` as
  `ours` lays them out, and the space between them; `said` as in `laid-as`. As
  it is where that would say something else, or `ours` does not read."
  {:examples '{["(f  x)\n\n\n(g)" nil "(f x)\n\n(h)"] "(f  x)\n\n\n(h)"
               ["(f" nil "(f x)"] "(f x)"}}
  [ours said theirs]
  (let [laid (laid-as ours said theirs)]
    (if (and laid (= (code-in (syntax/parse theirs)) (code-in (syntax/parse laid)))) laid theirs)))
