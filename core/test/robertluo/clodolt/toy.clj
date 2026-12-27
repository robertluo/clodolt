(ns robertluo.clodolt.toy
  "A project for tests of pure logic: the code of a commit is a small map, {name
  text}, and merging it is this file's. What `changes` and `writes` are given for
  the world; nothing here is stored."
  (:require [clojure.test :refer [is]]
            [robertluo.clodolt.changes :as changes])
  (:import (java.util Date)))

(defn code-at [s c] (:snapshot (changes/commit s c)))

(defn merge-maps
  "Three-way: what both sides changed otherwise is #{ours theirs}, a conflict."
  [base ours theirs _]
  (let [graph (into {} (for [k (distinct (mapcat keys [base ours theirs]))
                             :let [[b o t] (map k [base ours theirs])
                                   x (cond (= o t) o (= b o) t (= b t) o :else (into #{} (mapcat #(if (set? %) % [(or % "gone")])) [o t]))]
                             :when x]
                         [k x]))]
    {:graph graph :report {:conflicts (filterv set? (vals graph))}}))

(defn change-id
  "The `n`th: kkk…, lll…; then ones that end otherwise."
  [n]
  (let [letter #(nth "klmnopqrstuvwx" (mod % 14))]
    (apply str (concat (repeat 30 (letter n)) (if (< n 14) (repeat 2 (letter n)) [(letter (quot n 14)) "z"])))))

(defn world
  "The `env` of a test: change ids are k…, l…, m…, in turn, the first `from` left
  out."
  ([] (world 0))
  ([from]
   (let [n (atom (dec from))]
     {:graph-at code-at
      :hold (fn [s _ g] [s {:snapshot g :code (pr-str (into (sorted-map) (update-vals g #(if (set? %) (sort %) %))))}])
      :merge merge-maps
      :violations (constantly [])
      :no-code "none"
      :new-change-id #(change-id (swap! n inc))
      :author {:name "ann" :email "ann@x"}
      :now (Date. 1000)
      :immutable #{"main"}})))

(def start
  "A project: `main` at a commit holding two things, on the root."
  (let [[s root] (changes/with-commit {} {:code "none" :snapshot {} :parents [] :change (apply str (repeat 32 "z"))
                                          :description "" :author "" :email "" :date (Date. 0)})
        [s main] (changes/with-commit s {:code "start" :snapshot {:f "f" :g "g"} :parents [root] :change (apply str (repeat 32 "y"))
                                         :description "Start" :author "ann" :email "" :date (Date. 1)})]
    (assoc s :heads {"main" main} :ops [{:id "00000000-init" :kind :init :heads {"main" main} :changes []}])))

(defn does
  "State `s` after operations, each [operation & arguments]; `:logged` ones are
  in its log."
  [env s & operations]
  (reduce (fn [s [f & args]]
            (let [stepped (:state (changes/step s #(apply f env % args)))
                  [s] (changes/finished s stepped {:id (str "op-" (count (force (:ops s))) "-aaaaaa") :user "ann"})]
              s))
          s operations))

(defn of [s change] (some #(when (= change (:change %)) %) (vals (changes/commits s))))
(defn code [s change] (:snapshot (of s change)))
(defn parent [s change] (:change (changes/commit s (first (:parents (of s change))))))
(defn hidden [s] (set (filter changes/hidden? (keys (changes/heads s)))))
(defn put-in [k v] #(assoc % k v))
(defn undo [_ s] (changes/undo s))
(defn restore [_ s id] (changes/restore s id))

(def k (change-id 0))
(def l (change-id 1))
(def m (change-id 2))

(defn two-changes
  "K on main, editing :f; L on K, editing :g."
  [env]
  (does env start
        [changes/new-change ["main"] "Edit f"] [changes/amend k (put-in :f "f2") nil]
        [changes/new-change [k] "Edit g"] [changes/amend l (put-in :g "g2") nil]))

(defmacro refused [re & body] `(is (~'thrown-with-msg? clojure.lang.ExceptionInfo ~re ~@body)))
