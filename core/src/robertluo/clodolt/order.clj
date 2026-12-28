(ns robertluo.clodolt.order
  "Fractional index keys: strings that order siblings, so that inserting one
  between two others writes one row and leaves the others alone.

  A key is a non-empty string of base-62 digits (0-9, A-Z, a-z, in ASCII
  order) read as a fraction 0.d1d2d3..., never ending in \"0\". Keys compare
  as plain strings (`compare` here, a binary collation in SQL)."
  (:require [clojure.string :as str]))

(def ^:private digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")
(def ^:private base (count digits))

(defn- digit [s i] (.indexOf ^String digits (int (.charAt ^String s i))))
(defn- ch [d] (.charAt ^String digits d))

(defn between
  "A key strictly between keys `a` and `b`; nil `a` means the start, nil `b`
  the end. Requires a < b."
  [a b]
  (when (and a b (not (neg? (compare a b))))
    (throw (ex-info "Keys out of order" {:a a :b b})))
  (let [sb (StringBuilder.)]
    (loop [i 0, bounded? (some? b)]
      (let [da (if (and a (< i (count a))) (digit a i) 0)
            ;; b is never exhausted before the first digit where a and b differ
            db (if bounded? (digit b i) base)]
        (cond
          (= da db) (do (.append sb (ch da)) (recur (inc i) bounded?))
          (> (- db da) 1) (str (.append sb (ch (quot (+ da db) 2))))
          ;; adjacent digits: keep a's digit and go above the rest of a
          :else (do (.append sb (ch da)) (recur (inc i) false)))))))

(defn spread
  "`n` keys in ascending order, evenly spaced, as short as they can be."
  [n]
  (if (zero? n)
    []
    (let [width (loop [w 1, cap base] (if (> cap n) w (recur (inc w) (* cap base))))
          cap (long (Math/pow base width))
          step (quot cap (inc n))]
      (mapv (fn [i]
              (let [chars (loop [v (* (inc i) step), w width, out ()]
                            (if (zero? w) out (recur (quot v base) (dec w) (cons (ch (rem v base)) out))))
                    s (apply str chars)]
                ;; trailing zeros add nothing to the fraction
                (str/replace s #"0+$" "")))
            (range n)))))

(defn- ^{:impure false} jitter
  "Key `k` with two random digits appended: still between the same keys, and
  unlikely to equal a key another branch made at the same place."
  [k]
  (str k (ch (rand-int base)) (ch (inc (rand-int (dec base))))))

(defn- fill
  "`n` ascending keys strictly between `a` and `b` (either may be nil)."
  [a b n]
  (if (zero? n)
    []
    (let [mid (jitter (between a b))
          left (quot n 2)]
      (vec (concat (fill a mid left) [mid] (fill mid b (- n left 1)))))))

(defn keep-or-fill
  "Keys for items in order, given the key each had (or nil, for a new item):
  existing keys are kept as long as they ascend, the others are made between
  their neighbours. With no existing key at all, as `spread`."
  [existing]
  (if (every? nil? existing)
    (spread (count existing))
    (let [kept (loop [[k & more :as ks] existing, prev nil, out []]
                 (if (empty? ks)
                   out
                   (let [keep? (and k (or (nil? prev) (pos? (compare k prev))))]
                     (recur more (if keep? k prev) (conj out (when keep? k))))))]
      (loop [i 0, prev nil, out []]
        (if (= i (count kept))
          out
          (if-let [k (nth kept i)]
            (recur (inc i) k (conj out k))
            (let [j (or (some #(when (nth kept %) %) (range i (count kept))) (count kept))
                  ks (fill prev (when (< j (count kept)) (nth kept j)) (- j i))]
              (recur j (peek ks) (into out ks)))))))))
