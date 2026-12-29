(ns robertluo.clodolt.runtime.kept
  "Which of the processes kept, the last used last, are taken, and which let go:
  pure. Each is a map; `:process` tells them apart.")

(defn- kind
  "What a process, or what is asked for, is of: one can become any other of its kind."
  [{:keys [home base at key]}]
  [(first key) home at base])

(defn fit
  "The process of `ps`, those `alive?`, that can become what is asked for: one
  for the same `key` first, and namespace, else the last used. All are of the
  directory `at` of the project. It goes on for
  `key`; `:was` is what it was for."
  [ps alive? {:keys [key ns] :as spec}]
  (let [fits? #(and (= (kind spec) (kind %)) (alive? %))
        near #(cond (not= key (:key %)) 0 (not= ns (:ns %)) 1 :else 2)]
    (some-> (last (sort-by near (filter fits? ps)))
            (as-> p (assoc p :was (:key p) :key key)))))

(defn without "`ps` but for `out`." [ps out]
  (let [out (into #{} (map :process) out)] (into [] (remove (comp out :process)) ps)))

(defn back "`ps` with `p` too, used at `now`." [ps p now] (conj ps (assoc p :used now)))

(defn unused "Those of `ps` not used for `ms`, `now`." [ps now ms] (filterv #(> (- now (:used %)) ms) ps))

(defn surplus
  "Those of `ps` over `n`: the longest unused of those another could stand in for, being
  of its kind, and when there are none, the longest unused."
  [ps n]
  (loop [ps ps, out []]
    (if (<= (count ps) n)
      out
      (let [of (frequencies (map kind ps))
            p (or (first (filter #(< 1 (of (kind %))) ps)) (first ps))]
        (recur (without ps [p]) (conj out p))))))
