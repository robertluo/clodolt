(ns robertluo.clodolt.runtime.loader.pull
  "What a pattern takes out of a value: pure. Runs under another name in a process, and
  lasagna too, so as not to clash with the project's."
  (:require [robertluo.clodolt.runtime.loader.tell :as tell]
            [sg.flybot.lasagna.pattern.impl :as lasagna]))

(defn to-the-end
  "`pattern` with the last of each sequence, where it takes any number, taking all at
  once: it is to reach the end anyway, and lasagna else tries each length, which for
  some thousands of items takes seconds. Functions in it stay as they are."
  {:examples {['[?_ ?x*]] '[?_ ?x*!], ['{:a [?_* {:b [?c+]} ?_*]}] '{:a [?_* {:b [?c+!]} ?_*!]}, ['[?x*!]] '[?x*!], ['[?x ?y?]] '[?x ?y?]
              ['[(?x* :take 2)]] '[(?x* :take 2)], ['(?x :when (fn [?a*] 1))] '(?x :when (fn [?a*] 1)), [[]] [], ['?all] '?all}}
  [pattern]
  (let [many? #(and (symbol? %) (re-matches #"\?.*[*+]" (name %)))]
    (cond (map? pattern) (update-vals pattern to-the-end)
          (vector? pattern) (let [v (mapv to-the-end pattern), end (peek v)]
                              (if (many? end) (conj (pop v) (symbol (str end "!"))) v))
          (and (seq? pattern) (not (#{'fn 'fn*} (first pattern)))) (apply list (map to-the-end pattern))
          :else pattern)))

(defn pulled
  "What the variables of `pattern` take of `value`: {:value}, a map of them, printed; or
  {:unmatched {:message :path :found}}, where `value` is not as it says, and what is
  there. `functions` has what functions the pattern names or writes, {:resolve :eval-fn}."
  {:examples {['{:a [?_ ?b*]} {} {:a [1 2 3]}] {:value "{b (2 3)}"}
              ['[(?_ :skip 2) (?x* :take 1) ?_*] {} [1 2 3 4]] {:value "{x (3)}"}
              ['{:a [{:b 1}]} {} {:a [{:b 2}]}] {:unmatched {:path "[:a 0 :b]" :found "2"}}
              ['[?x :a] {} [1 :a]] {:value "{x 1}"}
              ['{:a (?x :when f)} {:resolve {'f odd?}} {:a 1}] {:value "{x 1}"}
              ['{:a (?x :when f)} {:resolve {}} {:a 1}] {:unmatched {:path "[]"}}}}
  [pattern functions value]
  (let [r ((lasagna/compile-pattern (to-the-end pattern) functions) (lasagna/vmr value))]
    (if (lasagna/failure? r)
      {:unmatched {:message (str (:reason r)) :path (tell/printed (vec (:path r))) :found (tell/bounded (:value r) 2000)}}
      {:value (tell/printed (into {} (remove (comp #{'_} key)) (:vars r)))})))
