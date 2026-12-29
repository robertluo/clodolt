(ns robertluo.clodolt.functions
  "A function that is data, as a merge function of a kind is (docs/data-model.md,
  Kinds): text, `(fn [a b] …)`, run so that it can do nothing but answer.

  Whoever may write a change, on another machine too, may write one, and a merge runs
  it. So it is interpreted (SCI), and has the functions named here and no other: none
  asks the world, by chance or by the clock, and Java is not there. What it does is
  counted, not timed: it answers, or runs out, alike wherever it runs."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]
            [sci.core :as sci]
            [sci.interrupt :as interrupt]))

(defn- refuse [& s] (throw (ex-info (apply str s) {:type :invalid-mutation})))

(def ^:private forms
  "What it may be written with that is no function."
  '#{fn let if if-not when when-not cond condp case do and or not -> ->> as-> cond-> cond->> some-> some->>
     if-let when-let if-some when-some loop recur
     ;; what those are made of
     fn* let* loop* case* clojure.core/seq-to-map-for-destructuring})

(def ^:private functions
  "The functions it may call. None makes much of little: `(repeat n x)`, or
  `clojure.string/replace`, would do much uncounted."
  (merge
   (into {} (for [[k v] (ns-publics 'clojure.core)
                  :when (contains? '#{= not= == < <= > >= compare + - * / inc dec quot rem mod max min abs zero? pos? neg? even? odd? number? int? double int
                                      nil? some? true? false? boolean string? keyword? symbol? map? set? vector? coll? sequential? seq? inst? uuid? fn? empty? contains?
                                      identity constantly comp complement partial juxt apply every? some not-every? not-any? distinct?
                                      str name namespace keyword subs count
                                      get get-in assoc assoc-in dissoc update update-in update-vals update-keys select-keys merge merge-with keys vals key val find zipmap
                                      conj disj into empty not-empty vec vector set hash-map hash-set list seq first second rest next last butlast nth peek pop
                                      map mapv mapcat filter filterv remove keep keep-indexed map-indexed reduce reduce-kv reductions concat cons reverse sort sort-by
                                      distinct dedupe group-by frequencies partition partition-all partition-by take take-while take-last drop drop-while drop-last
                                      split-at split-with interleave interpose flatten max-key min-key inst-ms}
                                    k)]
              [k v]))
   {'union set/union 'intersection set/intersection 'difference set/difference
    'starts-with? str/starts-with? 'ends-with? str/ends-with? 'includes? str/includes? 'blank? str/blank?
    'lower-case str/lower-case 'upper-case str/upper-case 'trim str/trim}))

(def ^:private budget "How much one may do: calls, and what goes through them." 1000000)

(defn- weigh
  "Takes what there is in `x` off by `spend`, all of a lazy one being made."
  [spend x]
  (cond
    (string? x) (spend (inc (count x)))
    (map-entry? x) (do (weigh spend (key x)) (weigh spend (val x)))
    (coll? x) (do (spend 1) (doseq [y x] (weigh spend y)))
    :else (spend 1)))

(defn- counted
  "Function `f`, what it takes and answers counted."
  [spend f]
  (fn [& args]
    (weigh spend args)
    (let [r (apply f args)] (weigh spend r) r)))

(defn text
  "Function `form` as text."
  [form]
  (binding [*print-length* nil, *print-level* nil, *print-meta* false, *print-namespace-maps* false] (pr-str form)))

(defn- outside?
  "Whether `x` is a symbol that names what is no local, function or form here: a
  method, a class, a var with its namespace, one of Clojure's dynamic ones."
  {:examples '{[x] false, [->] false, [*] false, [/] false, [.getBytes] true, [String.] true, [Math/random] true, [clojure.core/slurp] true, [*ns*] true, [:a/b] false}}
  [x]
  (and (symbol? x)
       (or (some? (namespace x)) (str/includes? (name x) ".") (boolean (re-find #"^\*." (name x))))))

(defn- read-form
  "The form that text `s`, a function of `arity` arguments, is."
  [s arity]
  (let [form (try (edn/read-string s) (catch Exception e (refuse "A function does not read: " (ex-message e))))]
    (when-not (and (seq? form) (= 'fn (first form)) (vector? (second form)) (= arity (count (second form))) (not-any? #{'&} (second form)))
      (refuse "Not a function of " arity ", (fn [" (str/join " " (take arity '[a b c d])) "] …): " s))
    (when-let [x (first (filter outside? (tree-seq coll? seq form)))]
      (refuse "Not a function that may be here: " x " is not one of its own names"))
    ;; a hint of a type would be looked up
    (edn/read-string (text form))))

(defn made
  "The function that text `s` is, of `arity` arguments; a refusal when it is none, or
  has in it what no function here may. It throws where it fails, or does too much."
  [s arity]
  (let [left (volatile! 0)
        spend (fn [n] (when (neg? (vswap! left - n)) (interrupt/interrupt! "It does too much")))
        form (read-form s arity)
        ctx (sci/init {:allow (into forms (keys functions)) :classes {} :interrupt-fn #(spend 1)
                       :namespaces {'clojure.core (update-vals functions (partial counted spend))}})
        f (try (vreset! left budget) (sci/eval-form ctx form)
               (catch Exception e (refuse "Not a function that may be here: " (ex-message e))))]
    (fn [& args]
      (vreset! left budget)
      (let [r (apply f args)] (weigh spend r) r))))

(defn answer
  "What `f`, as `made`, says of `args`: {:value} or, where it failed, {:error}."
  [f & args]
  (try {:value (apply f args)}
       (catch StackOverflowError _ {:error "It calls itself without end"})
       (catch Exception e {:error (or (ex-message e) (str (class e)))})))
