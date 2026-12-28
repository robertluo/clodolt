(ns robertluo.clodolt.runtime.loader.examples
  "Whether examples, {[argument …] expected}, hold of a function. Pure, but for
  calling it. What is expected is matched by lasagna's matcher: a function is a
  predicate of what is returned, a map and a sequence match inside, a pattern
  finds in a string, and all else is equal. What is thrown is what came out, for
  a function to look at; nothing else matches it.

  Runs under another name, lasagna too, so as not to clash with the project's."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.runtime.loader.tell :as tell]
            [sg.flybot.lasagna.pattern.impl :as lasagna])
  #?(:clj (:import (java.util.regex Pattern))))

(defn- no-match?
  "Whether `x` is what a `match-fn` answers when it does not match: of any
  lasagna, the project's is not this one."
  [x]
  (and (record? x) (str/ends-with? #?(:clj (str (type x)) :cljs (str (.-cljs$lang$ctorStr (type x)))) "MatchFailure")))

(defn- predicate
  "The pattern of what `f` holds of; it does not of what it throws at."
  [f]
  (list '? :pred (fn [x] (let [r (try (f x) (catch #?(:clj Throwable :cljs :default) _ nil))] (boolean (and r (not (no-match? r))))))))

(declare unmatched)

(defn- variable?
  "Whether key `k` holds what lasagna takes for a variable, which it has in no key."
  [k]
  (boolean (some #(and (symbol? %) (str/starts-with? (name %) "?")) (tree-seq coll? seq k))))

(defn pattern "What is `expected`, as lasagna has it." [expected]
  (cond
    (fn? expected) (predicate expected)
    #?(:clj (instance? Pattern expected) :cljs (regexp? expected)) (predicate (partial re-find expected))
    ;; as a pattern an empty one would match any
    (or (not (coll? expected)) (empty? expected) (record? expected)) (predicate #(= expected %))
    (map? expected) (let [{odd true plain false} (group-by (comp variable? key) expected)]
                      (concat (list '? :-> (predicate map?))
                              (for [[k v] odd] (predicate #(nil? (unmatched v (get % k)))))
                              (list (list* '? :map (mapcat (fn [[k v]] [k (pattern v)]) plain)))))
    (sequential? expected) (list '? :-> (predicate sequential?) (mapv pattern expected))
    :else (predicate #(= expected %))))

(defn- unmatched
  "Where `value` is not what is `expected`: {:path :found}, or nil when it is."
  [expected value]
  (try (let [r ((lasagna/compile-pattern (pattern expected)) (lasagna/vmr value))]
         (when (lasagna/failure? r) {:path (:path r) :found (:value r)}))
       (catch #?(:clj Throwable :cljs :default) _ {:path [] :found value})))

#?(:clj
   (defn- named
     "The var that holds `f`, by name; `fn` for none."
     [f]
     (or (some (fn [v] (when (and (bound? v) (identical? f @v)) (symbol v))) (mapcat (comp vals ns-interns) (all-ns))) 'fn)))

(defn- function-name [f]
  #?(:cljs (let [[_ space nm] (re-matches #"(.*)\$(.*)" (str (.-name f)))]
             (if (seq nm) (symbol (demunge (str/replace space "$" ".")) (demunge nm)) 'fn))
     :clj (let [nm (.getName (class f))]
            ;; in babashka a function's class says nothing of it
            (if (str/starts-with? nm "sci.") (named f) (symbol (str/replace (Compiler/demunge nm) #"(?:--\d+|@.*)+$" ""))))))

(defn shown "`x` printed, a function as its name." [x]
  (try (tell/printed (walk/postwalk #(if (fn? %) (function-name %) %) x))
       (catch #?(:clj Throwable :cljs :default) t (str "Not printed: " (type t)))))

(defn- out-of
  "What calling `f` comes to: {:value} or {:thrown}."
  [f arguments]
  (try {:value (apply f arguments)} (catch #?(:clj Throwable :cljs :default) t {:thrown t})))

(defn- checked [f thrown [arguments expected]]
  (let [given {:arguments (shown arguments) :expected (shown expected)}]
    (if-not (sequential? arguments)
      (assoc given :message "Arguments are given in a vector")
      (let [{:keys [value] t :thrown} (out-of f arguments)
            {:keys [path found] :as un} (unmatched expected (or t value))
            came (if t {:thrown (thrown t)} {:actual (shown value)})]
        (cond un (cond-> (merge given came) (seq path) (assoc :path (shown path) :found (shown found)))
              t {:threw (merge (select-keys given [:arguments]) (select-keys (:thrown came) [:type :message]))})))))

(defn result
  "What `examples` of `f` come to: {:passed? :assertions :failures}, a failure
  {:arguments :expected :message}, with `:actual`, or `:thrown`, as `thrown` tells
  it; `:path` is where it differs, `:found` what is there. `:threw` are the calls
  that threw, as was expected."
  [f thrown examples]
  (let [all (keep (partial checked f thrown) examples)
        failures (vec (remove :threw all)), threw (into [] (keep :threw) all)]
    (cond-> {:passed? (empty? failures) :assertions (count examples) :failures failures}
      (seq threw) (assoc :threw threw))))
