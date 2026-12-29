(ns robertluo.clodolt.runtime.loader.rules
  "What the process that runs a change's code (`robertluo.clodolt.runtime.loader`)
  goes by: functions of what it was told and of what is defined, before and
  after. Pure; what they are given is read from the process by the loader.
  Depends on Clojure only, and runs under another name there, as it does."
  (:require [clojure.string :as str]
            [robertluo.clodolt.runtime.loader.tell :as tell]))

;; ---------------------------------------------------------------------------
;; What fails

(defn failure "What is thrown for `message`: a definition, or namespace, does not load." [message data]
  (ex-info message (assoc data ::failure true)))

(defn restart "What is thrown to give the process up, for `why`: a new one is to do it." [why]
  (ex-info why {::restart true}))

(defn restart? [t] (boolean (::restart (ex-data t))))

(defn- causes [t] (take-while some? (iterate ex-cause t)))

(defn- root-cause [^Throwable t] (if-let [c (.getCause t)] (recur c) t))

(defn known-failure
  "The failure of a definition in the causes of `t`, the innermost: a
  namespace fails when one it requires does."
  [t]
  (last (filter (comp ::failure ex-data) (causes t))))

(defn unit-failure
  "What is thrown when evaluating a unit threw `t`: what was known to fail in it,
  or that it does."
  [{:keys [id name kind]} t]
  (or (known-failure t)
      (let [data (some #(when (:clojure.error/line (ex-data %)) (ex-data %)) (causes t))
            cause (root-cause t)]
        (ex-info (or (ex-message cause) (str (class cause)))
                 (cond-> {::failure true :id id :name name :kind kind :type (.getName (class cause))}
                   (:clojure.error/line data) (assoc :line (:clojure.error/line data)))
                 t))))

(defn circle
  "The failure of loading namespace `ns` while those of `loading` are, outermost
  first; nil when it is not one of them."
  [loading ns]
  (when (some #{ns} loading)
    (failure (str "Namespaces depend on each other in a circle: "
                  (str/join " -> " (conj (vec (drop-while (complement #{ns}) loading)) ns)))
             {:name ns :kind :ns})))

(defn where
  "Of stack `frames`, [file line], those that are definitions of `code`,
  innermost first."
  [code frames]
  (let [ids (into {} (for [{:keys [units]} (vals code), u units] [(:name u) (:id u)]))]
    ;; a function has a frame or two of its own for each call: the first says where
    (->> (for [[file line] frames :let [id (ids file)] :when id] {:name file :id id :line line})
         (partition-by :id) (map first) (take 20) vec)))

(defn thrown [code t]
  (let [cause (root-cause t)
        data (dissoc (or (ex-data cause) {}) ::failure)
        at (where code (map (fn [^StackTraceElement e] [(.getFileName e) (.getLineNumber e)]) (.getStackTrace ^Throwable cause)))]
    (cond-> {:message (or (ex-message cause) (str (class cause))) :type (.getName (class cause)) :at at}
      (seq data) (assoc :data (tell/printed data)))))

(defn failed
  "What is told of `t`, thrown as namespace `n` was loaded."
  [code n t]
  (if-let [f (known-failure t)]
    (assoc (dissoc (ex-data f) ::failure) :message (ex-message f))
    (assoc (thrown code t) :name n)))

;; ---------------------------------------------------------------------------
;; What there is, by the request

(defn asked
  "`state` when a request is to be done: its code brought to `code`, nil where
  there is none any more, and nothing done yet."
  [state {:keys [code needs]}]
  (-> state
      (assoc :loaded [] :failed {} :done [] :broken {} :needs needs)
      (update :code (fn [c] (into {} (filter val) (merge c code))))))

(defn absolute
  "The path `load` is asked for, from namespace `here`."
  {:examples {['a.b "/x/y"] "/x/y", ['a.my-b.c "y"] "/a/my_b/y", ['a.b "y"] "/a/y"}}
  [here path]
  (if (str/starts-with? path "/")
    path
    (let [here (str "/" (-> (str here) (str/replace "-" "_") (str/replace "." "/")))]
      (str (subs here 0 (str/last-index-of here "/")) "/" path))))

(defn needed
  "Namespace `ns` and what of the project it needs."
  [needs ns]
  (loop [seen #{ns} todo [ns]]
    (if-let [n (peek todo)]
      (let [more (remove seen (needs n))]
        (recur (into seen more) (into (pop todo) more)))
      seen)))

(defn broken-in
  "What failed in `ns` or what it needs, when that was evaluated again; the first."
  [{:keys [broken needs]} ns]
  (some broken (sort (needed needs ns))))

(defn space-of [code ns] (some #(when (= ns (:ns %)) %) (vals code)))

;; ---------------------------------------------------------------------------
;; What a unit defines

(defn defined
  "The symbols whose metadata, by symbol, is another in `after`: `def` always
  makes it anew."
  [before after]
  (into #{} (keep (fn [[sym m]] (when-not (identical? m (before sym)) sym))) after))

(defn noted
  "`state` after a unit defined `vars`; `names` is what symbols stood for before
  it in the namespace, `own` those that were its own, or nil when the unit made
  the namespace; `settings` those after it."
  [state id vars names own settings]
  (-> state
      (assoc-in [:vars id] vars)
      (update-in [:shadows id] into (when own (filter #(and (names %) (not (own %))) vars)))
      (assoc-in [:settings id] settings)))

(defn shadowed
  "A symbol that a unit of `units` later than one of `ids` gives another
  meaning (`shadows`, by unit), and that one mentions: read again, it would have
  that already."
  [shadows units ids]
  (loop [[{:keys [id text]} & more] units, texts []]
    (when id
      (or (some (fn [sym] (when (some #(str/includes? % (name sym)) texts) sym)) (shadows id))
          (recur more (cond-> texts (ids id) (conj (str text))))))))

(defn- traits
  "What of metadata `m`, a var's, is compiled into the code that uses it."
  [{:keys [arglists tag] :as m}]
  (let [hint #(some-> (:tag (meta %)) str)]
    [(select-keys m [:macro :const :dynamic :private :inline-arities]) (boolean (:inline m)) (some-> tag str)
     (filter #(some some? (flatten %)) (for [args (when (coll? arglists) arglists)] [(hint args) (map hint args)]))]))

(defn otherwise
  "Why namespace `ns`, some of whose units were evaluated again, is not as a new
  process would have it, or nil. `before` and `after` are the metadata of its
  vars, by symbol, `names` what its symbols stood for that was not its own,
  `had` and `vars` what the units defined then and now."
  [ns {:keys [before after names had vars]}]
  (or (some (fn [sym]
              (cond (and (names sym) (not (before sym))) (str sym " was something else in " ns)
                    (and (before sym) (or (:const (after sym)) (not= (traits (before sym)) (traits (after sym)))))
                    (str "What uses " ns "/" sym " is compiled otherwise now")))
            vars)
      (some (fn [sym]
              (when (and (after sym) (or (not (vars sym)) (:declared (after sym))) (not (:declared (before sym))))
                (str ns "/" sym " is not defined where it was")))
            had)))

(defn renamed
  "Why the ns form of `ns`, evaluated again, takes a new process, or nil: a
  symbol or an alias, {symbol what-it-stands-for}, that is something else now."
  [ns names now aliases now-aliases]
  (or (some (fn [[sym x]] (let [y (now sym)] (when (if y (not= x y) (class? x)) (str sym " is something else in " ns)))) names)
      (some (fn [[sym x]] (let [y (now-aliases sym)] (when (and y (not= x y)) (str "The alias " sym " is of another namespace in " ns)))) aliases)))

(defn to-unmap "Of `names`, those that `ns` maps: not what every namespace has, `defaults`." [names defaults]
  (remove #(= (names %) (get defaults %)) (keys names)))

(defn kept-elsewhere
  "Why var `nm` of `ns` cannot be dropped, or nil: clojure.core has one, `core?`,
  or a unit not among `ids`, evaluated again, defined it (`vars`, by unit)."
  [core? vars units ids ns nm]
  (let [sym (symbol nm)]
    (when (or (core? sym) (some (fn [{:keys [id]}] (and (not (ids id)) (contains? (vars id) sym))) units))
      (str ns "/" nm " is not defined where it was"))))

;; ---------------------------------------------------------------------------
;; Code to evaluate

(defn one-pattern
  "`forms`, read of the text of a pattern, nil when none is given: there is to be one."
  {:examples {[nil] nil, ['[{:a ?x}]] '[{:a ?x}], ['[?x ?y]] #(= "A pattern is one form, not 2" (ex-message %))}}
  [forms]
  (when-not (contains? #{nil 1} (some-> forms count))
    (throw (ex-info (str "A pattern is one form, not " (count forms)) {})))
  forms)

(def ^:private not-here
  "What changes what is defined, past `def`."
  '#{ns in-ns intern alter-var-root ns-unmap ns-unalias remove-ns defmethod remove-method remove-all-methods
     prefer-method extend extend-type extend-protocol load-file load-string load-reader})

(defn definition-in
  "The head of what in `form`, macros expanded, would define something.
  `var-of` answers the name of the var a symbol stands for, or nil; `expand` a
  form expanded once."
  [var-of expand form]
  (let [in (partial definition-in var-of expand)]
    (cond
      (seq? form)
      (let [h (first form)
            nm (when (symbol? h) (var-of h))]
        (cond
          (= 'quote h) nil
          (contains? '#{def deftype*} h) h
          (and nm (= "clojure.core" (namespace nm)) (not-here (symbol (name nm)))) (symbol (name nm))
          :else (let [x (expand form)]
                  (if (identical? x form)
                    (some in form)
                    (when-let [d (in x)]
                      ;; `defn`, as it was written, not the `def` it becomes
                      (if (= 'def d) (if nm (symbol (name nm)) h) d))))))
      (coll? form) (some in form))))

(defn refused [d] {:refused (str "Nothing is defined here (" d "): write it to the graph, where eval finds it")})

(defn named-namespaces
  "The namespaces of `code` that the symbols of `forms` name in full."
  [code forms]
  (let [ours (into #{} (map :ns) (vals code))]
    (distinct (filter ours (keep #(when (symbol? %) (namespace %)) (mapcat #(tree-seq coll? seq %) forms))))))

;; ---------------------------------------------------------------------------
;; ClojureScript

(defn as-core
  "`sym`, what ClojureScript names, as `definition-in` knows it."
  {:examples {['cljs.core/defmethod] 'clojure.core/defmethod, ['ns*] 'clojure.core/ns, ['defrecord*] 'clojure.core/extend, ['a/b] 'a/b, ['if] nil, [nil] nil}}
  [sym]
  (cond (nil? sym) nil
        (#{"cljs.core" "clojure.core"} (namespace sym)) (symbol "clojure.core" (name sym))
        (namespace sym) sym
        :else ('{ns clojure.core/ns, ns* clojure.core/ns, defrecord* clojure.core/extend} sym)))

(defn warning
  "What the compiler warned of, as what may have failed; `locals` are the names
  bound there."
  [type message ns file line locals]
  {:kind type :ns ns :message message :type (name type) :frames [[file line true]]
   :in-macro? (contains? locals '&form)})

(defn unresolved
  "Of `warnings`, those in one of `nses` of what the JVM would not compile either: a
  name that is nothing. Not in a macro: ClojureScript compiles its body too, but it
  runs on the JVM, where the name may be something."
  [nses warnings]
  (into [] (comp (remove :in-macro?) (filter #(and (some #{(:ns %)} nses) (#{:undeclared-var :undeclared-ns :undeclared-ns-form} (:kind %)))) (map #(dissoc % :kind :in-macro?)))
        warnings))

(defn first-of
  "Of `failures`, the one of the first of `nses` that has one: what others need comes
  before them."
  {:examples {[["a" "b"] [{:ns "b" :n 1} {:ns "a" :n 2} {:ns "a" :n 3}]] {:ns "a" :n 2}, [["c"] [{:ns "a"}]] nil}}
  [nses failures]
  (some (fn [n] (some #(when (= n (:ns %)) %) failures)) nses))

(defn not-compiled
  "What is told of the exceptions `thrown`, outermost first, [{:message :type :data}],
  the compiler gave up with: what the innermost says, where the innermost that knows
  does."
  [thrown]
  (let [{:keys [message type]} (last thrown)
        place (fn [{:keys [data]}]
                (let [file (or (:clojure.error/source data) (:file data)), line (or (:clojure.error/line data) (:line data))]
                  (when (and file line) [(str file) line true])))]
    {:message (or message type) :type type :frames (vec (take 1 (keep place (reverse thrown))))}))

(defn mentioned
  "Those of namespaces `ours` that `text` may name in full."
  {:examples {[["a.b" "c"] "(a.b/f 1)"] ["a.b"], [["b"] "(a.b/f)"] []}}
  [ours text]
  (filterv #(re-find (re-pattern (str "(?<![\\w.*+!?<>=-])" (java.util.regex.Pattern/quote %) "/")) text) ours))

(defn pulling
  "What has `pattern` pull, being given what does and a value: ClojureScript cannot
  evaluate the functions that a pattern names, of the symbols that are `known?`, or
  writes, so they stand beside it."
  {:examples {[#{'odd?} '{:a (?x :when odd?) :b [y (?z :when (fn* [n] (< n 2)))]}]
              '(fn* [pull value] (pull (quote {:a (?x :when odd?) :b [y (?z :when (fn* [n] (< n 2)))]})
                                       {:resolve {(quote odd?) odd?} :eval-fn {(quote (fn* [n] (< n 2))) (fn* [n] (< n 2))}}
                                       value))}}
  [known? pattern]
  (let [function? #(and (seq? %) (contains? #{'fn 'fn*} (first %)))
        parts (tree-seq #(and (coll? %) (not (function? %))) seq pattern)
        by-form (fn [fs] (into {} (map (fn [f] [(list 'quote f) f])) fs))]
    (list 'fn* '[pull value]
          (list 'pull (list 'quote pattern)
                {:resolve (by-form (filter #(and (symbol? %) (known? %)) parts)) :eval-fn (by-form (filter function? parts))}
                'value))))

;; ---------------------------------------------------------------------------
;; Tests

(defn up-to-late
  "What `f` answers for each of `tests`, up to the first that is `:late`: that
  one still runs, so none can beside it."
  [f tests]
  (reduce (fn [rs t] (let [r (f t)] (cond-> (conj rs r) (:late r) reduced))) [] tests))
