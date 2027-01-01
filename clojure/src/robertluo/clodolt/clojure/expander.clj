(ns robertluo.clodolt.clojure.expander
  "Macro expansion, run in an ephemeral JVM on a project's classpath (see
  docs/data-model.md, Macro expansion). Depends on Clojure only, so that it
  cannot clash with the project's dependencies.

  Input: forms as specs built from the syntax tree, every symbol carrying its
  source position. Each form is rebuilt as Clojure data in its file's
  namespace, with the position as metadata on each symbol, then fully expanded
  and walked. Where a tagged symbol lands says what it is:
    [:reference \"ns/name\"]   it names a var
    [:definition \"ns/name\"]  it is the name a `def` defines
    [:local]                 it is a local binding or a use of one
  A symbol that is quoted, or that the macro consumed, is not reported."
  (:require [clojure.edn :as edn])
  (:import (clojure.lang Compiler LispReader LispReader$SyntaxQuoteReader Var)))

(def ^:private pos-key :clodolt/pos)

;; ---------------------------------------------------------------------------
;; Specs -> forms

(def ^:private syntax-quote*
  "Clojure's own syntax-quote expansion, as the reader does it."
  (delay
    (let [m (doto (.getDeclaredMethod LispReader$SyntaxQuoteReader "syntaxQuote" (into-array Class [Object]))
              (.setAccessible true))
          env (doto (.getDeclaredField LispReader "GENSYM_ENV") (.setAccessible true))
          gensym-env (.get env nil)]
      (fn [form]
        (with-bindings {gensym-env {}}
          (.invoke m nil (object-array [form])))))))

(defn- read-text [text]
  (binding [*read-eval* false]
    (read-string {:read-cond :allow :features #{:clj}} text)))

(defn- fn-literal
  "#(...) as the reader expands it: %, %n and %& become parameters."
  [body]
  (let [args (atom {})
        arg (fn [n] (or (get @args n)
                        (let [s (gensym (if (= :rest n) "rest__" (str "p" n "__")))]
                          (swap! args assoc n s)
                          s)))
        walk (fn walk [f]
               (cond
                 (and (symbol? f) (nil? (namespace f)))
                 (if-let [[_ d] (re-matches #"%(\d*|&)" (name f))]
                   (arg (cond (= "" d) 1 (= "&" d) :rest :else (parse-long d)))
                   f)
                 (seq? f) (with-meta (apply list (map walk f)) (meta f))
                 (vector? f) (mapv walk f)
                 (map? f) (into {} (map (fn [[k v]] [(walk k) (walk v)])) f)
                 (set? f) (set (map walk f))
                 :else f))
        body (walk body)
        n (reduce max 0 (filter number? (keys @args)))
        params (cond-> (mapv arg (range 1 (inc n)))
                 (contains? @args :rest) (into ['& (arg :rest)]))]
    (list 'fn* params body)))

(defn- meta-map [m]
  (cond (map? m) m
        (keyword? m) {m true}
        (or (symbol? m) (string? m) (vector? m)) {:tag m}
        :else {}))

(defn- qualify-keys
  "#:a{...}: unqualified keyword and symbol keys take namespace `ns`; :_/k
  stays unqualified."
  [ns m]
  (into {}
        (map (fn [[k v]]
               [(cond
                  (and (keyword? k) (nil? (namespace k))) (keyword ns (name k))
                  (and (keyword? k) (= "_" (namespace k))) (keyword (name k))
                  (and (symbol? k) (nil? (namespace k))) (with-meta (symbol ns (name k)) (meta k))
                  (and (symbol? k) (= "_" (namespace k))) (with-meta (symbol (name k)) (meta k))
                  :else k)
                v]))
        m))

(defn- qualifier-ns [q]
  (cond (= "::" q) (str (ns-name *ns*))
        (.startsWith ^String q "::") (let [a (symbol (subs q 2))]
                                       (str (ns-name (or (get (ns-aliases *ns*) a)
                                                         (throw (ex-info "Unknown alias" {:alias a}))))))
        :else (subs q 1)))

(declare form)

(defn- forms
  "Specs to forms, dropping what reads as nothing and splicing #?@."
  [specs]
  (reduce (fn [out spec]
            (let [f (form spec)]
              (cond (= ::drop f) out
                    (and (map? f) (contains? f ::splice)) (into out (::splice f))
                    :else (conj out f))))
          []
          specs))

(defn form
  "The Clojure form a spec reads as, in namespace *ns*."
  [{:keys [t text pos item items] :as spec}]
  (case t
    :sym (with-meta (read-text text) {pos-key pos})
    :read (read-text text)
    :list (apply list (forms items))
    :vector (forms items)
    :set (set (forms items))
    :map (apply hash-map (forms items))
    :quote (list 'quote (form item))
    :syntax-quote (@syntax-quote* (form item))
    :unquote (list 'clojure.core/unquote (form item))
    :unquote-splicing (list 'clojure.core/unquote-splicing (form item))
    :var (list 'var (form item))
    :deref (list 'clojure.core/deref (form item))
    :fn (fn-literal (apply list (forms items)))
    :meta (let [target (form item)
                m (meta-map (form (:meta spec)))]
            (if (instance? clojure.lang.IObj target) (vary-meta target merge m) target))
    :ns-map (qualify-keys (qualifier-ns (:qualifier spec)) (form item))
    ;; only the chosen branch is read: the others may not read on the JVM (#js)
    :cond (let [chosen (some (fn [[k v]] (when (#{":clj" ":default"} (:text k)) v))
                             (partition 2 (remove #(= :drop (:t %)) items)))
                branch (some-> chosen form)]
            (cond (or (nil? chosen) (= ::drop branch)) ::drop
                  (:splice? spec) {::splice (vec branch)}
                  :else branch))
    :drop ::drop))

;; ---------------------------------------------------------------------------
;; Walking expanded code

(def ^:dynamic ^:private *found* nil)
(def ^:dynamic ^:private *macros* nil)

(defn- note! [sym role]
  (when-let [p (get (meta sym) pos-key)]
    (swap! *found* update p (fnil conj #{}) role)))

(defn- var-name [^Var v] (str (ns-name (.ns v)) "/" (.sym v)))

(defn- local? [env sym] (and (nil? (namespace sym)) (contains? env sym)))

(defn- resolve-var [env sym]
  (when-not (local? env sym)
    (let [r (try (ns-resolve *ns* sym) (catch Exception _ nil))]
      (when (var? r) r))))

(defn- bind
  "Adds the symbols of a binding form (a symbol, or params with &) to env."
  [env syms]
  (reduce (fn [env s]
            (if (and (symbol? s) (not= '& s))
              (do (note! s [:local]) (assoc env s nil))
              env))
          env
          syms))

(declare walk)

(defn- walk-all [env forms] (doseq [f forms] (walk env f)))

(defn- walk-fn [env [_ & more]]
  (let [[fname sigs] (if (symbol? (first more)) [(first more) (rest more)] [nil more])
        env (cond-> env fname (bind [fname]))
        sigs (if (vector? (first sigs)) [sigs] sigs)]
    (doseq [[params & body] sigs]
      (walk-all (bind env params) body))))

(defn- walk-bindings [env [_ bindings & body]]
  (walk-all (reduce (fn [env [s init]] (walk env init) (bind env [s]))
                    env
                    (partition 2 bindings))
            body))

(defn- walk-methods
  "reify* and deftype* methods: (name [params] body...)."
  [env methods]
  (doseq [[_ params & body] methods :when (vector? params)]
    (walk-all (bind env params) body)))

(defn- walk-special [env [head & args :as f]]
  (case head
    (quote import*) nil
    var (when-let [v (resolve-var env (first args))] (note! (first args) [:reference (var-name v)]))
    def (let [[n & more] args]
          (when (symbol? n) (note! n [:definition (str (ns-name *ns*) "/" (name n))]))
          (walk-all env more))
    fn* (walk-fn env f)
    (let* loop*) (walk-bindings env f)
    letfn* (let [[bindings & body] args
                 env (bind env (take-nth 2 bindings))]
             (walk-all env (take-nth 2 (rest bindings)))
             (walk-all env body))
    try (doseq [a args]
          (if (and (seq? a) (#{'catch 'finally} (first a)))
            (if (= 'catch (first a))
              (let [[_ _class s & body] a] (walk-all (bind env [s]) body))
              (walk-all env (rest a)))
            (walk env a)))
    new (walk-all env (rest args))
    . (let [[target member & more] args]
        (walk env target)
        (if (seq? member) (walk-all env (rest member)) (walk-all env more)))
    case* (let [[expr _shift _mask default imap] args]
            (walk env expr)
            (walk env default)
            (doseq [[_ then] (vals imap)] (walk env then)))
    reify* (walk-methods env (rest args))
    deftype* (let [[_tag _class fields & more] args]
               (walk-methods (bind env fields) (drop-while (complement seq?) more)))
    ;; if do recur throw set! monitor-enter monitor-exit
    (walk-all env args)))

(def ^:private not-expanded
  "Macros whose expansion has effects: gen-interface defines a class as it
  expands (and fails when it exists). What they hold keeps the static rules."
  #{"clojure.core/gen-interface"})

(defn- expand-1
  "One expansion step of `f` with the locals of `env` as &env, nil when its
  head is not a macro, ::skip when it is one not to expand."
  [env f]
  (let [head (first f)]
    (when (and (symbol? head) (not (local? env head)))
      (let [v (resolve-var env head)
            macro? (and v (:macro (meta v)))
            sugar? (and (nil? v) (nil? (namespace head))
                        (let [n (name head)] (and (not= "." n) (or (.startsWith n ".") (.endsWith n ".")))))]
        (cond
          (and macro? (not-expanded (var-name v))) ::skip
          (or macro? sugar?)
          (do (when macro?
                (swap! *macros* conj (var-name v))
                ;; the head is a use of the macro; it vanishes in the expansion
                (note! head [:reference (var-name v)]))
              (with-bindings {Compiler/LOCAL_ENV env}
                (macroexpand-1 f))))))))

(defn walk
  "Walks form `f` in namespace *ns*, with locals `env`, noting what tagged
  symbols are."
  [env f]
  (cond
    (symbol? f)
    (if (local? env f)
      (note! f [:local])
      (when-let [v (resolve-var env f)] (note! f [:reference (var-name v)])))

    (and (seq? f) (seq f))
    (let [head (first f)]
      (if (and (symbol? head) (special-symbol? head) (not (local? env head)))
        (walk-special env f)
        (let [e (expand-1 env f)]
          (cond (= ::skip e) nil
                (some? e) (walk env e)
                :else (walk-all env f)))))

    (map? f) (walk-all env (mapcat identity f))
    (coll? f) (walk-all env f)
    :else nil))

(defn expand-form
  "Expands one form spec in namespace `ns`: {:found {pos #{role}} :macros
  #{\"ns/name\"}}, or {:error msg}."
  [ns spec]
  (binding [*ns* (the-ns ns)
            *found* (atom {})
            *macros* (atom #{})]
    (try
      (let [f (form spec)]
        (when-not (= ::drop f) (walk {} f))
        {:found @*found* :macros @*macros*})
      (catch Throwable e
        {:error (str (.getName (class e)) ": " (.getMessage e))}))))

;; ---------------------------------------------------------------------------
;; Entry point of the ephemeral JVM

(defn expand-file
  "Loads namespace `ns` and expands the forms of a file: {:path :ns :forms
  [{:pos ...expand-form}] :vars {\"ns/name\" {:macro? bool}}}, or with :error
  when the namespace does not load."
  [{:keys [path ns forms]}]
  (let [ns-sym (symbol ns)]
    (try
      (require ns-sym)
      (let [results (mapv (fn [{:keys [pos spec]}] (assoc (expand-form ns-sym spec) :pos pos)) forms)
            defined (for [r results, roles (vals (:found r)), [k n] roles :when (= :definition k)] n)]
        {:path path :ns ns :forms results
         :vars (into {} (for [n (distinct defined)
                              :let [v (find-var (symbol n))]
                              :when v]
                          [n {:macro? (boolean (:macro (meta v)))}]))})
      (catch Throwable e
        {:path path :ns ns :error (str (.getName (class e)) ": " (.getMessage e))}))))

(defn -main
  "Reads the files to expand from EDN file `in`, writes the results to `out`."
  [in out]
  (let [files (edn/read-string (slurp in))
        results (binding [*out* *err*] (mapv expand-file files))]
    (binding [*print-length* nil *print-level* nil *print-meta* false]
      (spit out (pr-str results)))
    (shutdown-agents)
    (System/exit 0)))
