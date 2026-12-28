(ns robertluo.clodolt.gen
  "Projects made up for property tests: some namespaces of functions calling each other, known both as text and as what calls what."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as generators]))

(def form
  "Generates a form, as text: of every kind that is read, in each other."
  (generators/recursive-gen
    (fn [inner]
      (generators/fmap (fn [[wrap a b]]
                         (-> wrap
                             (str/replace "$a" a)
                             (str/replace "$b" b)))
                       (generators/tuple
                         (generators/elements
                           ["[$a $b]" "{:a $a :b $b}" "#{$a}" "'($a $b)"
                            "^:m [$a]" "#^:old [$a]" "^{:doc \"d\"} [$a]"
                            "[#_ $a $b]" "[#_#_ $a $b]" "[' ;; why\n $a]"
                           "^:m ;; why\n [$a]" "[@ #_ $a $b]" "(let [y $a] [y $b])" "(fn [x] $a)"
                            "`(a ~x ~@[$a])" "@(atom $a)" "#:n{:a $a}"
                            "#::{:a $a}" "[$a ; trailing\n $b]"
                            "[$a\n ;; alone\n $b]" "#?(:clj $a :cljs $b)"
                            "[#?@(:clj [$a])]" "(two/x $a)" "(do $a $b)" "(str $a)"])
                         inner
                         inner)))
    (generators/elements [":k" "::k" ":a/k" "\"s\\n\"" "\"s\n\"" "\"s\tt\"" "\\a"
                          "\\newline" "0x10" "1/2" "1.5M" "##Inf" "#\"re+\""
                          "nil" "true" "x" "'q" "String" "#(inc %)" "#'str"
                          "#inst \"2020-01-01\""])))

(def spec
  "Generates what `project` makes one of: for each namespace, its functions."
  (generators/vector (generators/vector
                       (generators/hash-map
                         :calls (generators/vector generators/nat 0 3)
                         :n generators/nat
                         :form (generators/resize 12 form)
                         :doc? generators/boolean
                         :spelling (generators/elements [:alias :refer :full]))
                       1
                       4)
                     1
                     4))

(defn path
  "The file of namespace `ns`."
  [ns]
  (str "src/" (str/replace ns "." "/") ".cljc"))

(defn- functions
  "The functions of `spec`, in order, each calling only those before it: any
  number stands for one of them."
  [spec]
  (reduce (fn [fns {:keys [calls] :as f}]
            (conj fns
                  (assoc f
                    :calls (when (seq fns)
                             (vec (distinct
                                    (map #(:id (nth fns (mod % (count fns))))
                                      calls)))))))
    []
    (for [[i fs] (map-indexed vector spec)
          [j f] (map-indexed vector fs)
          :let [ns (str "p.n" i)
                nm (str "f" i "-" j)]]
      (assoc f
        :ns ns
        :name nm
        :id (str ns "/" nm)))))

(defn- text
  "The source of namespace `ns`, holding `fns`."
  [ns fns]
  (let [split #(str/split % #"/")
        short-name #(subs % 2)
        far (for [{:keys [calls spelling]} fns
                  c calls
                  :let [[n v] (split c)]
                  :when (not= n ns)]
              [n v spelling])
        ;; some in a conditional, whose code finds them all the same
        on-some (case (mod (:n (first fns)) 4)
                  0 (fn [rs] rs)
                  1 (fn [rs] (map #(str "#?(:clj " % ")") rs))
                  2 (fn [rs] (concat rs ["#?(:clj [lib.b :as two] :cljs [lib.c :as two])" "#?(:bb [lib.a :as la] :clj [lib.e :as lb :refer [b]])"]))
                  3 (fn [rs] (cons "#?@(:cljs [[lib.c :as lc] lib.d])" (when (seq rs) [(str "#?@(:clj [" (str/join " " rs) "] :cljs [[lib.a :as la]])")]))))
        requires (for [[n uses] (sort-by key (group-by first far))
                       :let [refers (sort (distinct (for [[_ v s] uses
                                                          :when (= :refer s)]
                                                      v)))]]
                   (str "["
                        n
                        " :as "
                        (short-name n)
                        (when (seq refers)
                          (str " :refer [" (str/join " " refers) "]"))
                        "]"))
        spelled (fn [spelling c]
                  (let [[n v] (split c)]
                    (cond (or (= n ns) (= :refer spelling)) v
                          (= :alias spelling) (str (short-name n) "/" v)
                          :else c)))]
    (str "(ns "
         ns
         (when-let [requires (seq (on-some requires))]
           (str (when (= 2 (mod (:n (first fns)) 4)) "\n  #?(:cljs (:require-macros [lib.a :as la]))")
                "\n  (:require " (str/join "\n            " requires) ")"))
         ")\n"
         (str/join
           (for [{:keys [name calls n form doc? spelling]} fns]
             (str "\n(defn "
                  name
                  (when doc? (str " \"See [[" (or (first calls) name) "]].\""))
                  " [x] "
                  ;; an alias only where it is required
                  (if (= 2 (mod (:n (first fns)) 4)) form (str/replace form "(two/x" "(str"))
                  " (+ x "
                  n
                  (str/join (map #(str " (" (spelled spelling %) " x)") calls))
                  "))\n"))))))

(defn project
  "The project `spec` says: {:fns [{:id :ns :name :calls}] :files {path text}},
  `:id` a function's full name, `:calls` those of what it calls."
  [spec]
  (let [fns (functions spec)]
    {:fns fns
     :files
       (into {} (for [[ns fs] (group-by :ns fns)] [(path ns) (text ns fs)]))}))
