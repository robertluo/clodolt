(ns robertluo.clodolt.clojure.text-test
  "Qualified code: what is printed reads back to the same nodes, and what
  an agent writes means what it says."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.text :as text]
            [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.clojure.corpus :as corpus]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.view :as view]))

(defn- code-units [g]
  (for [u (vals (:units g)) :when (and (#{:def :method :extend} (:kind u)) (:anchor u))] u))

(defn- parts
  "What unit `u` holds, around its form; not a record's constructors, which no text says."
  [u]
  (let [said (fn said [n] (cond-> (dissoc n :derived) (:children n) (update :children (partial mapv said))))
        its (mapv said (:items u))]
    {:before (subvec its 0 (:anchor u)) :form (nth its (:anchor u)) :after (subvec its (inc (:anchor u)))}))

(defn- round-trip [g u]
  (text/read-unit g (get-in g [:files (:file u) :ns]) (text/unit-text g u)))

(defn- spellings-apart
  "Where nodes `a` and `b` differ only in the spelling of references, the
  pairs of spellings; nil where they differ otherwise."
  [a b]
  (cond
    (and (map? a) (map? b) (= :reference (:role a) (:role b)))
    (when (= (dissoc a :spelling) (dissoc b :spelling))
      (if (= a b) [] [[(:spelling a) (:spelling b)]]))
    (and (map? a) (map? b))
    (when (= (set (keys a)) (set (keys b)))
      (reduce (fn [acc k] (if-let [d (spellings-apart (get a k) (get b k))] (into acc d) (reduced nil))) [] (keys a)))
    (and (sequential? a) (sequential? b))
    (when (= (count a) (count b))
      (reduce (fn [acc [x y]] (if-let [d (spellings-apart x y)] (into acc d) (reduced nil))) [] (map vector a b)))
    :else (when (= a b) [])))

(deftest printed-code-reads-back
  ;; exactly, but that a reference stays qualified where a local shadows its
  ;; name in the form; without those, laws-test has it
  (let [g @corpus/graph]
    (doseq [u (code-units g)
            :let [d (spellings-apart (parts u) (round-trip g u))]]
      (is (and d
               (every? (fn [[was now]]
                         (and (#{:core :refer :same-ns} was)
                              (= :qualified now)))
                       d))
          (text/unit-text g u)))))

(def ^:private sample
  {"src/a/util.clj" "(ns a.util)\n\n(defn helper \"Helps.\" [x] (inc x))\n"
   "src/a/core.clj" (str "(ns a.core\n  (:require [a.util :as u] [clojure.string :as str]))\n\n"
                         ";; runs\n(defn run [x] (u/helper x)) ; it does\n")})

(defn- build [files] (graph/build (for [[p t] files] {:path p :text t})))

(defn- texts [g] (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(defn- unit-of [g ns-name var-name]
  (let [v (some #(when (and (= var-name (:name %)) (= ns-name (get-in g [:namespaces (:ns %) :name]))) %) (vals (:vars g)))]
    (get-in g [:units (:unit v)])))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- refs
  "The vars unit `u` of `g` refers to, qualified, and how each is spelled."
  [g u]
  (set (for [i (:items u), n (tree-seq :children :children i)
             :when (and (= :reference (:role n)) (:target-var n))
             :let [v (get-in g [:vars (:target-var n)])]]
         [(str (get-in g [:namespaces (:ns v) :name]) "/" (:name v)) (:spelling n)])))

(deftest reading-and-writing-code
  (let [g (build sample)
        run (unit-of g "a.core" "run")
        put (fn [g text] (edit/put-unit g :def (:id run) {:text text}))
        create (fn [g text] (edit/put-unit g :def nil {:file "src/a/core.clj" :text text}))]
    (testing "printed as the namespace writes it"
      (is (= ";; runs\n(defn run [x] (u/helper x)) ; it does" (text/unit-text g run)))
      (is (= "(defn helper \"Helps.\" [x] (inc x))" (text/unit-text g (unit-of g "a.util" "helper")))))
    (testing "read as Clojure reads it: bare symbols resolve in the namespace"
      (let [g2 (put g "(defn run\n  \"Runs [[u/helper]].\"\n  [x]\n  (str/upper-case (str (u/helper x))))")
            u (get-in g2 [:units (:id run)])]
        (is (= #{["clojure.core/defn" :core] ["clojure.core/str" :core] ["clojure.string/upper-case" :alias]
                 ["a.util/helper" :alias]}
               (refs g2 u)))
        (is (str/includes? (get (texts g2) "src/a/core.clj")
                           "(defn run \"Runs [[u/helper]].\" [x] (str/upper-case (str (u/helper x))))"))
        (is (= "(defn run \"Runs [[u/helper]].\" [x] (str/upper-case (str (u/helper x))))"
               (text/unit-text g2 u)) "laid out"))
      (let [g2 (create g "(defn twice [x] (run (run x)))")]
        (is (= #{["clojure.core/defn" :core] ["a.core/run" :same-ns]} (refs g2 (unit-of g2 "a.core" "twice"))) "its own vars")))
    (testing "a comment keeps its text, and its links are edges"
      (let [text ";; as [[u/helper]]\n(defn run\n  [x]\n  ;; see [[run]], not [[nope]]\n  (u/helper x)) ; [[u/helper]]"
            g2 (put g text), u #(get-in % [:units (:id run)])]
        (is (= text (text/unit-text g2 (u g2))))
        (is (= (u g2) (u (put g2 text))) "written again, nothing changes")
        (is (str/includes? (text/unit-text (edit/rename-var g2 (:var (u g2)) "go") (u g2)) "see [[go]], not"))))
    (testing "a library's namespace is required by the reference"
      (let [g2 (create g "(defn tidy [xs] (clojure.set/union xs #{1}))")
            text (get (texts g2) "src/a/core.clj")]
        (is (str/includes? text "[clojure.string :as str]\n            clojure.set))"))
        (is (str/includes? text "(defn tidy [xs] (clojure.set/union xs #{1}))"))))
    (testing "a local is a symbol"
      (let [g2 (create g "(defn local [inc {:keys [map] :or {map vec}}] (let [str 1] (inc (map str))))")
            u (unit-of g2 "a.core" "local")]
        (is (= #{["clojure.core/defn" :core] ["clojure.core/let" :core] ["clojure.core/vec" :core]} (refs g2 u))
            "parameters, destructuring and bindings, not the defaults")
        (is (= "(defn local [inc {:keys [map] :or {map vec}}] (let [str 1] (inc (map str))))" (text/unit-text g2 u))))
      (let [g2 (create g "(defn sym [] [(#clj/sym inc 1) '(map)])")
            u (unit-of g2 "a.core" "sym")]
        (is (= #{["clojure.core/defn" :core]} (refs g2 u)) "tagged, or quoted: data")
        (is (str/includes? (get (texts g2) "src/a/core.clj") "(defn sym [] [(inc 1) '(map)])"))
        (is (= "(defn sym [] [(#clj/sym inc 1) '(map)])" (text/unit-text g2 u)) "and printed so"))
      (let [g2 (create g "(defn shadow [str] (clojure.core/str str))")
            u (unit-of g2 "a.core" "shadow")]
        (is (contains? (refs g2 u) ["clojure.core/str" :qualified]) "where a local shadows it, a var is qualified")
        (is (= "(defn shadow [str] (clojure.core/str str))" (text/unit-text g2 u)))))
    (testing "refusals name what to fix"
      (is (= "No var a.util/nope"
             (refusal #(put g "(defn run [x] (u/nope x))"))))
      (is (re-find #"definition of run no longer names it$"
                   (refusal #(put g "(defn runner [x] x)"))))
      (is (re-find #"Not readable as Clojure"
                   (refusal #(put g "(defn run [x]")))))))

(deftest an-alias-that-code-makes-is-not-a-library
  (let [comment-text "(comment\n  (require '[a.lww :as lww])\n  (lww/replica 1))"
        g (build {"src/a/lww.clj" "(ns a.lww)\n\n(defn replica [x] x)\n"
                  "src/a/s.clj" (str "(ns a.s)\n\n(defn start [x] x)\n\n^:rct/test\n" comment-text "\n\n(defn stop [x] x)\n")})
        start (unit-of g "a.s" "start")
        ns-id (get-in g [:files (:file start) :ns])
        put (fn [text] (edit/put-unit g :def (:id start) {:text text}))
        required (fn [g] (mapv #(get-in g [:namespaces (:target (:edge %)) :name]) (get-in g [:requires ns-id])))]
    (testing "a comment's own require, in the text written"
      (doseq [made ["(require '[a.lww :as lww])" "(require '[a [lww :as lww]])" "(require '[a.lww :as-alias lww])" "(alias 'lww 'a.lww)"]
              :let [g2 (put (str "(defn start [x]  x)\n\n^:rct/test\n(comment " made " (lww/replica 1))"))]]
        (is (= [] (required g2)) made)
        (is (str/includes? (get (texts g2) "src/a/s.clj") "(lww/replica 1)"))))
    (testing "in the code beside it"
      (is (= [] (required (edit/put-unit g :def (:id (unit-of g "a.s" "stop"))
                                         {:text "(defn stop [x] x)\n(comment (lww/replica 2))"})))))
    (testing "without one it is a library, and by its full name a var"
      (is (= ["set"] (required (put "(defn start [x] (set/union x))"))))
      (is (= ["a.lww"] (required (put "(defn start [x] (a.lww/replica x))")))))
    (testing "what is printed reads back"
      (is (= (parts start) (round-trip g start))))))

(deftest a-method-is-written
  (let
    [g (graph/build
         [{:path "src/a/u.clj" :text "(ns a.u)\n\n(defmulti f :k)\n"}
          {:path "src/a/c.clj"
           :text
             "(ns a.c\n  (:require [a.u :as u]))\n\n(defn h [x] (u/f x))\n"}])
     id (random-uuid)
     multi (fn [g] (some #(when (= "f" (:name %)) %) (vals (:vars g))))]
    (doseq [[path code] [["src/a/u.clj" "(defmethod f :z [_] 2)"]
                         ["src/a/c.clj" "(defmethod u/f :z [_] 2)"]]
            :let [with-it (edit/put-unit
                            g
                            :method
                            nil
                            {:id id :file path :text code})
                  without (edit/delete-unit with-it :method id)]]
      (testing path
        (is (= code (text/unit-text with-it (get-in with-it [:units id]))))
        (is (= (multi g) (multi with-it) (multi without))
            "the multimethod stays its own definition's")))))

(deftest a-local-is-one-where-it-is-bound
  (let [g (build {"src/a/core.clj" "(ns a.core)\n\n(defn f [x] x)\n\n(defn g [x] x)\n"})
        ns-id (:ns (first (vals (:files g))))
        f (some #(when (= "f" (:name %)) (:id %)) (vals (:vars g)))
        ;; for each f that is no name of a var defined: whether it is the var
        fs (fn [body]
             (for [n (mapcat #(tree-seq :children :children %) (text/read-items g ns-id (str "(defn g [x] " body ")")))
                   :when (or (= f (:target-var n)) (= "f" (:value n)))]
               (if (= f (:target-var n)) 'var 'local)))]
    (doseq [[body is-to-be]
            '{"(let [f (f x)] (f 2))" [local var local]
              "(let [y (f x) f y z (f 1)] f)" [var local local local]
              "(let [{:keys [f] :or {f 1}} (f x)] f)" [local local var local]
              "(let [f ; (f)\n (f x)] f)" [local var local]
              "(loop [f (f x)] (recur f))" [local var local]
              "(when-let [f (f x)] f)" [local var local]
              "(if-let [f (f x)] f (f 1))" [local var local var]
              "(if-some [f (f x)] f (f 1))" [local var local var]
              "(for [y (f x) :when (f y) :let [f (f y) z f] :while f] f)" [var var local var local local local]
              "(doseq [f (f x) y f] (f y))" [local var local local]
              "(with-open [f (f x)] f)" [local var local]
              "(with-local-vars [f (f x)] f)" [local local local]
              "(as-> (f x) f (f 1))" [var local local]
              "(let [h (fn [f] (f x))] (h f))" [local local var]
              "(fn f [y] (f y))" [local local]
              "(letfn [(f [y] (f y))] (f x))" [local local local]
              "(let [x 1] (let [f (f x)] f) (f x))" [local var local var]
              "`(let [y# (f 1)] y#)" [var]}]
      (is (= is-to-be (fs body)) body))))
