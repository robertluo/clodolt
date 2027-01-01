(ns robertluo.clodolt.clojure.graph-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.view :as view]))

(def lib "(ns x.y)\n(defn thing [] 1)\n(defmacro mac [& body] nil)\n")

(defn- build [& path-texts]
  (graph/build (map (fn [[p t]] {:path p :text t}) (partition 2 path-texts))))

(defn- file-of [g path] (some (fn [[id f]] (when (= path (:path f)) id)) (:files g)))

(defn- canon-file [g path] (get-in (graph/canonical g) [:files path]))

(defn- all-nodes [g path]
  (mapcat #(tree-seq :children :children %) (mapcat :items (:units (canon-file g path)))))

(defn- refs
  "The reference edges of a file, as [target spelling]."
  [g path]
  (for [n (all-nodes g path) :when (= :reference (:role n))]
    [(or (:target-var n) (:target-ns n)) (:spelling n)]))

(defn- literal-symbols [g path]
  (set (for [n (all-nodes g path) :when (and (= :symbol (:tag n)) (nil? (:role n)))] (:value n))))

(defn- a [& lines] (str/join "\n" lines))

(deftest spellings
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b (:require [x.y :as xy :refer [thing]] [clojure.string]))"
                              "(defn f [] 1)"
                              "(defn g [] (xy/thing) (thing) (x.y/thing) (f) (inc 1) (clojure.string/trim \"\"))"))]
    (is (= #{["x.y/thing" :alias] ["x.y/thing" :refer] ["x.y/thing" :qualified] ["a.b/f" :same-ns]
             ["clojure.core/inc" :core] ["clojure.string/trim" :qualified]}
           (set (remove #(#{"clojure.core/defn"} (first %)) (refs g "a/b.clj")))))))

(deftest conservative-resolution
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b (:require [x.y :as xy]))"
                              "(defn f [map k] (map k) (let [v 1] (inc v)))"
                              "(defn g [] (xy/mac (f 1) (inc 2)) '(f) `(f ~(f)))"))
        literals (literal-symbols g "a/b.clj")
        targets (frequencies (map first (refs g "a/b.clj")))]
    (testing "a local shadowing a var stays literal"
      (is (contains? literals "map"))
      (is (nil? (targets "clojure.core/map"))))
    (testing "an unknown macro's head resolves, its arguments stay literal"
      (is (= 1 (targets "x.y/mac")))
      (is (contains? literals "inc")))
    (testing "quoted data stays literal; syntax-quote resolves like the reader"
      (is (= 2 (targets "a.b/f")) "`(f ...) and ~(f), not '(f) nor (f 1) under xy/mac"))))

;; Each holds one call of `f`, in a method.
(def method-forms
  {"reify" "(defn mk [c] (reify P (m [_ x] (f c x))))"
   "a method of Object" "(defn mk [c] (reify Object (toString [_] (f c 1))))"
   "deftype" "(deftype T [c] P (m [_ x] (f c x)))"
   "defrecord" "(defrecord T [c] P (m [_ x] (f c x)))"
   "extend-type" "(extend-type String P (m [c x] (f c x)))"
   "extend-protocol" "(extend-protocol P String (m [c x] (f c x)))"
   "proxy" "(defn mk [c] (proxy [Object] [] (toString [] (f c 1))))"
   "arities of a proxy" "(defn mk [c] (proxy [Object] [] (toString ([] (f c 1)))))"
   "metadata" "(defn mk [c] (reify P (^String m ^String [_ x] (f c x))))"
   "a comment before the parameters" "(defn mk [c] (reify P (m ; why\n [_ x] (f c x))))"
   "in a let" "(defn mk [c] (let [d {:c c}] (reify P (m [_ x] (f d x)))))"})

(deftest a-conditional-head-is-its-branches
  (let [within (fn [head]
                 (let [g (build "x/y.clj" lib
                                "a/b.cljc" (a "(ns a.b (:require #?@(:clj [[x.y :as xy] [lib.b :as b]] :cljs [[lib.c :as c]])))"
                                              (str "(defn f [x] (" head " (dec x)))")))]
                   (if (contains? (literal-symbols g "a/b.cljc") "dec") :literal :resolved)))]
    (doseq [[head what] {"#?(:clj xy/mac :cljs str)" :literal
                         "#?(:clj str :cljs c/x)" :literal
                         "#?(:clj b/x :cljs c/x)" :literal
                         "#?(:clj #?(:bb str :default xy/mac) :cljs str)" :literal
                         "#?(;; why\n :clj xy/mac :cljs str)" :literal
                         "#?(:clj xy/thing :cljs str)" :resolved
                         "#?(:clj str :cljs :k)" :resolved
                         "#?(:cljs str)" :resolved}]
      (is (= what (within head)) head))))

(deftest methods-are-no-calls
  (let [head "(ns a.b (:require [x.y :as xy]))\n(defprotocol P (m [_ x]))\n(defn f [c x] x)\n"
        in (fn [ext code] (build "x/y.clj" lib (str "a/b." ext) (str head code)))
        calls (fn [ext code] (count (filter #{["a.b/f" :same-ns]} (refs (in ext code) (str "a/b." ext)))))]
    (testing "what a method's body calls is a reference"
      (is (= (update-vals method-forms (constantly 1)) (update-vals method-forms (partial calls "clj")))))
    (testing "in a reader conditional too, spliced or not"
      (is (= 1 (calls "cljc" "(defn mk [c] (reify P #?(:clj (m [_ x] (f c x)))))")))
      (is (= 1 (calls "cljc" "(defn mk [c] (reify #?@(:clj [P (m [_ x] (f c x))])))"))))
    (testing "its name stays literal, and so does a local that has a var's name"
      (is (contains? (literal-symbols (in "clj" "(deftype T [f] P (m [_ x] (f x)))") "a/b.clj") "m"))
      (is (= 0 (calls "clj" "(deftype T [f] P (m [_ x] (f x)))")))
      (is (= 0 (calls "clj" "(defn mk [f] (reify P (m [_ x] (f x))))"))))
    (testing "an unknown macro stays one: in a method, for a type, among a proxy's arguments"
      (is (= 0 (calls "clj" "(defn mk [c] (reify P (m [_ x] (xy/mac (f c x)))))")))
      (is (= 0 (calls "clj" "(extend-protocol P (xy/mac (f 1 2)) (m [_ x] x))")))
      (is (= 0 (calls "clj" "(defn mk [c] (proxy [Object] [(xy/mac [c] (f c 1))] (toString [] \"\")))"))))))

(deftest reader-resolved-keywords
  (let [g (build "x/y.clj" lib
                 "a/b.clj" "(ns a.b (:require [x.y :as xy]))\n(def m {::xy/k #::xy{:a 1} ::own 2})")]
    (is (= [["x.y" :alias] ["x.y" :alias]] (filter #(= "x.y" (first %)) (refs g "a/b.clj"))))))

(deftest definitions
  (let [g (build "a/b.clj" (a "(ns a.b)"
                              "(declare f)"
                              "(def ^:private x 1)"
                              "(defn f [] x)"
                              "(defrecord R [a])"
                              "(other/defthing hidden 1)"))
        vars (set (keys (:vars (graph/canonical g))))]
    (is (every? vars ["a.b/x" "a.b/f" "a.b/R" "a.b/->R" "a.b/map->R"]))
    (is (not (vars "a.b/hidden")) "a var defined by an unknown macro is not a var")
    (is (some #{["a.b/f" :same-ns]} (refs g "a/b.clj")) "declare of a defined var is a reference")
    (doseq [path ["a/b.clj" "a/b.cljs" "a/b.cljc"] :let [g (build path "(ns a.b)\n(declare f)\n(defn g [] (f))\n(defn f [] 1)")]]
      (is (= 2 (count (filter #(= :def (:kind %)) (vals (:units g))))) (str "and no definition of its own: " path)))
    (is (every? #(contains? (:units g) (:unit %)) (remove :external? (vals (:vars g))))
        "every project var knows the unit defining it")))

(deftest links-in-docstrings-and-comments
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b \"see [[f]]\" (:require [x.y :as xy]))"
                              ";; uses [[xy/thing]] and [[nope]]"
                              "(defn f \"calls [[xy/thing]], see [[x.y]]\" [] (xy/thing))"))]
    (is (= {["a.b/f" :same-ns] 1 ["x.y/thing" :alias] 3 ["x.y" :qualified] 1}
           (frequencies (remove #(#{"clojure.core/defn"} (first %)) (refs g "a/b.clj")))))
    (is (str/includes? (view/render g (file-of g "a/b.clj")) "[[nope]]") "an unresolved link stays text")))

(deftest requires
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b (:require [x.y :as xy] [side.effect] (clojure [set :as set] string)"
                              "                  #?(:clj [never.read :as nr])))"
                              "(defn f [] (xy/thing))")
                 "c.cljc" "(ns c (:require #?(:clj [x.y :as xy])))\n(defn g [] (xy/thing))")
        items (get-in (graph/canonical g) [:requires "a.b"])]
    (is (= [["x.y" :derived nil] ["side.effect" :explicit nil] ["clojure.set" :explicit nil] ["clojure.string" :explicit nil]
            ["never.read" :explicit :clj]]
           (map (fn [{e :edge}] [(:target e) (:origin e) (:on e)]) items)))
    (is (not (contains? (literal-symbols g "c.cljc") "xy/thing"))
        "a reference through a require in a conditional is one")))

(deftest units
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b (:require [x.y :as xy]))"
                              "(defmulti m :k)"
                              "(defmethod m :a [_] 1)"
                              "(defprotocol P (p [_]))"
                              "(extend-protocol P String (p [_] 1))"
                              "(xy/mac q)"
                              "(def v 1)"))]
    (is (= [{:kind :ns :ns "a.b"} {:kind :def :var "a.b/m"} {:kind :method :var "a.b/m"}
            {:kind :def :var "a.b/P"} {:kind :extend :var "a.b/P"} {:kind :def :var "a.b/v"}]
           (mapv :identity (:units (canon-file g "a/b.clj")))))))

(deftest renaming-in-the-graph
  (let [g (build "x/y.clj" lib
                 "a/b.clj" (a "(ns a.b (:require [x.y :as xy :refer [thing]]))"
                              ";; see [[xy/thing]]"
                              "(defn f \"[[thing]]\" [] (xy/thing) (thing) ::xy/k)"))
        thing (some (fn [[id v]] (when (= "thing" (:name v)) id)) (:vars g))
        a-ns (some (fn [[id n]] (when (= "a.b" (:name n)) id)) (:namespaces g))
        g2 (-> g
               (assoc-in [:vars thing :name] "stuff")
               (update-in [:requires a-ns] #(mapv (fn [i] (cond-> i (= "xy" (get-in i [:edge :alias]))
                                                            (assoc-in [:edge :alias] "z")))
                                                  %)))
        text (view/render g2 (file-of g2 "a/b.clj"))]
    (is (= (str "(ns a.b\n  (:require [x.y :as z :refer [stuff]]))\n\n"
                ";; see [[z/stuff]]\n"
                "(defn f \"[[stuff]]\" [] (z/stuff) (stuff) ::z/k)\n")
           text))))

(deftest files-without-a-namespace-stay-literal
  (let [g (build "deps.edn" "{:deps {a/b {:mvn/version \"1\"}}}" "script.clj" "(require '[x.y :as xy])\n(xy/thing)")]
    (is (empty? (refs g "deps.edn")))
    (is (empty? (refs g "script.clj")))))

(deftest definitions-in-conditionals
  (let [units (fn [& forms]
                (let [g (build "a/b.cljc" (apply a "(ns a.b)" "(defn f [x] x)" forms))]
                  (for [u (:units (canon-file g "a/b.cljc")) :let [{:keys [kind var]} (:identity u)] :when (not= :ns kind)] [kind var (count (:items u))])))
        f [:def "a.b/f" 1]]
    (is (= [f [:def "a.b/g" 1]] (units "#?(:clj (defn g [x] (f x)))")) "each a unit of its own, like any")
    (is (= [f [:def "a.b/g" 1]] (units "#?(:clj (defn g [] 1) :cljs (defn g [] 2))")))
    (is (= [f [:def "a.b/g" 1]] (units "#?(:cljs 1 :clj (def g 1) :bb (def h 2))")) "about the first")
    (is (= [f [:def "a.b/g" 1]] (units "#?@(:clj [(def g 1) (def h 2)])")))
    (is (= [f [:def "a.b/g" 1]] (units "#?(:clj #?(:bb 1 :clj (def g 1)))")))
    (is (= [f [:def "a.b/g" 3]] (units ";; why" "#?(;; so" " :clj (def g 1))" "(comment (f 1))")) "with what is attached to it")
    (is (= [[:def "a.b/f" 2]] (units "#?(:clj (do (def g 1)))")) "no other goes by itself")
    (is (= [[:def "a.b/f" 2]] (units "#?(:clj (set! *warn-on-reflection* true))")))
    (is (= [[:def "a.b/f" 2]] (units "#?(:clj (extend-protocol P String))")))))

(deftest a-comment-defines-nothing
  (let [of (fn [& forms] (apply build ["a/b.clj" (apply a "(ns a.b)" forms)]))
        own (fn [g] (set (map :name (remove :external? (vals (:vars g))))))
        used (fn [g nm] (count (filter #{[(str "a.b/" nm) :same-ns]} (refs g "a/b.clj"))))]
    (let [g (of "(defn f \"Of [[conn]].\" [conn] conn)" "^:rct/test" "(comment (def conn 1) (defn- g [] (f conn)) (defrecord R []) (->R) (g))" "(comment (def conn 2) conn)")]
      (is (= #{"f"} (own g)))
      (is (= 1 (used g "f")) "what it uses is known")
      (is (contains? (literal-symbols g "a/b.clj") "conn")))
    (let [g (of "(def state 1)" "(comment (def state 2) (inc state))")]
      (is (= #{"state"} (own g)))
      (is (= 2 (used g "state")) "a name that is there is that one's, and a rename reaches it"))
    (is (= #{"f" "g"} (own (of "(defn f [] (def g 1))"))) "what runs does")))
