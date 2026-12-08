(ns robertluo.clodolt.graph-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.view :as view]))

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
    (is (= [["x.y" :derived] ["side.effect" :explicit] ["clojure.set" :explicit] ["clojure.string" :explicit]]
           (keep #(when-let [e (:edge %)] [(:target e) (:origin e)]) items)))
    (is (= 1 (count (filter :literal items))) "a reader conditional stays literal")
    (is (contains? (literal-symbols g "c.cljc") "xy/thing")
        "a reference through a literal require stays literal")))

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
