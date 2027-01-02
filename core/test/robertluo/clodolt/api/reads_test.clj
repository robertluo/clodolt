(ns robertluo.clodolt.api.reads-test
  "What the collections of a project answer, of one that is a value."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt.api.edit :as beside]
            [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.findings :as findings]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.graphs :as graphs]))

(def ^:private s0
  (graphs/start {"NOTES" "notes\n"
                 "src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n\n(defn other [x] (helper x))\n"
                 "src/a/core.clj" "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}))
(def ^:private g0 (graphs/at s0 "main"))
(def ^:private main (:change (changes/commit s0 (graphs/commit-of s0 "main"))))
(def ^:private helper (graphs/var-id g0 "a.util" "helper"))
(def ^:private util (graphs/ns-id g0 "a.util"))

(defn- reader [s]
  (let [env (graphs/finding (fn [g _] #{{:var/id (graphs/var-id g "a.util" "other")}}))]
    {:state s :immutable #{"main"}
     :graph-at (partial graphs/graph-at s)
     :conflicted? #(boolean (seq (:conflicts (graphs/graph-at s %))))
     :packed #(assoc % :packed? true)
     :stale-uses #(findings/stale-uses env s %1 %2 nil)
     :stale-uses-in #(findings/stale-uses-in env s %)
     :violations #(findings/violations env s %1 %2)
     :violations-in #(findings/violations env s (:parents (changes/commit s %)) %)
     :may-touch? (constantly true)
     :remembered (fn [_ _ f] (f))}))
(defn- all [s k] ((get-in reads/collections [k :all]) (reader s)))
(defn- one [s k q] ((get-in reads/collections [k :one]) (reader s) q))
(defn- fits? [k x] (m/validate (schema/schema k) x))
(defn- does [s & effects] (first (graphs/does s effects)))
(defn- renames [c nm] [:vars {:change/id c :var/id helper} {:var/name nm}])
(defn- notes [c text] [:assets {:change/id c :asset/path "NOTES"} {:asset/content (.getBytes ^String text)}])

(deftest changes-and-branches
  (let [[s x] (graphs/change s0 ["main"] #(renames % "assist"))
        s (does s [:branches nil {:branch/name "b" :branch/change x}])
        s (assoc-in s [:heads "main@origin"] (graphs/commit-of s "main"))
        [c :as cs] (all s :changes)]
    (is (every? #(fits? ::schema/change %) cs))
    (is (= [x [main] ["b"] false false] ((juxt :change/id :change/parents :change/branches :change/immutable? :change/conflicted?) c)))
    (is (= [true ["main" "main@origin"]] ((juxt :change/immutable? :change/branches) (one s :changes {:branch/name "main"}))))
    (is (= c (one s :changes {:change/id x}) (one s :changes {:change/id (subs x 0 12)}) (one s :changes {:branch/name "b"})) "a prefix is enough")
    (is (= [nil nil nil] (map #(one s :changes %) [{:change/id "kzkzkz"} {:branch/name "nope"} {:branch/name (str "clodolt/change/" x)}])))
    (is (nil? (one s :changes {:change/id ""})) "what several begin with is none")
    (is (= [["b" x false] ["main" main true] ["main@origin" main true]] (sort (map (juxt :branch/name :branch/change :branch/protected?) (all s :branches)))))
    (is (= x (:branch/change (one s :branches {:branch/name "b"}))))
    (is (nil? (one s :branches {:branch/name "nope"})))
    (testing "conflicts are told"
      (let [[s y] (graphs/change s ["main"] #(renames % "aid")), [s z] (graphs/change s [x y])]
        (is (true? (:change/conflicted? (one s :changes {:change/id z}))))
        (is (every? #(fits? ::schema/conflict %) (one s :conflicts {:change/id z})))))))

(deftest changes-found
  (let [[s x] (graphs/change s0 ["main"] #(renames % "assist"))
        [s y] (graphs/change s [x])
        [s z] (graphs/change s ["main"])
        s (does s [:changes {:change/id y} {:change/description "Cut the tail"}] [:changes {:change/id z} {:change/description "Cut the head"}]
                [:branches nil {:branch/name "tail" :branch/change y}])
        ids (fn [q] (some->> (one s :changes/found q) (map :change/id)))
        listed (map :change/id (all s :changes))]
    (is (= [y x main] (take 3 (ids {:change/id y})) (take 3 (ids {:branch/name "tail"}))) "a change, then what it sits on")
    (is (= (remove #{z} listed) (ids {:change/id y})) "in the order all are in")
    (is (= [z main] (take 2 (ids {:change/id (subs z 0 12)}))))
    (is (= (all s :changes) (one s :changes/found {})))
    (is (= [#{y z} #{y} #{y}] (map #(set (ids {:change/matching %})) ["cut" "CUT tail" (subs y 0 10)])))
    (is (= [[y] []] [(ids {:change/id y :change/matching "cut"}) (ids {:change/id x :change/matching "cut"})]) "among those of one")
    (is (= [nil nil] (map ids [{:change/id "kzkz"} {:branch/name "no" :change/matching "cut"}])))
    (is (every? #(fits? ::schema/change %) (one s :changes/found {:change/id y})))))

(deftest hidden-branches-are-not-told
  (let [[s x] (graphs/change s0 ["main"])
        hidden (str "clodolt/change/" x)]
    (is (contains? (changes/heads s) hidden))
    (is (= [] (:change/branches (one s :changes {:change/id x}))))
    (is (= ["main"] (map :branch/name (all s :branches))))
    (is (= [nil nil nil] [(one s :changes {:branch/name hidden}) (one s :branches {:branch/name hidden}) (one s :commits {:branch/name hidden})]))
    (testing "a divergent change is not one"
      (let [was (graphs/commit-of s x), s (assoc-in (does s (renames x "assist")) [:heads "old"] was)]
        (is (= 2 (count (filter #(= x (:change/id %)) (all s :changes)))))
        (is (nil? (one s :changes {:change/id x})))
        (is (= [was x] ((juxt :change/commit :change/id) (one s :changes {:change/commit was}))) "but by its commit")
        (is (nil? (one s :changes {:change/commit "no"})))
        (testing "and what is on it says on which"
          (let [[s1 x] (graphs/change s0 ["main"]), [s1 y] (graphs/change s1 [x]), was (graphs/commit-of s1 x)
                s (assoc-in (does s1 (renames x "assist")) [:heads "old"] was), on (fn [s] (one s :changes {:change/id y}))]
            (is (nil? (:change/parent-commits (on s1))) "of one version there is nothing to say")
            (is (= [(:commit (last (changes/versions s x)))] (:change/parent-commits (on s))))
            (is (not= [was] (:change/parent-commits (on s))))
            (is (fits? ::schema/change (on s)))))))))

(deftest operations
  (let [s (graphs/operation s0 [[:changes nil {:change/parents ["main"] :change/description "W"}]])
        [o] (all s :operations)]
    (is (fits? ::schema/operation (first (all (update s :ops (fn [os] (map #(assoc % :time (java.time.Instant/ofEpochMilli 1)) (force os)))) :operations))))
    (is (= [:new {"main" main}] ((juxt :op/kind :op/branches) o)) "hidden branches are not told")
    (is (= o (one s :operations {:op/id (:op/id o)})))))

(deftest commits
  (let [[s x] (graphs/change s0 ["main"]), s (does s [:branches nil {:branch/name "b" :branch/change x}])
        c (graphs/commit-of s x)]
    (is (= [c] (map :commit/id (one s :commits {:branch/name "b" :commit/since [(graphs/commit-of s "main")]}))))
    (is (= 3 (count (one s :commits {:branch/name "b"}))))
    (is (:packed? (one s :commits {:commit/id c})))
    (is (= [nil nil nil] (map #(one s :commits %) [{:commit/id "no"} {:branch/name "no"} {:branch/name (str "clodolt/change/" x)}])))))

(deftest code
  (let [at (fn [k & [q]] (one s0 k (assoc q :change/id main)))
        v (at :vars {:var/ns "a.util" :var/name "helper"})
        d (at :definitions {:definition/id (:var/definition v)})]
    (is (= helper (:var/id v)))
    (is (= [nil nil] [(at :vars {:var/ns "a.core" :var/name "helper"}) (one s0 :vars {:change/id "kzkz"})]))
    (is (= "(defn helper [x] (inc x))" (:definition/code d)))
    (is (= "(defn run [x] (u/helper x))" (some #(when (str/includes? % "run") %) (map :definition/code (at :definitions)))))
    (is (= 2 (count (at :references {:var/id helper}))) "used by other and by run")
    (is (every? #(fits? ::schema/reference %) (at :references {:var/id helper})))
    (is (str/starts-with? (at :files/text {:file/path "src/a/util.clj"}) "(ns a.util)"))
    (is (nil? (at :files/text {:file/path "no"})))
    (is (= [{:asset/path "NOTES" :asset/size 6 :asset/executable? false}] (at :assets/index)) "without the bytes")
    (is (false? (:asset/executable? (first ((get-in reads/collections [:assets/index :one])
                                            (assoc (reader s0) :graph-at (constantly {:assets {"x" {:path "x" :content (byte-array 0)}}})) {:change/id main})))))
    (is (= (at :vars) (reads/code-entities (reader s0) main :vars)))
    (is (nil? (reads/code-entities (reader s0) "kzkz" :vars)))))

(deftest diffs
  (let [[s x] (graphs/change s0 ["main"])
        diff (fn [s c] (one s :diffs {:change/id c}))
        told (fn [d] (map (juxt :diff/collection :diff/status) (:diff/entries d)))]
    (is (= {:diff/change x :diff/base main :diff/entries []} (diff s x)) "nothing done")
    (let [d (diff (does s (renames x "assist")) x)]
      (is (fits? ::schema/diff d))
      (is (= [[:vars :changed "helper" "assist"]]
             (for [{:diff/keys [collection status old new]} (:diff/entries d)] [collection status (:var/name old) (:var/name new)])) "both sides there"))
    (is (= [] (told (diff (does s (notes x "notes\n")) x))) "the same bytes again are no change")
    (is (= [[:assets :changed]] (told (diff (does s (notes x "more\n")) x))))
    (is (= [[:assets :removed]] (told (diff (does s [:assets {:change/id x :asset/path "NOTES"} nil]) x))))
    (is (= #{:added} (set (map second (told (diff s main))))) "the first adds everything")))

(deftest histories
  (let [[s x] (graphs/change s0 ["main"] #(renames % "assist") #(notes % "more\n"))
        [s y] (graphs/change s [x] #(renames % "aid"))
        history (fn [c q] (one s :history (assoc q :change/id c)))
        steps (fn [h] (for [{:history/keys [change entries]} h] [change (mapv (juxt :diff/collection :diff/status) entries)]))
        h (history y {:var/id helper})]
    (is (= [[y [[:vars :changed]]] [x [[:vars :changed]]] [main [[:vars :added] [:definitions :added]]]]
           (sort-by #(.indexOf ^java.util.List [y x main] (first %)) (steps h))) "its entries only")
    (is (= ["assist" "aid"] (let [e (first (:history/entries (some #(when (= y (:history/change %)) %) h)))] [(:var/name (:diff/old e)) (:var/name (:diff/new e))])))
    (is (= x (:history/base (some #(when (= y (:history/change %)) %) h))))
    (is (= #{x main} (set (map first (steps (history x {:var/id helper}))))) "what came after is not its history")
    (is (= {x [[:assets :changed]] main [[:assets :added]]} (into {} (steps (history y {:asset/path "NOTES"})))))
    (is (= [] (history y {:asset/path "nothing"}) (history y {})))
    (let [n (into {} (steps (history y {:ns/id util})))]
      (is (= #{y x main} (set (keys n))))
      (is (= #{:namespaces :files :vars :definitions} (set (map first (n main)))) "a namespace: its vars, units and file"))
    (testing "newest first"
      (let [dated (reduce (fn [s [c t]] (assoc-in s [:made (graphs/commit-of s c) :date] (java.util.Date. (long t)))) s [[main 1] [x 2] [y 3]])]
        (is (= [y x main] (map :history/change (one dated :history {:change/id y :var/id helper}))))))
    (testing "a unit gone with its file's namespace is found where it was"
      (let [[s z] (graphs/change s [y] (fn [z] [:files {:change/id z :file/path "src/a/core.clj"} nil]))
            core (graphs/ns-id g0 "a.core")]
        (is (some #{[:definitions :removed]} (get (into {} (steps (one s :history {:change/id z :ns/id core}))) z)))))))

(deftest what-extends-a-var-is-its-history
  (let [s (graphs/start {"src/a/m.clj" "(ns a.m)\n\n(defmulti m :k)\n\n(defmethod m :a [x] x)\n\n(defprotocol P (pm [this]))\n\n(extend-protocol P String (pm [this] this))\n"})
        g (graphs/at s "main")
        touched (fn [nm] (set (map :diff/collection (mapcat :history/entries (one s :history {:change/id main :var/id (graphs/var-id g "a.m" nm)})))))]
    (is (= #{:vars :definitions :methods} (touched "m")))
    (is (= #{:vars :definitions :extensions} (touched "P")))))

(deftest compared-with-another
  (let [[s x] (graphs/change s0 ["main"] #(renames % "assist") #(notes % "more\n"))
        [s y] (graphs/change s [x])
        paths (fn [q] (some->> (one s :files/diffs q) (mapv :file/path)))]
    (is (= ["NOTES" "src/a/core.clj" "src/a/util.clj"] (paths {:change/id x}) (paths {:change/id y :diff/base main})))
    (is (= [] (paths {:change/id y})))
    (is (= ["NOTES"] (paths {:change/id x :file/path "NOTES"})))
    (is (nil? (paths {:change/id x :diff/base "kzkz"})))
    (is (= 3 (count (paths {:change/id main}))) "the first, with nothing")
    (is (nil? (one s :affected {:change/id x :diff/base "kzkz"})))
    (is (= ["a.util/assist" "NOTES"] (map :affected/name (:affected/changed (one s :affected {:change/id y :diff/base main})))))
    (is (= [] (:affected/changed (one s :affected {:change/id y}))))))

(deftest what-is-told-of-changes
  (let [takes-two #(graphs/code % (graphs/unit-id g0 "a.util" "helper") "(defn helper [x y] (+ x y))")
        [s a] (graphs/change s0 ["main"] takes-two)
        [s b] (graphs/change s ["main"] (fn [b] [:definitions nil {:change/id b :definition/file "src/a/core.clj" :definition/code "(defn twice [x] (u/helper (u/helper x)))"}])
                             (fn [b] [:decisions nil {:change/id b :decision/name "r" :decision/why "" :decision/where '[(uses ?unit ?v)]}]))
        [s m] (graphs/change s [a b])
        r (one s :affected {:change/id a})]
    (is (fits? ::schema/affected r))
    (is (= [[[:arguments]] ["a.core/run" "a.util/other"]] [(map :affected/how (:affected/changed r)) (sort (map :affected/name (:affected/direct r)))]))
    (let [[u :as us] (one s :stale-uses {:change/id m})]
      (is (fits? ::schema/stale-use u))
      (is (= ["a.core/twice" b [:arguments]] [(:stale/name u) (:stale/side u) (:affected/how (first (:stale/uses u)))]))
      (is (= us (one s :stale-uses {:change/id a :change/with b})))
      (is (= [] (one s :stale-uses {:change/id a})))
      (is (nil? (one s :stale-uses {:change/id a :change/with "kzkz"}))))
    (let [vs #(one s :violations %)]
      (is (fits? ::schema/violation (first (vs {:change/id b :diff/base nil}))))
      (is (= ["a.util/other"] (map :violation/item (:violation/found (first (vs {:change/id b :diff/base nil}))))) "all there is")
      (is (= [] (vs {:change/id b}) (vs {:change/id b :diff/base main})))
      (is (nil? (vs {:change/id b :diff/base "kzkz"}))))))

(deftest what-a-write-is-answered
  (let [[s x] (graphs/change s0 ["main"] #(renames % "assist"))
        s (does s [:branches nil {:branch/name "b" :branch/change x}])
        answer (fn [k q v r] (reads/written (reader s) [k q v] r))]
    (is (= x (:change/id (answer :changes nil {} {:id x})) (:branch/change (answer :branches nil {} {:branch "b"}))))
    (is (= "assist" (:var/name (answer :vars {} {} {:change x :id helper}))))
    (let [id (:definition/id (some #(when (= [helper] (:definition/vars %)) %) (one s :definitions {:change/id x})))
          wrote (partial answer :definitions {} {})]
      (is (= [";; Why"] (:definition/left-out (wrote {:change x :id id :left-out [";; Why"]}))) "and what it is without")
      (is (not (contains? (wrote {:change x :id id}) :definition/left-out))))
    (is (= "src/a/core.clj" (:file/path (answer :files {} {:file/path "src/a/core.clj"} {:change x :id "old"}))) "where it is now")
    (is (= (first (all s :operations)) (answer :operations nil {} {})))
    (is (= [true true] [(answer :changes {} nil {}) (answer :conflicts {} {} {})]))))

(deftest where-data-changed
  (let [paths (fn [changes & [change-of]] (reads/changed-paths "t" {:changes changes} (or change-of (constantly nil)) [:counts]))
        x (apply str (repeat 32 "x"))]
    (is (= [] (paths [])))
    (is (= [[:projects :t :changes] [:projects :t :changes/found] [:projects :t :branches] [:projects :t :remotes] [:projects :t :operations] [:projects :t :totals]] (paths [["b" nil "c"]])))
    (let [p (paths [[(str "clodolt/change/" x) nil "c"]])]
      (doseq [k [:definitions :files/text :affected :history :counts]] (is (some #{[:projects :t k {:change/id x}]} p) k))
      (is (= p (distinct p)))
      (is (= p (paths [["main" nil "c"]] {"c" x}) (paths [[(str "clodolt/change/" x) nil "c"] ["main" nil "c"]] {"c" x})) "a named branch moved to it, too"))))

(deftest text-diffs-of-files
  (let [g (graph/build [{:path "src/a/util.clj" :text "(ns a.util)\n\n(defn helper [x] (inc x))\n"}
                        {:path "src/a/core.clj" :text "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}
                        {:path "src/a/other.clj" :text "(ns a.other)\n\n(defn alone [] 1)\n"}])
        helper (some #(when (= "helper" (:name %)) (:id %)) (vals (:vars g)))
        paths #(mapv :file/path (reads/text-diffs g %))]
    (testing "a rename reaches every file that prints the var, and no other"
      (let [d (reads/text-diffs g (edit/rename-var g helper "assist"))]
        (is (= ["src/a/core.clj" "src/a/util.clj"] (mapv :file/path d)))
        (is (= :changed (:diff/status (first d))))
        (is (str/includes? (:text/new (first d)) "(u/assist x)"))
        (is (str/includes? (:text/old (first d)) "(u/helper x)"))))
    (testing "an edit, its own file"
      (let [run (some #(when (= "run" (:name %)) (:unit %)) (vals (:vars g)))]
        (is (= ["src/a/core.clj"] (paths (edit/put-unit g :def run {:text "(defn run [x] (u/helper (inc x)))"}))))))
    (testing "files added and removed; other files by their bytes"
      (let [b (-> g
                  (edit/delete-file "src/a/other.clj")
                  (beside/create-asset "NOTES" {:asset/content (.getBytes "hi\n")})
                  (beside/create-asset "logo.png" {:asset/content (byte-array [0 1 2])}))]
        (is (= [{:file/path "NOTES" :diff/status :added :text/new "hi\n"}
                {:file/path "logo.png" :diff/status :added :file/binary? true}
                {:file/path "src/a/other.clj" :diff/status :removed :text/old "(ns a.other)\n\n(defn alone [] 1)\n"}]
               (reads/text-diffs g b)))))
    (is (= [] (reads/text-diffs g g)) "nothing changed")))

(deftest how-many-there-are
  (let [[s x] (graphs/change s0 ["main"])
        s (does s (graphs/code x (graphs/unit-id (graphs/at s x) "a.util" "helper") "(defn helper [x] (dec x))"))
        total (fn [of & [q]] (one s :totals (assoc q :total/of of)))
        listed (fn [k] (count (all s k)))]
    (is (= [(listed :changes) (listed :operations)] [(total :changes) (total :operations)]))
    (doseq [q [{} {:change/id x} {:branch/name "main"} {:change/matching "no such words"}]]
      (is (= (count (one s :changes/found q)) (total :changes/found q)) q))
    (doseq [q [{} {:diff/units? true} {:diff/units? false}] :let [q (assoc q :change/id x)]]
      (is (= (count (:diff/entries (one s :diffs q))) (total :diffs q)) q))
    (is (pos? (total :diffs {:change/id x :diff/units? true})))
    (is (= [nil nil] [(total :changes/found {:change/id "kzkz"}) (total :diffs {:change/id "kzkz"})]) "of none there is")))

(deftest what-is-untested
  (let [[s x] (graphs/change s0 ["main"])
        s (does s (graphs/code x (graphs/unit-id (graphs/at s x) "a.util" "helper") "(defn helper [x] (dec x))"))
        r (one s :untested {:change/id x}), all-there (one s :untested {:change/id x :diff/base nil})]
    (is (= ["a.util/helper"] (map :untested/name r)))
    (is (= [{:definition/id (graphs/unit-id (graphs/at s x) "a.util" "helper")} "src/a/util.clj"] ((juxt :untested/in :untested/file) (first r))))
    (is (= r (one s :untested {:change/id x :diff/base main})))
    (is (< 1 (count all-there)))
    (is (nil? (one s :untested {:change/id x :diff/base "kzkz"})))))

(deftest what-is-unused
  (let [[s x] (graphs/change s0 ["main"] (fn [c] [:definitions nil {:change/id c :definition/file "src/a/util.clj" :definition/code "(defn- extra [] 1)"}]))
        r (one s :unused {:change/id x})]
    (is (= [["a.util/extra" true]] (map (juxt :unused/name :unused/private?) r)))
    (is (= r (one s :unused {:change/id x :diff/base main})))
    (is (< 1 (count (one s :unused {:change/id x :diff/base nil}))))
    (is (nil? (one s :unused {:change/id x :diff/base "kzkz"})))))

(deftest only-what-is-taken-is-worked-out
  (let [[s c] (reduce (fn [[s on] i] (graphs/change s [on] #(renames % (str "h" i)))) [s0 "main"] (range 12))
        asked (atom #{})
        r (assoc (reader s)
                 :remembered (fn [what k f] (when (= :diffs what) (swap! asked conj k)) (f))
                 :conflicted? (fn [c] (swap! asked conj c) false))
        read-of (fn [k q] (reset! asked #{}) (if q ((get-in reads/collections [k :one]) r q) ((get-in reads/collections [k :all]) r)))
        took (fn [n xs] [(count (take n xs)) (count @asked)])]
    (is (= [3 3] (took 3 (read-of :history {:change/id c :var/id helper}))))
    (is (= [13 14] (took 99 (read-of :history {:change/id c :var/id helper}))))
    (testing "a diff's units, and what is not of units"
      (let [of (fn [q] (map :diff/collection (:diff/entries ((get-in reads/collections [:diffs :one]) r (assoc q :change/id main)))))
            [all units others] (map of [{} {:diff/units? true} {:diff/units? false}])]
        (is (= [true #{:definitions} false] [(= (frequencies all) (frequencies (concat units others))) (set units) (contains? (set others) :definitions)]))))
    (testing "nor what cannot have changed it"
      (let [r (assoc r :may-touch? (fn [_ to _] (= to (graphs/commit-of s c))))]
        (is (= [c] (map :history/change ((get-in reads/collections [:history :one]) r {:change/id c :var/id helper}))))))
    (is (= [0 0] (took 0 (read-of :changes nil)))))
  (let [ops (for [i (range 1200)] {:id (str i) :kind :new :heads {}})]
    (is (= 1200 (count (all (assoc s0 :ops ops) :operations))) "all there are")))
