(ns robertluo.clodolt.things-test
  "What a database is told of a graph, and another machine; what is told is read
  back here by a database that is a map."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [clojure.test :refer [are deftest is testing]]
            [datahike.blob :as blob]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.toy :refer [refused]]))

;; ---------------------------------------------------------------------------
;; A database: {entity {attribute value-or-set}}, an entity being its identity

(def ^:private kinds {:tickets {:name :tickets :attributes {:ticket/title {:type :string :required? true} :ticket/labels {:type :string :many? true}
                                                            :ticket/at {:type :inst} :ticket/cost {:type :double} :ticket/learnt {:type :data}
                                                            :ticket/about {:type [:ref :var/id :ns/id] :many? true} :ticket/after {:type [:ref :ticket/id]}}
                                 :merge "(fn [b o t]\n  {:ticket/cost 1.0})"}})
(def ^:private attributes (concat things/schema (things/schema-of kinds)))
(def ^:private many? (set (for [a attributes :when (= :db.cardinality/many (:db/cardinality a))] (:db/ident a))))
(def ^:private id? (set (for [a attributes :when (:db/unique a)] (:db/ident a))))

(defn- transacted
  "Database `db` after transaction `tx`, as Datahike would have it."
  [db tx]
  (let [names (into {} (for [e tx :when (:db/id e)] [(:db/id e) (first (filter (comp id? key) e))]))
        entity (fn [x] (let [e (or (names x) x)] (vec e)))
        value (fn [a v] (if (= :db.type/ref (:db/valueType (first (filter #(= a (:db/ident %)) attributes)))) (entity v) v))
        add (fn [e a v] (if (many? a) (update e a (fnil conj #{}) (value a v)) (assoc e a (value a v))))]
    (reduce (fn [db op]
              (if (map? op)
                (let [k (if (:db/id op) (entity (:db/id op)) (vec (first (filter (comp id? key) op))))]
                  (assoc db k (reduce (fn [e [a v]] (if (many? a) (reduce #(add %1 a %2) e v) (add e a v))) (get db k {}) (dissoc op :db/id))))
                (let [[kind k a v] op]
                  (case kind
                    :db/add (update db k add a v)
                    :db/retract (update db k (fn [e] (if (many? a) (update e a disj (value a v)) (dissoc e a))))
                    :db/retractEntity (dissoc db k)))))
            db tx)))

(defn- datoms [db] (for [[k e] db, [a v] e, v (if (many? a) v [v])] {:e k :a a :v v}))

(def ^:private nothing (things/read-back nil []))
(defn- stored
  "What a database says that `graphs` were written to, one after the other: the
  database and that."
  [& graphs]
  (reduce (fn [[db said] g]
            (let [{:keys [txs blobs]} (things/made said g)
                  db (reduce transacted db (remove (comp :db/ident first) txs))
                  contents (into {} (map (juxt blob/blob-id identity)) (concat blobs (map :content (vals (:assets (:graph said))))))]
              [db (things/read-back contents (datoms db))]))
          [{} nothing] graphs))
(defn- said [& graphs] (peek (apply stored graphs)))
(defn- id [said] (things/id-of-sum (:sum said)))
(defn- plain [said] (-> said (update-in [:graph :assets] update-vals #(update % :content vec))))

(def ^:private files
  {"src/a/b.clj" "(ns a.b (:require [x.y :as z :refer [stuff]] [clojure.string :as str]))\n(defn f [] (z/stuff))\n(defn g [] (f))\n"
   "src/x/y.clj" "(ns x.y)\n;; Stuff.\n(defn stuff \"See [[stuff]].\" [] {:a #{1 2}})\n"
   "bin/run" (byte-array (range -128 128))})
(def ^:private g
  (let [g (graphs/graph files), side #(:graph (layout/rebuilt graphs/known (update-in (layout/files-of g any? {}) ["src/a/b.clj" :text] str/replace "(f)" %) g {}))]
    (-> (:graph (layout/merged (constantly graphs/known) g (side "(f 1)") (side "(f 2)") {}))
        (assoc-in [:assets "bin/run" :executable?] true)
        (update :conflicts (fn [cs] (let [id (random-uuid), [f g*] (map #(graphs/unit-id g "a.b" %) ["f" "g"])]
                                      (assoc cs id {:id id :kind :order :units [g*] :labels {:ours "a" :theirs "b"} :detail {:base f :ours nil :theirs f}}))))
        (assoc-in [:units (graphs/unit-id g "a.b" "g") :macros] #{(graphs/var-id g "x.y" "stuff")})
        (assoc :kinds kinds :entities (let [[a b] (repeatedly random-uuid)]
                                        {:tickets {a {:ticket/id a :ticket/title "Crash" :ticket/labels #{"ui" "bug"} :ticket/at #inst "2026-12-29" :ticket/cost 1.5
                                                      :ticket/learnt {:checks [{:expr "(f 1)" :due nil}] 1 :long 1.0 :double "k" #{} [] {}}}
                                                   b {:ticket/id b :ticket/title "Slow" :ticket/learnt "not read" :ticket/after {:ticket/id a}
                                                      :ticket/about #{{:var/id (graphs/var-id g "a.b" "f")} {:ns/id (graphs/ns-id g "x.y")}}}}}))
        (assoc :platforms {:clj {:name :clj} :cljs {:name :cljs :in #{"web" "site"}}})
        (assoc :decisions (let [id (random-uuid)]
                            {id {:id id :name "d" :why "Why." :about #{[:var (graphs/var-id g "a.b" "f")] [:ns (graphs/ns-id g "x.y")]} :enforced? true
                                 :where '[(uses ?unit ?v) (not [(contains? #{"x" "a"} ?v)])]}})))))
(defn- unit [nm] (graphs/unit-id g "a.b" nm))
(defn- renamed [nm] (assoc-in g [:vars (graphs/var-id g "a.b" "f") :name] nm))

(deftest what-is-written-is-what-is-read
  (is (seq (:conflicts g)) "of everything there may be")
  (let [there (said g)]
    (is (= (plain (:loaded (things/made nothing g))) (plain there)) "what is held before is what is read back")
    (is (= (dissoc (:graph (plain {:graph g})) :units) (dissoc (:graph (plain there)) :units)))
    (is (= (set (keys (:units g))) (set (keys (:units (:graph there))))))
    (is (nil? (things/made there (:graph there))) "the same is nothing to write")
    (is (= (plain nothing) (plain (said g {}))) "and nothing is left of what is gone")))

(deftest only-what-differs-is-written
  (let [there (said g), tx (fn [g2] (remove :code/key (apply concat (:txs (things/made there g2)))))]
    (is (= [[:db/add [:var/id (graphs/var-id g "a.b" "f")] :var/name "f2"]] (tx (renamed "f2"))) "a rename is one datom")
    (testing "one more in a file: the others keep their order keys"
      (let [new (random-uuid), file (get-in g [:units (unit "f") :file])
            g2 (-> g (assoc-in [:units new] {:id new :file file :kind :form :items []})
                   (update-in [:files file :units] #(vec (mapcat (fn [u] (if (= u (unit "f")) [u new] [u])) %))))]
        (is (= [new] (map :unit/id (tx g2))))
        (is (= (get-in g2 [:files file :units]) (get-in (said g g2) [:graph :files file :units])))))
    (testing "a content only when it is another"
      (is (= [] (:blobs (things/made there (assoc (renamed "f2") :assets (:assets (:graph there)))))))
      (is (= [[1]] (map vec (:blobs (things/made there (assoc-in g [:assets "x"] {:path "x" :content (byte-array [1])})))))
          "the one that is there is known by what it holds")
      (is (= [[:db/retractEntity [:asset/path "bin/run"]]] (tx (update g :assets dissoc "bin/run")))))))

(deftest what-code-adds-up-to
  (is (= (id (said (renamed "f3"))) (id (said (dissoc g :assets) (renamed "f2") {} (renamed "f3")))) "however it was made")
  (is (distinct? (id (said g)) (id (said (renamed "f2"))) (id (said (assoc-in g [:assets "bin/run" :executable?] false)))
                 (id (said (assoc-in g [:platforms :cljs :in] #{"web" "cite"}))) (id (said (update g :platforms dissoc :clj)))))
  (is (= things/no-code (id nothing) (id (said g {})))))

(deftest edges-guard-the-graph
  (let [there (said g), f (graphs/var-id g "a.b" "f"), u (unit "f")
        made (fn [g2] (things/made there g2))]
    (refused #"Dangling reference" (made (update g :vars dissoc f)))
    (refused #"Dangling reference" (made (update g :units dissoc u)))
    (refused #"Dangling reference" (made (-> g (update :vars dissoc f) (update :units dissoc u) (dissoc :decisions :conflicts)
                                             (update :files update-vals (fn [x] (update x :units (partial filterv #(not= % u))))))))
    (refused #"Dangling reference: decision d" (made (update-in g [:decisions (key (first (:decisions g))) :about] conj [:var (random-uuid)])))
    (refused #"Two vars of a namespace are named" (made (assoc-in g [:vars (graphs/var-id g "a.b" "g") :name] "f")))
    (is (some? (made {:assets {".github/a..b" {:path ".github/a..b" :content (byte-array 0)}}})))
    (doseq [dir ["../x" "/etc" "." "a//b" ""]]
      (refused #"Not a directory in a project" (made (assoc-in g [:platforms :cljs :in] #{dir}))))
    (refused #"No name of a platform: :a/b" (made (assoc-in g [:platforms :a/b] {:name :a/b})))
    (doseq [path ["../x" "/etc/x" "a/../../x" ".git/hooks/pre-commit" "a/.GIT/config" ".clodolt/x" "a//b" "C:\\x" "a\\..\\b"]]
      (refused #"Not a path in a project" (made {:assets {path {:path path :content (byte-array 0)}}})))))

(deftest told-to-another-machine
  (let [here (said g), next (said g (renamed "f2"))
        pack (things/pack nothing here)
        there (:loaded (things/unpacked nothing pack (id here)))]
    (is (= (plain here) (plain there)))
    (is (= (plain next) (plain (:loaded (things/unpacked there (things/pack here next) (id next))))) "then only what differs")
    (is (< (alength (things/pack here next)) 300 (alength pack)))
    (is (= {:sum BigInteger/ZERO :graph (:graph nothing)} (select-keys (:loaded (things/unpacked here (things/pack here nothing) things/no-code)) [:sum :graph])))
    (testing "and not trusted"
      (refused #"not what its commit says" (things/unpacked nothing pack things/no-code))
      (refused #"Not a pack" (things/unpacked nothing (.getBytes "x") (id here)))
      (let [zipped (fn [x] (let [out (java.io.ByteArrayOutputStream.)] (with-open [w (java.util.zip.GZIPOutputStream. out)] (.write w (.getBytes (pr-str x)))) (.toByteArray out)))
            u (random-uuid)]
        (refused #"of format 2" (things/unpacked nothing (zipped {:format 2}) "x"))
        (doseq [thing [{[:ns/id u] {:id (random-uuid) :name "a"}} {[:ns/id u] {:id u}} {[:db/ident :x] {}} {[:asset/path "x"] {:path "y" :content ""}}
                       {[:decision/id u] {:id u :name "x" :why "" :about #{[:file "x"]}}}
                       {[:platform/name :clj] {:name :cljs}} {[:platform/name :clj] {:name :clj :in ["a"]}} {[:platform/name :clj] {:name :clj :x 1}}]]
          (refused #"Not a pack" (things/unpacked nothing (zipped {:format 1 :put thing :drop []}) "x")))))))

(deftest a-unit-by-itself
  (is (= {:id :u :file :f :kind :def :anchor 1 :items [{:tag :list}] :var :v :ns :n :macros #{:a :b}}
         (things/unit-in :u {:unit/kind :def :unit/anchor 1 :unit/body "[{:tag :list}]" :unit/file {:file/id :f} :unit/var {:var/id :v} :unit/ns {:ns/id :n}
                             :unit/macros [{:var/id :a} {:var/id :b}]})))
  (is (= {:id :u :file :f :kind :head :anchor nil :items []} (things/unit-in :u {:unit/kind :head :unit/body "[]" :unit/file {:file/id :f}}))))

(deftest what-is-another-elsewhere
  (let [g (graphs/graph {"j/s.clj" "(ns j.s)\n\n(defn go [x] x)\n" "c/s.cljs" "(ns c.s)\n\n(defn go [x] x)\n"
                         "x.cljc" "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn f [x] (s/go x))\n"})
        [db there] (stored g)]
    (is (= (set (for [n ["j.s" "c.s"]] [:var/id (graphs/var-id g n "go")]))
           (set (filter #{[:var/id (graphs/var-id g "j.s" "go")] [:var/id (graphs/var-id g "c.s" "go")]} (get-in db [[:unit/id (graphs/unit-id g "x" "f")] :unit/uses]))))
        "both are asked for as uses")
    (is (= (:items (get-in g [:units (graphs/unit-id g "x" "f")])) (:items (get-in there [:graph :units (graphs/unit-id g "x" "f")]))) "and it is read back")
    (is (some? (things/made there (update-in g [:units (graphs/unit-id g "x" "f") :items] (partial walk/postwalk #(if (map? %) (dissoc % :targets) %)))))
        "with one of them alone it is other code")))

(deftest what-a-difference-is-about
  (let [was {1 [[:ns/id :n] [:ns/name "a"]] 2 [[:file/id :f] [:file/path "a.clj"] [:file/ns 1]] 3 [[:var/id :v] [:var/ns 1] [:var/name "f"]]
             4 [[:unit/id :u] [:unit/file 2] [:unit/var 3] [:unit/defines 3] [:unit/uses 5] [:unit/body "[1]"]] 5 [[:var/id :w] [:var/ns 6] [:var/name "g"]]
             6 [[:ns/id :m] [:ns/name "b"]] 7 [[:asset/path "x"] [:asset/content :c]] 8 [[:ticket/id :t] [:ticket/title "T"]] 9 [[:conflict/id :k]] 10 [[:code/key :all]]}
        told (fn [removed added is] (things/touched {:removed (for [[e a] removed] {:e e :a a}) :added (for [[e a] added] {:e e :a a})} was is))
        gone (partial dissoc was)]
    (are [ids removed added is] (= ids (told removed added is))
      #{:u :f :n :v} [[4 :unit/body]] [[4 :unit/body]] was           ; not :w, which it uses
      #{:v :n} [[3 :var/name]] [[3 :var/name]] was
      #{:u :f :n :v} [[4 :unit/id] [4 :unit/body] [4 :unit/file]] [] (gone 4)
      #{:n :told} [[1 :ns/name]] [[1 :ns/name]] was
      #{"x"} [[7 :asset/content]] [[7 :asset/content]] was
      #{:t} [] [[8 :ticket/title]] was
      #{} [[10 :code/sum]] [[10 :code/sum]] was
      :all [[2 :file/path]] [[2 :file/path]] was                     ; all in it is elsewhere
      #{:f :n} [[2 :file/id] [2 :file/path]] [] (gone 2)
      :all [[3 :var/id]] [[3 :unit/id]] (assoc was 3 [[:unit/id :z]]) ; its number is another's now
      :all [] [[9 :conflict/id]] was
      :all [] (repeat 5001 [4 :unit/uses]) was)))

