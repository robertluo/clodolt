(ns robertluo.clodolt.clojure.idle-test
  "Names that only comments define: a graph of old has them as vars."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.idle :as idle]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.view :as view]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.clojure.idle)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(def ^:private files
  {"a/b.clj" "(ns a.b)\n\n(defn f \"Not [[conn]], but [[f]].\" [x] x)\n\n(comment\n  (def conn 1)\n  (f conn))\n\n;; as [[conn]]\n(defn g [x] (f x))\n\n(comment\n  (def conn 2)\n  (g conn))\n"
   "a/c.clj" "(ns a.c\n  (:require [a.b :as b :refer [conn]]))\n\n(defn h [x] (b/f x))\n\n(comment (h b/conn) (h conn))\n"})

(defn- of-old
  "The graph of `files` as it was read once: what is in a comment read as in a `do`."
  [files]
  (let [g (graph/build (for [[p t] files] {:path p :text (str (str/replace t "(comment" "(do") "\n(comment)\n")}))
        the-comment (some (fn [[id v]] (when (and (= "comment" (:name v)) (:external? v)) id)) (:vars g))]
    (-> (walk/postwalk #(if (and (map? %) (= :symbol (:tag %)) (= "do" (:value %)))
                          {:tag :symbol :role :reference :target-var the-comment :spelling :core}
                          %)
                       g)
        (update :units update-vals (fn [u] (update u :items (partial filterv #(not= 1 (count (:children %))))))))))

(def ^:private old (of-old files))
(defn- var-of [g nm] (some #(when (= nm (:name %)) %) (vals (:vars g))))
(defn- texts [g] (into (sorted-map) (for [[id f] (:files g)] [(:path f) (view/render g id)])))
(defn- without-comment [text nm] (str/replace text (re-pattern (str "(?s)\\(comment\\s+\\(def conn \\d\\)\\s+\\(" nm " conn\\)\\)")) ""))

(deftest what-is-theirs
  (is (some? (var-of old "conn")) "there it is")
  (is (= #{(:id (var-of old "conn"))} (idle/names old (keys (:vars old)))))
  (is (= #{} (idle/names old [(:id (var-of old "f"))]) (idle/names (graphs/graph files) (keys (:vars (graphs/graph files)))))))

(deftest a-record's-constructors
  (let [files {"a/b.clj" "(ns a.b)\n\n(defn f [] 1)\n\n(comment\n  (defrecord S [])\n  (->S))\n\n(defrecord Q [])\n\n(comment\n  (defrecord R [])\n  [(->R) (map->R {}) (->Q)])\n"}
        old (of-old files)
        ;; as the API wrote it once
        untold (walk/postwalk #(if (map? %) (dissoc % :derived) %) old)
        of-s (for [nm ["->S" "map->S"]] (:id (var-of old nm)))
        ;; as it read what the API sent: of the first definition there
        astray (update untold :units update-vals
                       (fn [u] (walk/postwalk #(if (and (map? %) (= :definition (:role %)) (= (:id (var-of old "f")) (:target-var %))) (assoc % :derived (vec of-s)) %) u)))]
    (doseq [g [old untold astray]]
      (is (= #{"R" "->R" "map->R" "S" "->S" "map->S"} (set (map #(get-in g [:vars % :name]) (idle/names g (keys (:vars g)))))))
      (is (= (graph/canonical (graphs/graph files)) (graph/canonical (:graph (sync/reconcile g (graphs/graph files) {:again? true}))))))))

(deftest as-the-text-they-are
  (let [g (idle/as-text old (idle/names old (keys (:vars old))))]
    (is (= (texts old) (texts g)) "nothing reads otherwise")
    (is (= (graph/canonical (graphs/graph files)) (graph/canonical g)) "it is what is read of them today")))

(deftest read-again
  (let [new (graphs/graph files)]
    (is (= (graph/canonical new) (graph/canonical (:graph (sync/reconcile old new {:again? true})))))
    (is (some? (var-of (:graph (sync/reconcile old new)) "conn")) "what is not edited stays as it is stored")))

(deftest a-comment-goes
  (testing "in a view"
    (let [edited (-> files (update "a/b.clj" without-comment "f") (update "a/b.clj" without-comment "g"))
          g (:graph (sync/reconcile old (graphs/graph edited)))]
      (is (nil? (var-of g "conn")))
      (is (= (texts (graphs/graph edited)) (texts g)))
      (is (= (:id (var-of old "f")) (:id (var-of g "f")))))))
