(ns robertluo.clodolt.idle-test
  "Names that only comments define: a graph of old has them as vars."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.walk :as walk]
            [robertluo.clodolt.clojure.text :as text]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.clojure.view :as view]))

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

(deftest constructors-as-entities
  (let [g (graphs/graph {"a/b.clj" "(ns a.b)\n\n(defn f [] 1)\n\n(do (defrecord R []))\n"})
        derives (fn [g] (into {} (for [u (vals (:units g)), n (mapcat #(tree-seq :children :children %) (:items u)) :when (:derived n)]
                                   [(get-in g [:vars (:target-var n) :name]) (set (map #(get-in g [:vars % :name]) (:derived n)))])))]
    (is (= {"R" #{"->R" "map->R"}} (derives g) (derives (unshape/graph (shape/entities "k" g)))) "stay the record's")))

(deftest a-comment-goes
  (testing "by a write, or with the definition it stands with"
    (let [unit (fn [nm] (:unit (var-of old nm)))
          g (edits/edited :definitions old {} {:definition/code "(defn f [x] x)"} (unit "f"))]
      (is (nil? (var-of g "conn")))
      (is (str/includes? (get (texts g) "a/b.clj") ";; as [[conn]]\n(defn g"))
      (is (str/includes? (get (texts g) "a/b.clj") "(g conn)"))
      (is (nil? (var-of (edits/edited :definitions old {} nil (unit "g")) "conn")))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"still used: a.b/f" (edits/edited :definitions old {} nil (unit "f")))))))

(deftest written
  (let [g (graphs/graph {"a/b.clj" "(ns a.b)\n\n(defn f [x] x)\n\n(def state 1)\n"})
        id (:unit (var-of g "f"))
        wrote (fn [g v] (edits/edited :definitions g {} v id))
        in-comment (fn [nm] {:definition/after [{:node/kind :list :node/items [{:node/kind :ref :ref/name "clojure.core/comment"}
                                                                             {:node/kind :list :node/items [{:node/kind :symbol :symbol/name "def"} {:node/kind :name :name/new nm} {:node/kind :number :literal/text "2"}]}]}]})]
    (doseq [nm ["conn" "state"]
            :let [text (str "(defn f [x] x)\n(comment (def " nm " 2) (f " nm "))")
                  g2 (wrote g {:definition/code text}), g3 (wrote g (in-comment nm))]]
      (testing nm
        (is (= (nil? (var-of g nm)) (nil? (var-of g2 nm)) (nil? (var-of g3 nm))) "makes no name")
        (is (= (graph/canonical (graphs/graph (texts g2))) (graph/canonical g2)) "as it is read of a file")
        (is (= (graph/canonical (graphs/graph (texts g3))) (graph/canonical g3)))
        (is (not (str/includes? (text/unit-text g2 (get-in g2 [:units id])) "#clj")))
        (is (= g2 (wrote g2 {:definition/code (text/unit-text g2 (get-in g2 [:units id]))})) "and reads back")))
    (testing "of old, it reads and is written as before"
      (doseq [nm ["f" "g"] :let [id (:unit (var-of old nm)), text (text/unit-text old (get-in old [:units id]))]]
        (is (not (str/includes? text "#clj")))
        (is (= (:units old) (:units (edits/edited :definitions old {} {:definition/code text} id))))))))
