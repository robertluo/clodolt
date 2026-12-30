(ns robertluo.clodolt.runtime.loader.tell-test
  "That a value is told as one form, whatever its size."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [malli.core :as m]
            [malli.generator :as mg]
            [robertluo.clodolt.runtime.loader.examples :as examples]
            [robertluo.clodolt.runtime.loader.pull :as pull]
            [robertluo.clodolt.runtime.loader.rules :as rules]
            [robertluo.clodolt.runtime.loader.tell :as tell]))

(defrecord Point [x])
(deftype Own [xs] clojure.lang.Seqable (seq [_] (seq xs)))
(defmethod print-method Own [_ ^java.io.Writer w] (.write w "#own []"))

(defn- back "`text` read: it is one form." [text]
  (let [forms (edn/read-string {:default tagged-literal} (str "[" text "\n]"))]
    (is (= 1 (count forms)) text)
    (first forms)))

(defn- mark? [x] (and (tagged-literal? x) (= 'clodolt/more (:tag x))))

(defn- filled
  "`told`, a value read back, with what its marks leave out put in from `value`: how a
  mark says where to look is what is tested."
  [told value]
  (cond (mark? told) (let [{:keys [from of starts chars]} (:form told)]
                       (when of (is (= of (count value))))
                       (when starts (is (and (= chars (count value)) (str/starts-with? value starts))))
                       (if from (drop from value) value))
        (map? told) (let [{:keys [from of]} (:clodolt/more told), entries (seq value)
                          at (fn [[k v]] (if (mark? k) (nth entries (:nth (:form k))) [k v]))]
                      (when from (is (= [of from] [(count value) (dec (count told))])))
                      (into (into {} (when from (drop from entries)))
                            (map (fn [e] (let [[k _] (at e)] [k (filled (val e) (get value k))])))
                            (dissoc told :clodolt/more)))
        (set? told) (into #{} (mapcat (fn [x] (cond (not (mark? x)) [x] (:nth (:form x)) [(nth (seq value) (:nth (:form x)))] :else (drop (:from (:form x)) value)))) told)
        (sequential? told) (let [end (last told), more? (and (mark? end) (:from (:form end)))]
                             (concat (map filled (if more? (butlast told) told) value) (when more? (filled end value))))
        :else told))

(def ^:private values
  (m/schema [:schema {:registry {::v [:or :int :keyword [:string {:max 60}] :boolean :nil
                                      [:vector {:max 12} [:ref ::v]] [:map-of {:max 9} [:or :int :keyword [:string {:max 60}] [:tuple :int :int]] [:ref ::v]]
                                      [:set {:max 9} [:or :int [:string {:max 60}] [:vector :int]]] [:sequential {:max 40} :int]]}}
             [:tuple ::v ::v ::v]]))

(deftest any-value-is-one-form
  (doseq [v (mg/sample values {:size 150 :seed 7}), limit [60 200 1000]
          :let [text (tell/bounded v limit)]]
    (is (<= (count text) limit))
    (is (= v (filled (back text) v)))
    (when (<= (count (pr-str v)) limit) (is (= v (back text)) "whole, where there is room"))))

(deftest what-is-left-out
  (are [text value limit] (= text (tell/bounded value limit))
    "(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 #clodolt/more {:from 22})" (iterate inc 0) 82
    "#a.b [1 2 3]" (tagged-literal 'a.b [1 2 3]) 999
    "#own []" (Own. (range)) 100
    "{:a 1}" (sorted-map :a 1) 10
    "[]" [] 5)
  (testing "each branch has as many items, and the upper levels come first"
    (is (= [9 9] (map #(count (butlast (:vars %))) (:o (back (tell/bounded {:o (repeat 2 {:n "a" :vars (range 100 200)})} 180))))))
    (is (= {:of 50} (:form (first (:xs (first (back (tell/bounded (repeat 8 {:xs (repeat 8 (vec (range 1000 1050)))}) 2500)))))))))
  (testing "all keys of a map before many items of a list"
    (is (= 30 (count (keys (back (tell/bounded (zipmap (range 30) (repeat (range 100))) 1200)))))))
  (testing "a record is one, also cut"
    (is (str/starts-with? (tell/bounded (->Point (range 100)) 120) "#robertluo.clodolt.runtime.loader.tell_test.Point{:x (0 1 2")))
  (is (= [[true true] [true true]] (map (juxt #(> (count %) 19900) #(<= (count %) 20000)) [(tell/printed (range)) (tell/printed (apply str (repeat 90000 "\n")))])) "all the room is used")
  (is (back (tell/bounded (nth (iterate vector 1) 3000) 20000)) "however deep")
  (is (back (tell/bounded (nth (iterate (fn [x] {x x}) 1) 12) 500)) "keys that are big"))

(deftest whole-or-its-shape
  (doseq [v (mg/sample values {:size 150 :seed 8})]
    (is (= v (back (:value (tell/answered v 100000)))))
    (doseq [limit [40 2000]] (is (<= (count (pr-str (tell/shape v limit))) (max 60 limit)))))
  (testing "never a part: it is whole or there is none"
    (is (= [[:value] [:too-big]] (map #(keys (tell/answered (apply str (repeat % "x")) nil)) [(- tell/answer-chars 2) (dec tell/answer-chars)])))
    (is (= [{:out "x"} {:value "1" :too-big {:out ":string"}} {:too-big {:value ":int" :out ":string"}}]
           (let [much (apply str (repeat (inc tell/answer-chars) "x"))]
             [(tell/with-out {} "x" nil) (tell/with-out {:value "1" :out much} much nil) (tell/with-out {:too-big {:value ":int"}} much nil)]))))
  (are [shape value] (= {:too-big {:value shape}} (tell/answered value nil))
    "[:sequential :int]" (range)
    "[:sequential :int]" (iterate inc 0)
    ":string" (apply str (repeat 90000 "\n"))
    "[:map-of 9000 :int [:vector 1 :string]]" (zipmap (range 9000) (repeat ["a"]))
    "{:x [:sequential :int]}" (->Point (iterate inc 0))
    "[:vector 1 [:vector 1 [:vector 1 [:vector 1 [:vector 1 [:vector 1 [:vector 1]]]]]]]" (nth (iterate vector 1) 3000))
  (is (= [:vector 3 [:or {:a [:or :int :string]} :nil]] (tell/shape [{:a 1} nil {:a "x"}] 100)) "of one kind, together"))

(deftest a-pattern-takes-of-much
  (let [v {:xs (range 100000)}
        took (future (map #(:value (pull/pulled % {} nil v)) '[{:xs [(?_ :skip 5) (?x* :take 3) ?_*]} {:xs [(?_ :skip 99998) ?more*]}]))]
    (is (= ["{x (5 6 7)}" "{more (99998 99999)}"] (deref took 20000 :late)))))

(deftest examples-hold
  (doseq [v [#'tell/bounded #'tell/cut #'tell/shape #'tell/answered #'tell/with-out #'pull/pulled #'rules/pulling #'rules/one-pattern]]
    (is (= [] (:failures (examples/result @v (fn [t] {:type "" :message (ex-message t)}) (:examples (meta v))))))))
