(ns robertluo.clodolt.clojure.check-test
  "What is no graph is refused, and why."
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.clojure.check :as check]
            [robertluo.clodolt.clojure.graphs :as graphs]))

(deftest what-is-no-graph
  (let [g (graphs/graph {"a/u.clj" "(ns a.u)\n\n(defn f [x] x)\n\n(defn h [x] x)\n"
                         "a/c.clj" "(ns a.c\n  (:require [a.u :as u]))\n\n(defn g [x] (u/f x))\n"})
        f (graphs/var-id g "a.u" "f"), h (graphs/var-id g "a.u" "h")
        ns-id (fn [nm] (some #(when (= nm (:name %)) (:id %)) (vals (:namespaces g))))
        why (fn [g base] (try (check/check g base) (catch clojure.lang.ExceptionInfo e [(:type (ex-data e)) (re-find #"^.*?(?= [0-9a-f]{8}-|$)" (ex-message e))])))
        id (random-uuid)]
    (is (nil? (why g nil)))
    (is (nil? (why g g)))
    (is (= [:invalid-mutation "Dangling reference: unit"] (why (update g :vars dissoc f) g)))
    (is (= [:invalid-mutation "Two vars of a namespace are named"]
           (update (why (assoc-in g [:vars h :name] "f") g) 1 #(re-find #"^.* named" %))))
    (is (= [:invalid-mutation "Two files are named \"a/u.clj\""] (why (update g :files update-vals #(assoc % :path "a/u.clj")) g)))
    (is (= [:invalid-mutation "Dangling reference: the :require of a.c refers to namespace"]
           (why (assoc-in g [:requires (ns-id "a.c") 0 :edge :target] id) g)))
    (is (= [:invalid-mutation "Dangling reference: conflict"] (why (assoc g :conflicts {id {:id id :kind :rename :var id}}) g)))))
