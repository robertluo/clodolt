(ns robertluo.clodolt.clojure.stale-test
  "Uses that a rebase left written for what is no more, from graphs alone."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.clojure.affected :as affected]
            [robertluo.clodolt.clojure.graphs :as graphs]
            [robertluo.clodolt.clojure.sync :as sync]))

(def ^:private util "src/a/util.clj")
(def ^:private files
  {util (str "(ns a.util)\n\n(defn helper [x] x)\n"
             "\n(defn other [x] x)\n")
   "src/a/core.clj" (str "(ns a.core\n  (:require [a.util :as u]))\n"
                         "\n(defn run [x] (u/helper x))\n")})
(defn- with [g files] (:graph (sync/reconcile g (graphs/graph files))))
(defn- twice [files] (update files "src/a/core.clj" str "\n(defn twice [x] (u/helper (u/helper x)))\n"))
(def ^:private changed (assoc files util (str "(ns a.util)\n\n(defn helper [x y] x)\n"
                                                     "\n(defn other [x] x)\n")))

(deftest since-a-rebase
  (let [before (graphs/graph files), after (with before changed)
        was (with before (twice files)), now (with was (twice changed))
        asked (atom [])
        version (fn [nm g under] {:had (fn [ids] (swap! asked conj [nm :had (count ids)]) (select-keys (:units g) ids))
                                  :on (fn [ids] (swap! asked conj [nm :on]) (select-keys (:units under) ids))})
        stale (fn [& versions] (reset! asked []) (mapv (juxt :name :side #(mapv (juxt :name :how) (:uses %))) (affected/stale-since after now versions)))]
    (testing "written for what it sat on first"
      (is (= [["a.core/twice" :theirs [["a.util/helper" #{:arguments}]]]] (stale (version 1 was before) (version 2 now after))))
      (is (= [[1 :had 1] [1 :on]] @asked) "nothing of what it did by now, and of what is under it once"))
    (testing "a version that had none of it is asked no more"
      (is (= [["a.core/twice" :theirs [["a.util/helper" #{:arguments}]]]] (stale (version 0 before before) (version 1 was before) (version 2 now after))))
      (is (= [[0 :had 1] [1 :had 1] [1 :on]] @asked)))
    (testing "what is settled is looked for no further"
      (stale (version 0 was before) (version 1 was before) (version 2 now after))
      (is (= [[0 :had 1] [0 :on]] @asked)))
    (testing "with one version there was no rebase"
      (is (= [] (stale (version 1 now after))))
      (is (= [] @asked)))))
