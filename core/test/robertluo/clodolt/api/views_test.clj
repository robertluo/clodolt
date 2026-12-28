(ns robertluo.clodolt.api.views-test
  (:require [clojure.test :refer [deftest is]]
            [robertluo.clodolt.api.views :as views]))

(deftest a-view-of-what-is-gone-is-refused
  (let [s {:heads {"main" "c1" "b" "c2"} :commits {"c1" {:commit "c1" :change "k"} "c2" {:commit "c2" :change "k"}}}]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is gone" (views/synced {} s {:change "l"})))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"divergent" (views/synced {} s {:change "k"})))))

(deftest what-is-no-longer-used-is-no-edit
  (let [space (fn [id name external?] {:ns/id id :ns/name name :ns/external? external?})
        named (fn [id ns name external?] {:var/id id :var/ns ns :var/name name :var/external? external?})
        lib {:namespaces [(space 1 "lib" true)] :vars [(named 2 1 "f" true)]}
        removed (fn [before after] (:removed (views/delta before after)))]
    (is (= {} (removed lib {})) "a library's names")
    (is (= {} (removed lib {:namespaces [(space 1 "lib" true)]})))
    (is (= {:namespaces [1] :vars [2]} (removed {:namespaces [(space 1 "a" false)] :vars [(named 2 1 "f" false)]} {})) "the project's own are removed")
    (is (= {:vars [2]} (removed {:namespaces [(space 1 "a" false)] :vars [(named 2 1 "f" false)]} {:namespaces [(space 1 "a" false)]})))
    (is (= {:namespaces [1] :vars [2]} (removed lib {:namespaces [(space 3 "lib" false)]})) "another is there by that name")
    (is (= {:vars [2]} (removed lib {:namespaces [(space 1 "lib" true)] :vars [(named 3 1 "f" false)]})))
    (is (= {:namespaces [1] :vars [2]} (removed {:namespaces [(space 1 "a" false)] :vars [(named 2 1 "f" true)]} {})) "nor does one stay without its namespace")))
