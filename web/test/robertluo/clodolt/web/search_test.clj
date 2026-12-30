(ns robertluo.clodolt.web.search-test
  "What the search box finds."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.files :as files]
            [robertluo.clodolt.web.search :as search]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.search)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest what-is-found
  (let [ix (code/index {:namespaces [{:ns/id 1 :ns/name "a.merge"} {:ns/id 2 :ns/name "a.web-test"} {:ns/id 3 :ns/name "merge.lib" :ns/external? true}]
                        :vars [{:var/id 4 :var/ns 1 :var/name "merge3"} {:var/id 5 :var/ns 3 :var/name "merge-all" :var/external? true}]
                        :files [{:file/path "src/a/merge.clj" :file/dialect :clj :file/ns 1} {:file/path "test/a/web_test.clj" :file/dialect :clj :file/ns 2}
                                {:file/path "merge/deps.edn" :file/dialect :edn}]})
        all (files/listed ix [{:asset/path "docs/Merging.png"}] {:pages [{:page/id 7 :page/path "docs/merge.md"}]})
        found (fn [q] (map (juxt :label :hint) (search/found ix all q)))]
    (is (= [["a.merge" "namespace"] ["docs/merge.md" "file"] ["docs/Merging.png" "file"] ["merge3" "a.merge"] ["merge/deps.edn" "file"]] (found " Merg "))
        "by its own name before by where it is; a library's is not")
    (testing "a file of code is found by its path, and is its namespace"
      (is (= [{:label "test/a/web_test.clj" :hint "file" :route {:page :ns :ns "a.web-test"}}] (search/found ix all "web_t"))))
    (is (= {:page :entity :kind "pages" :id "7"} (:route (first (search/found ix all "merge.md")))))
    (is (= [[] []] [(vec (found "m")) (found "nothing")]))
    (is (= 12 (count (search/found ix (for [i (range 40)] {:path (str "x" i ".txt") :route {}}) ".txt"))) "no more than are looked at")))
