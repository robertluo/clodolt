(ns robertluo.clodolt.web.files-test
  "The tree of a change's files."
  (:require [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.files :as files]
            [robertluo.clodolt.web.state :as state]))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.files)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest what-is-listed
  (let [ix (code/index {:namespaces [{:ns/id 1 :ns/name "a.core"} {:ns/id 2 :ns/name "b"} {:ns/id 3 :ns/name "clojure.core" :ns/external? true}]
                        :files [{:file/path "src/a/core.clj" :file/dialect :clj :file/ns 1} {:file/path "deps.edn" :file/dialect :edn}]})]
    (is (= [["deps.edn" {:page :file :path "deps.edn"}] ["src/a/core.clj" {:page :ns :ns "a.core"}] ["b" {:page :ns :ns "b"}] ["x.png" {:page :asset :path "x.png"}]]
           (map (juxt :path :route) (files/listed ix [{:asset/path "x.png"}] nil))))))

(deftest files-that-are-entities
  (let [on (fn [kinds] (-> (assoc state/initial :route {:page :ns :project "t" :rev "main" :ns "a"})
                           (state/arrived [:schema] {:schema [:map [:projects [:map [:t [:map [:changes :any]]]]]]})
                           (state/arrived [:change "t" "main"] {'b {:change/id "c1"}})
                           (state/arrived [:kinds "t" "c1"] {'ks kinds})))
        s (on [{:kind/name :pages :kind/format {:markdown ["*.md"]} :kind/attributes {:page/path {:type :string}}}])
        k [:pages "t" "c1" [:pages]]]
    (testing "are asked for whatever the page, where there are such"
      (is (= k (state/pages-key s)))
      (is (contains? (state/to-fetch s) k))
      (is (nil? (state/pages-key (on [{:kind/name :tickets :kind/attributes {:ticket/title {:type :string}}}]))))
      (is (= [:sub {:projects {:t {:pages {{:change/id "c1"} '?pages}}}}] (state/request k))))
    (is (= {:pages [{:page/id 1 :page/path "a.md"}]} (get-in (state/arrived s k {'pages [{:page/id 1 :page/path "a.md"}]}) [:data k])))))
