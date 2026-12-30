(ns robertluo.clodolt.runtime.written-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.written :as written]))

(def ^:private sources
  [{:path "src/a/u.cljc" :ns "a.u"
    :units [{:id 1 :name "a.u" :kind :ns :text "(ns a.u)"} {:id 2 :name "a.u/f" :kind :def :text "(defn f\n  [x]\n  (inc x))"} {:id 3 :name "a.u/g" :kind :def :text "(def g (f nil))"}]}
   {:path "src/a/c.clj" :ns "a.c" :units [{:id 4 :name "a.c" :kind :ns :text "(ns a.c)"} {:id 5 :name "a.c/h" :kind :def :conflict? true}]}])

(defn- there [] (written/written sources))
(defn- told [a] (written/told (:places (there)) ["/real/d" "/d"] a))

(deftest as-files
  (is (= "(ns a.u)\n\n(defn f\n  [x]\n  (inc x))\n\n(def g (f nil))\n" (get-in (there) [:files "src/a/u.cljc" :text])))
  (is (= [[1 1 1] [2 3 5] [3 7 7]] (map (juxt :id :from :to) (get-in (there) [:places "src/a/u.cljc"]))))
  (testing "each is where it is said to be"
    (doseq [{:keys [path units]} sources, [{:keys [text]} {:keys [from to]}] (map vector units (get-in (there) [:places path])) :when text]
      (is (= text (str/join "\n" (subvec (str/split-lines (get-in (there) [:files path :text])) (dec from) to))))))
  (is (str/includes? (get-in (there) [:files "src/a/c.clj" :text]) "in conflict")))

(deftest what-is-thrown
  (let [at #(:at (:thrown (told {:thrown {:message "M" :type "T" :frames %}})))]
    (is (= {:value "1" :loaded ["a.u"] :again []} (told {:value "1" :loaded ["a.u"]})))
    (is (= {:message "M" :type "T" :data "{}" :at []} (:thrown (told {:thrown {:message "M" :type "T" :data "{}" :frames []}}))))
    (is (= [{:name "a.u/f" :id 2 :line 3} {:name "a.u/g" :id 3 :line 1} {:name "a.u/f" :id 2 :line 1}]
           (at [["clojure/core.clj" 5 false] ["/d/src/a/u.cljc" 5 false] ["/d/src/a/u.cljc" 3 false] ["/real/d/src/a/u.cljc" 7 true] ["src/a/u.cljc" 3 false]])))
    (is (= [] (at [["/d/src/a/u.cljc" 6 false] ["/other/src/a/u.cljc" 5 false] ["/d/src/a/u.cljc" nil true] [nil 1 true]])) "between two, elsewhere, or nowhere")
    (is (= 20 (count (at (take 50 (cycle [["/d/src/a/u.cljc" 5 false] ["/d/src/a/u.cljc" 7 false]]))))))))

(deftest what-tests-come-to
  (let [frames [["/d/src/a/u.cljc" 5 false] ["/d/src/a/c.clj" 3 false]]
        [good bad thrown failed] (:results (told {:results [{:passed? true :assertions 1 :failures []}
                                                            {:passed? false :failures [{:expected "1" :line [["/w/x.js" 1] ["/d/src/a/u.cljc" 4] ["/d/src/a/u.cljc" 7]]} {:expected "2" :line [["Native.java" 118]]}]}
                                                            {:passed? false :failures [{:thrown {:message "M" :type "T" :frames frames}}]}
                                                            {:passed? false :failed {:ns "a.u" :message "M" :type "T" :frames frames}}]}))]
    (is (= {:passed? true :assertions 1 :failures []} good))
    (is (= [{:expected "1" :line 2} {:expected "2"}] (:failures bad)) "the line in its own text, none elsewhere")
    (is (= [{:thrown {:message "M" :type "T" :at [{:name "a.u/f" :id 2 :line 3} {:name "a.c/h" :id 5 :line 1}]}}] (:failures thrown)))
    (is (= {:passed? false :failed {:name "a.u/f" :id 2 :kind :def :line 3 :message "M" :type "T"}} failed))))

(deftest tests-compiled-then-run
  (let [request (written/tests-asked ["a-b.c"] [{:name "a-b.c/t" :key "k"} {:name "a-b.c/t" :examples? true}] 5)
        plan [{:name "a-b.c/t" :needs ["a_b.c"] :js "v"} {:name "a-b.c/t" :examples? true :needs ["a_b.c"] :result {:passed? false :absent true}}]]
    (is (= {:nses [] :ours ["a-b.c"] :limit 5 :tests [{:name "a-b.c/t"} {:name "a-b.c/t" :examples? true}]} request))
    (is (= "{\"nses\": [], \"js\": [], \"ours\": [\"a-b.c\"], \"limit\": 5, \"tests\": [{\"needs\": [\"a_b.c\"], \"js\": \"v\"}]}"
           (written/tests-for-node plan [{:name "a-b.c/t"}] request)))
    (is (str/includes? (written/tests-for-node plan [{:name "a-b.c/t" :examples? true}] request)
                       "[{\"needs\": [\"a_b.c\"], \"result\": \"{:passed? false, :absent true}\", \"examples\": true}]")))
  (is (= [1] (written/tests-in-two {:plan [1]} identity)))
  (is (= {:thrown {:message "M"}} (written/tests-in-two {:thrown {:message "M"} :out ""} nil)))
  (is (re-find #"has no ClojureScript" (get-in (written/tests-in-two {:thrown {:message "Could not locate cljs/analyzer"}} nil) [:thrown :message])))
  (is (= "ended" (get-in (written/tests-in-two {} nil) [:thrown :type])))
  (is (= [{:message "M" :type "T" :at [{:name "a.u/f" :id 2 :line 3}]} {:message "N" :at []}]
         (map :ended (:results (told {:results [{:passed? false :ended {:message "M" :type "T" :frames [["/d/src/a/u.cljc" 5 false]]}}
                                                {:passed? false :ended {:message "N" :frames []}}]}))))))

(deftest what-does-not-load
  (let [boom {:message "M" :type "T" :frames [["/d/src/a/u.cljc" 5 false] ["/d/src/a/u.cljc" 7 true]]}
        r (told {:failed [(assoc boom :ns "a.u") (assoc boom :ns "a.c")] :loaded ["a.c" "a.u"]})]
    (is (= [{:name "a.u/g" :id 3 :kind :def :line 1 :message "M" :type "T"}] (:failed r)) "what was evaluated, not what it called; once")
    (is (= ["a.c"] (:loaded r)))
    (is (= [["a.u/f" 3]] (map (juxt :name :line) (:failed (told {:failed [{:ns "a.u" :message "M" :frames [["/d/src/a/u.cljc" 5 false] ["/d/src/a/u.cljc" 3 true]]}]}))))
        "where in it, though it is known by where it begins")
    (is (= [["a.u/f" 3]] (map (juxt :name :line) (:failed (told {:failed [{:ns "a.u" :message "M" :frames [["/d/src/a/u.cljc" 5 false]]}]})))))
    (is (= {:failed [{:name "a.c" :message "M"}] :loaded ["a.u"] :again []} (told {:failed [{:ns "a.c" :message "M" :frames []}] :loaded ["a.c" "a.u"]})))))

(deftest named-as-on-a-classpath
  (let [{:keys [places]} (written/written sources), by (written/under ["src"] places)
        told (fn [file] (map :name (:at (:thrown (written/told by (written/tops ["/real/d" "/d"] ["src"] ["/w"]) {:thrown {:frames [[file 5 false]]}})))))]
    (is (= {"a/u.cljc" 1 "x/b.clj" 2} (written/under ["src" "src/in"] {"src/in/a/u.cljc" 1 "x/b.clj" 2})))
    (is (= [["a.u/f"] ["a.u/f"] ["a.u/f"] ["a.u/f"] []] (map told ["/d/src/a/u.cljc" "/real/d/src/a/u.cljc" "/w/out/a/u.cljc" "a/u.cljc" "/other/a/u.cljc"])))))

(deftest late-or-ended
  (is (= {:thrown {:message "M" :type "timeout" :at []} :loaded [] :again []} (told {:ended true :thrown {:message "M" :type "timeout" :at []}}))))

(deftest compiled-then-run
  (is (= "{nses: [\"a_b.c\"], ours: [\"a-b.c\",\"d\"], js: [\"f(\\\"x\\\")\"]}" (written/for-node {:compiled ["a_b.c"] :js ["f(\"x\")"]} {:ours ["a-b.c" "d"]})))
  (is (= {:value "1" :out "o"} (written/in-two {:js [] :compiled []} nil (constantly {:value "1" :out "o"}))))
  (is (= {:failed []} (written/in-two {:js []} nil (constantly {:failed []}))))
  (is (= {:too-big {:out ":string"}} (written/in-two {:js []} nil (constantly {:out (apply str (repeat 30000 "x"))}))))
  (is (= {:out "xx"} (written/in-two {:js []} 2 (constantly {:out "xx"}))))
  (is (= {:too-big {:out ":string"}} (written/in-two {:js []} 1 (constantly {:out "xx"}))))
  (is (str/ends-with? (written/for-node {:compiled [] :js [] :pull "f(\"x\")"} {:ours []}) ", pull: \"f(\\\"x\\\")\"}"))
  (is (re-find #"has no ClojureScript" (get-in (written/in-two {:ended true :thrown {:message "x Could not locate cljs/analyzer__init.class" :type "ended" :at []}} nil nil) [:thrown :message])))
  (is (= "Other" (get-in (written/in-two {:ended true :thrown {:message "Other"}} nil nil) [:thrown :message])))
  (is (= {:refused "R" :out "" :loaded []} (written/in-two {:refused "R"} nil #(throw (ex-info "Not run" {}))))))
