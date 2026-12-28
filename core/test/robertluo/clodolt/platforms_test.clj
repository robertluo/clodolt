(ns robertluo.clodolt.platforms-test
  "Which platforms a project is for: kept with the code, merged, printed and read
  back."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.toy :refer [refused]]))

(def ^:private s0 (graphs/start {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"}))
(def ^:private g0 (graphs/at s0 "main"))
(defn- does [s & effects] (first (graphs/does s effects)))
(defn- at [s rev] (mapv #(dissoc % :change/id) (graphs/entities s rev :platforms)))
(defn- declare-it [n & [in]] (fn [c] [:platforms nil (cond-> {:change/id c :platform/name n} in (assoc :platform/in in))]))
(defn- redeclare [n in] (fn [c] [:platforms {:change/id c :platform/name n} {:platform/in in}]))
(defn- take-out [n] (fn [c] [:platforms {:change/id c :platform/name n} nil]))

(deftest kept-with-the-code
  (let [[s c] (graphs/change s0 ["main"] (declare-it :cljs ["web/" "site"]) (declare-it :clj))
        now (fn [& edits] (at (apply does s (map #(% c) edits)) c))]
    (is (= [] (at s0 "main")) "none is declared until one is")
    (is (= [{:platform/name :clj} {:platform/name :cljs :platform/in ["site" "web"]}] (at s c)))
    (is (= [{:platform/name :clj} {:platform/name :cljs}] (now (redeclare :cljs nil)) (now (redeclare :cljs []))))
    (is (= [{:platform/name :clj :platform/in ["src"]}] (now (redeclare :clj ["src"]) (take-out :cljs))))
    (is (= g0 (graphs/at (does s ((take-out :clj) c) ((take-out :cljs) c)) c)) "deleted, there is no trace of them")
    (refused #"is declared" (now (declare-it :clj)))
    (refused #"not declared" (now (redeclare :bb ["x"])))
    (refused #"not declared" (now (take-out :bb)))
    (is (= [{:platform/name :clj} {:platform/name :cljs :platform/in ["site" "web"]} {:platform/name :cljr}] (now (declare-it :cljr))) "one not known here, last")
    (is (= [:cljr :jolt] (platforms/ignored (graphs/at (does s ((declare-it :jolt) c) ((declare-it :cljr) c)) c))))
    (refused #"name" (now (declare-it :a/b)))
    (refused #"write :platforms" (does s [:files nil {:change/id c :file/path platforms/path}]))))

(deftest what-a-change-did
  (let [[_ after] (let [[s c] (graphs/change s0 ["main"] (declare-it :cljs ["web"]))] [s (graphs/at s c)])
        wider (edits/edited :platforms after {:platform/name :cljs} {:platform/in nil} :cljs)
        how (fn [a b] (map (juxt :in :name :file :how) (:changed (affected/affected a b))))
        row (fn [how] [[{:platform/name :cljs} ":cljs" platforms/path how]])]
    (is (= [(row #{:added}) (row #{:body}) (row #{:removed}) []] [(how g0 after) (how after wider) (how after g0) (how after after)]))
    (let [[s c] (graphs/change s0 ["main"] (declare-it :cljr))]
      (is (= [[[{:platform/name :cljr} ":cljr" platforms/path #{:added}]]] [(how g0 (graphs/at s c))])))
    (is (= [[platforms/path :added nil (platforms/text after)]]
           (map (juxt :file/path :diff/status :text/old :text/new) (reads/text-diffs g0 after))))
    (is (= [] (reads/text-diffs after after)))
    (is (= [[platforms/path :changed (platforms/text after) (platforms/text wider)]]
           (map (juxt :file/path :diff/status :text/old :text/new) (reads/text-diffs after wider))))))

(deftest merged
  (let [[s base] (graphs/change s0 ["main"] (declare-it :clj) (declare-it :cljs ["web"]))
        both (fn [a b] (let [[s a] (graphs/change s [base] a), [s b] (graphs/change s [base] b), [s m] (graphs/change s [a b])]
                         (is (= [] (graphs/entities s m :conflicts)))
                         (at s m)))]
    (is (= [{:platform/name :clj} {:platform/name :cljs :platform/in ["site" "web"]} {:platform/name :bb}]
           (both (declare-it :bb) (redeclare :cljs ["web" "site"]))))
    (is (= [{:platform/name :cljs :platform/in ["web"]} {:platform/name :bb :platform/in ["x"]}] (both (take-out :clj) (declare-it :bb ["x"])))
        "deleted on one side alone")
    (is (= [{:platform/name :clj} {:platform/name :cljs :platform/in ["web"]} {:platform/name :cljr} {:platform/name :jolt}] (both (declare-it :jolt) (declare-it :cljr))))))

(deftest in-a-directory
  (let [[s c] (graphs/change s0 ["main"] (declare-it :cljs ["web" "a \"b\""]) (declare-it :bb))
        d (graphs/shown graphs/empty-directory s c)
        written (fn [text] (assoc-in d [:files platforms/path :text] text))
        synced (fn [d] (at (does s (first (graphs/typed d))) c))]
    (is (= {:bb {:name :bb} :cljs {:name :cljs :in #{"web" "a \"b\""}}} (platforms/read-back (get-in d [:files platforms/path :text]))))
    (is (= "{:clj {}\n :cljs {:in [\"a\" \"b\" \"c\" \"d\" \"e\" \"f\"]}}"
           (str/join "\n" (remove #(str/starts-with? % ";;") (str/split-lines (platforms/text {:platforms {:cljs {:name :cljs :in #{"f" "b" "d" "a" "e" "c"}} :clj {:name :clj}}})))))
        "in one order")
    (is (= [] (graphs/typed d)) "a view is what it shows")
    (is (= [] (graphs/typed (written "{:bb {}, :cljs {:in [\"a \\\"b\\\"\" \"web\"]}}"))) "however it is laid out")
    (is (= [{:platform/name :clj} {:platform/name :bb :platform/in ["scripts"]}] (synced (written "{:clj {} :bb {:in [\"scripts\"]}}"))))
    (is (= [{:platform/name :cljs} {:platform/name :cljr :platform/in ["net"]}] (synced (written "{:cljr {:in [\"net\"]} :cljs {}}"))) "one not known here is kept")
    (is (= [] (synced (update d :files dissoc platforms/path)) (synced (written "{}"))) "no file, none declared")
    (doseq [[bad says] {"[" #"does not read", "[:clj]" #"is a map", "{:a/b {}}" #"No name of a platform: :a/b", "{:J {}}" #"No name", "{jolt {}}" #"No name", "{:clj {:on 1}}" #":clj is"
                        "{:clj {:in \"web\"}}" #":clj is", "{:clj {:in [web]}}" #":clj is", "{:clj nil}" #":clj is"}]
      (refused says (synced (written bad))))
    (testing "read into another project, and again"
      (let [g (graphs/at s c)]
        (is (= (:platforms g) (:platforms (:graph (layout/read-in graphs/known (:files d) {})))
               (:platforms (layout/reread (constantly graphs/known) g))))))
    (testing "laid out over a file that says the same"
      (let [g (graphs/at s c), same "{:bb {} :cljs {:in [\"web\" \"a \\\"b\\\"\"]}}"]
        (is (contains? (layout/paths-of g) platforms/path))
        (is (not (contains? (layout/paths-of g0) platforms/path)))
        (is (= same (get-in (graphs/shown (assoc-in d [:files platforms/path :text] same) s c) [:files platforms/path :text])))))))

(deftest there-are-those-the-api-says
  (is (every? #(schema/writes % :platforms) [:member :admin])))
