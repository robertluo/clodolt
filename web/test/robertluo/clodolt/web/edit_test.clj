(ns robertluo.clodolt.web.edit-test
  "Structural editing, the change graph and diffs, pure: every command on
  this repo's definitions answers a unit the API's write schema takes;
  the editor's drafts become one write per unit."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.diff :as diff]
            [robertluo.clodolt.web.edit :as edit]
            [robertluo.clodolt.web.editor :as editor]
            [robertluo.clodolt.web.graph :as wgraph]
            [robertluo.clodolt.web.layout :as layout]))

(defn- root
  "This repository, found from this file: not looked for as this loads."
  []
  (nth (iterate #(.getParentFile ^java.io.File %) (io/file (io/resource "robertluo/clodolt/web/edit_test.clj"))) 6))

(def ^:private es
  (delay (shape/entities "kchange"
                         (graph/build (for [f (file-seq (io/file (root) "core/src/robertluo/clodolt"))
                                            :when (re-matches #".*\.clj$" (.getName f))]
                                        {:path (str f) :text (slurp f)})))))

(def ^:private node-schema (schema/schema ::schema/node))

(defn- invalid-parts
  "The parts of definition `u` that are no node the API takes."
  [u]
  (for [p (code/unit-parts :definitions u)
        :let [n (get-in u p)]
        :when (not (m/validate node-schema n))]
    [p (me/humanize (m/explain node-schema n))]))

(def ^:private commands
  {:delete edit/delete
   :wrap-list #(edit/wrap %1 %2 :list)
   :wrap-map #(edit/wrap %1 %2 :map)
   :raise edit/raise
   :splice edit/splice
   :slurp edit/slurp-forward
   :barf edit/barf-forward
   :transpose edit/transpose
   :discard edit/toggle-discard
   :insert-after #(edit/insert %1 %2 {:node/kind :keyword :keyword/name "x"} false)
   :insert-before #(edit/insert %1 %2 {:node/kind :nil} true)
   :replace #(edit/replace-node %1 %2 {:node/kind :symbol :symbol/name "y"})})

(defn- in-file-order
  "Definitions `ds` as their files lay them out: by path, then place."
  [{:keys [definitions files]}]
  (let [place (into {} (for [f files, [i id] (map-indexed vector (:file/order f))]
                         [id [(:file/path f) i]]))]
    (sort-by #(place (:definition/id %)) definitions)))

(deftest every-command-answers-what-the-api-takes
  (let [ix (code/index @es)
        ;; the same sample every run: the first 120 as the files lay them out
        defs (take 120 (in-file-order @es))
        ran (volatile! 0)]
    (doseq [u defs
            :let [e (layout/layout (:definition/form u) {:ix ix :path [:definition/form]})
                  paths (take-nth 7 (layout/paths e))]
            path paths
            [nm f] commands
            :let [r (f u path)]
            :when r
            :let [[u2 p2] r]]
      (vswap! ran inc)
      (is (empty? (invalid-parts u2)) (pr-str [nm path]))
      (is (some? (get-in u2 p2)) (pr-str [nm path "the selection is a node"])))
    (is (< 1000 @ran))))

(deftest moving-around
  (let [u {:definition/before [{:node/kind :comment :comment/text ";; c"}]
           :definition/form {:node/kind :list :node/items [{:node/kind :symbol :symbol/name "def"}
                                                            {:node/kind :name :name/new "x"}
                                                            {:node/kind :quote :node/form {:node/kind :symbol :symbol/name "y"}}]}}
        form [:definition/form]]
    (is (= [:definition/form :node/items 0] (edit/first-child u form)))
    (is (= [:definition/form :node/items 1] (edit/next-node u [:definition/form :node/items 0])))
    (is (nil? (edit/next-node u [:definition/form :node/items 2])))
    (is (= [:definition/before 0] (edit/prev-node u form)) "before the form, what is before it")
    (is (= form (edit/parent [:definition/form :node/items 2])))
    (is (= [:definition/form :node/items 2] (edit/parent [:definition/form :node/items 2 :node/form])))
    (is (nil? (edit/parent form)))
    (testing "a quoted form goes with its quote"
      (let [[u2 p] (edit/delete u [:definition/form :node/items 2 :node/form])]
        (is (= 2 (count (get-in u2 [:definition/form :node/items]))))
        (is (= [:definition/form :node/items 1] p))))
    (testing "after a unit's form is the first form after it"
      (let [[u2 p] (edit/insert u form {:node/kind :nil} false)]
        (is (= [:definition/after 0] p))
        (is (= {:node/kind :nil} (get-in u2 p)))))))

(deftest tokens
  (let [{:keys [namespaces] :as e} @es
        ix (code/index e)
        api (some #(when (= "robertluo.clodolt.api" (:ns/name %)) %) namespaces)
        kinds #(mapv (comp :node/kind :node) (edit/read-token ix api %))]
    (is (= [:string] (kinds "\"hi")))
    (is (= "\"hi\"" (:literal/text (:node (first (edit/read-token ix api "\"hi"))))))
    (is (= [:number] (kinds "42")))
    (is (= [:keyword] (kinds "::schema/node")))
    (is (= (get-in ix [:ns-by-name "robertluo.clodolt.api.schema" :ns/id])
           (:keyword/ns-ref (:node (first (edit/read-token ix api "::schema/node"))))))
    (is (= [:boolean] (kinds "true")))
    (testing "a symbol may be a var or a local"
      (is (= [:ref :symbol] (kinds "pull")) "a var of this namespace")
      (is (= [:ref :symbol] (kinds "schema/root")) "through an alias")
      (is (= :ref (first (kinds "map"))) "clojure.core's")
      (is (= [:symbol] (kinds "if")) "a special form is no var")
      (is (= [] (kinds "(x"))))
    (testing "completions"
      (is (some #(= "pull" (:label %)) (edit/completions ix api "pul" 8))))))

(deftest drafts-become-one-write
  (let [ix-data {:namespaces [{:ns/id 1 :ns/name "a" :ns/file "a.clj" :ns/requires []}]
                 :vars [{:var/id 2 :var/ns 1 :var/name "f" :var/definition 3}]
                 :files [{:file/path "a.clj" :file/ns 1 :file/order [1 3]}]
                 :definitions [{:definition/id 3 :definition/file "a.clj"
                                :definition/form {:node/kind :list
                                                  :node/items [{:node/kind :symbol :symbol/name "defn"}
                                                               {:node/kind :name :name/var 2}
                                                               {:node/kind :vector :node/items []}
                                                               {:node/kind :number :literal/text "1"}]}}]}
        k [:definitions 3]
        [s fx] (editor/start {} "p" "c" "a.clj")
        _ (is (= [[:live/connect "p" "c"]] fx))
        [s] (editor/live-data s ix-data)
        [s] (editor/select s k [:definition/form :node/items 3])
        [s fx] (editor/key-down s {:key "("})
        _ (is (= [[:later editor/idle-ms [:edit/idle 1]]] fx))
        [s] (editor/key-down s {:key "ArrowRight"})
        _ (is (= [:definition/form :node/items 3 :node/items 0] (get-in s [:editor :sel :path])))
        [s] (editor/key-down s {:key "a"})
        [s] (editor/input-text s "inc")
        [s] (editor/input-choose s)]
    (is (= "(defn f [] (1 inc))"
           (code/flat-text (get-in s [:editor :ix]) nil (:definition/form (editor/unit (:editor s) k)))))
    (testing "leaving the unit writes its draft, its form only"
      (let [[s fx] (editor/deselect s)]
        (is (= [[:live/change k {:definition/form (:definition/form (editor/unit (:editor s) k))}]] fx))
        (is (= :saving (get-in s [:editor :drafts k :status])))
        (testing "taken: the draft goes"
          (is (nil? (get-in (first (editor/saved s k)) [:editor :drafts k]))))
        (testing "refused: it stays, with why"
          (let [[s] (editor/refused s k {:type :invalid-mutation :message "No"})]
            (is (= :refused (get-in s [:editor :drafts k :status])))
            (is (some? (editor/unit (:editor s) k)))))))
    (testing "undo"
      (let [[s] (editor/key-down s {:key "u"})]
        (is (= "(defn f [] (1))" (code/flat-text (get-in s [:editor :ix]) nil (:definition/form (editor/unit (:editor s) k)))))))
    (testing "a pause writes it too, unless something was done since"
      (is (= :live/change (ffirst (second (editor/idle s 2)))))
      (is (empty? (second (editor/idle s 1)))))
    (testing "renaming the var a name names"
      (let [[s] (editor/select s k [:definition/form :node/items 1])
            [s] (editor/key-down s {:key "R"})
            [s] (editor/input-text s "g")
            [_ fx] (editor/input-choose s)]
        (is (= [[:live/rename 2 "g"]] fx))))
    (testing "deleting a definition asks twice"
      (let [[s fx] (editor/key-down s {:key "D"})]
        (is (empty? fx))
        (is (= [[:live/delete k]] (second (editor/key-down s {:key "D"}))))))))

(def ^:private rows-of (comp wgraph/rows wgraph/versions))

(deftest the-change-graph
  (testing "a line of changes, one lane"
    (let [rows (rows-of [{:change/id "c" :change/parents ["b"]} {:change/id "b" :change/parents ["a"]} {:change/id "a" :change/parents []}])]
      (is (= [0 0 0] (map :lane rows)))
      (is (every? #(= 1 (:lanes %)) rows))))
  (testing "two heads on one parent, then a merge"
    (let [rows (rows-of [{:change/id "m" :change/parents ["x" "y"]}
                             {:change/id "x" :change/parents ["a"]}
                             {:change/id "y" :change/parents ["a"]}
                             {:change/id "a" :change/parents []}])]
      (is (= [0 0 1 0] (map :lane rows)))
      (is (= 2 (:lanes (first rows))))
      (is (some #{[[0 0.5] [1 1]]} (:lines (first rows))) "the merge reaches its second parent")
      (is (some #{[[1 0.5] [0 1]]} (:lines (nth rows 2))) "the second line joins the first, to their parent")))
  (testing "when there are more, the lines go on below"
    (let [cs (wgraph/versions [{:change/id "b" :change/parents ["a"]}])]
      (is (= [[] [[[0 0.5] [0 1]]]] (map (comp :lines first) [(wgraph/rows cs) (wgraph/rows cs true)])))))
  (testing "a change of two versions is two, and what is on it is on its own"
    (let [rows (rows-of [{:change/id "c" :change/commit "3" :change/parents ["x"] :change/parent-commits ["1"]}
                         {:change/id "x" :change/commit "2" :change/parents ["a"]}
                         {:change/id "x" :change/commit "1" :change/parents ["a"]}
                         {:change/id "a" :change/commit "0" :change/parents []}])]
      (is (= [["c" 0] ["2" 1] ["1" 0] ["a" 0]] (map (juxt :change :lane) rows)))))
  (doseq [[args expected] (:examples (meta #'wgraph/versions))] (is (= expected (apply wgraph/versions args)))))

(deftest unknown-kinds-show-as-such
  (is (= "(f #<hologram>)"
         (layout/text (layout/layout {:node/kind :list :node/items [{:node/kind :symbol :symbol/name "f"} {:node/kind :hologram}]} {})))))

(deftest diffs-of-text
  (is (= [[:same "a"] [:del "b"] [:add "B"] [:same "c"] [:add "d"]] (diff/lines "a\nb\nc" "a\nB\nc\nd")))
  (is (= [[:same "x"]] (diff/lines "x" "x")))
  (testing "what is shown: changed lines with context, the rest a gap"
    (let [a (str/join "\n" (map str (range 20)))
          b (str/replace a "\n10\n" "\nten\n")]
      (is (= [[:gap 7] [:same "7"] [:same "8"] [:same "9"] [:del "10"] [:add "ten"] [:same "11"] [:same "12"] [:same "13"] [:gap 6]]
             (diff/hunks (diff/lines a b) 3))))))

(deftest diffs-of-forms
  (let [n (fn [& xs] {:node/kind :list :node/items (vec xs)})
        s (fn [x] {:node/kind :symbol :symbol/name x})]
    (is (= {:old #{} :new #{}} (diff/diff (n (s "a")) (n (s "a")))))
    (is (= {:old #{} :new #{[:node/items 1]}} (diff/diff (n (s "a")) (n (s "a") (s "b")))))
    (is (= {:old #{[:node/items 1]} :new #{[:node/items 1]}} (diff/diff (n (s "a") (s "b")) (n (s "a") (s "c")))))
    (is (= {:old #{[:node/items 1 :node/items 0]} :new #{}}
           (diff/diff (n (s "a") (n (s "x") (s "y"))) (n (s "a") (n (s "y")))))
        "a change deep down marks only it")
    (is (diff/marked? #{[:a]} [:a :b]))))

(deftest what-is-another-elsewhere
  (let [g (graph/build [{:path "j/s.clj" :text "(ns j.s)\n(defn go [x] x)\n"} {:path "c/s.cljs" :text "(ns c.s)\n(defn go [x] x)\n"}
                        {:path "x.cljc" :text "(ns x (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n(defn f [x] (s/go x))\n"}])
        c (some (fn [n] (when (= "c.s" (:name n)) (:id n))) (vals (:namespaces g)))
        text (fn [nm]
               (let [es (shape/entities "k" (update g :vars update-vals #(if (= c (:ns %)) (assoc % :name nm) %)))
                     x (some #(when (= "x" (:ns/name %)) %) (:namespaces es))]
                 (some #(re-find #"\(defn f .*" %) (map #(code/flat-text (code/index es) x (:definition/form %)) (:definitions es)))))]
    (is (= "(defn f [x] (s/go x))" (text "go")))
    (is (= "(defn f [x] (#?(:clj s/go :cljs s/run) x))" (text "run")))))

(deftest links-in-comments
  (let [[a f] (repeatedly random-uuid), user {:ns/id a :ns/name "a.b"}
        ix (code/index {:namespaces [user] :vars [{:var/id f :var/ns a :var/name "f"}]})
        text #(code/flat-text ix user (assoc % :node/kind :comment))]
    (is (= "; plain" (text {:comment/text "; plain"})))
    (is (= "; see [[f]], [[a.b]]"
           (text {:comment/segments [{:doc/text "; see "} {:doc/link {:node/kind :ref :ref/var f :ref/spelling :same-ns}}
                                     {:doc/text ", "} {:doc/link {:node/kind :ns-ref :ref/ns a :ref/spelling :qualified}}]})))))

(deftest namespaces-of-one-name
  (let [[macros page library] (repeatedly random-uuid), twice (random-uuid)
        user {:ns/id (random-uuid) :ns/name "a.use" :ns/requires [{:require/ns page :require/as "m"}]}
        ix (code/index {:namespaces [user {:ns/id macros :ns/name "a.m"} {:ns/id page :ns/name "a.m"} {:ns/id library :ns/name "a.lib"}]
                        :vars [{:var/id twice :var/ns macros :var/name "twice"}]})]
    (is (= ["m" "m" nil] (map #(code/alias-of ix user %) [page macros library])) "the alias of one is the other's")
    (is (= "(m/twice 1)" (code/flat-text ix user {:node/kind :list :node/items [{:node/kind :ref :ref/var twice :ref/spelling :alias}
                                                                                {:node/kind :number :literal/text "1"}]})))))
