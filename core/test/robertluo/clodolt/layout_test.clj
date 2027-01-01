(ns robertluo.clodolt.layout-test
  "Files and the code they hold, each way: nothing here is on a disk."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.view :as view]))

(def ^:private util "(ns a.util)

(defn helper
  \"Helps. See [[helper]].\"
  [x]
  (inc x))

(defn other [x] (helper x))
")
(def ^:private core "(ns a.core
  (:require [a.util :as u]))

(defn run [x] (u/helper x))

(defn twice [x] (u/helper (u/helper x)))
")

(defn- known "Nothing but clojure.core is known." [_ _] {})
(defn- build [disk] (:graph (layout/read-in known disk {})))
(defn- disk-of [g] (layout/files-of g any? view/default-options))
(def ^:private g (build {"deps.edn" {:text "{:paths [\"src\"]}\n"} ".gitignore" {:content (.getBytes ".cpcache/\n")}
                         ".config/tool.edn" {:text "{:a 1}\n"} "src/a/util.clj" {:text util} "src/a/core.clj" {:text core}}))
(defn- edited
  "`layout/rebuilt` of the view of `g`, its files changed: `path f` …"
  [g & edits]
  (layout/rebuilt known (reduce (fn [d [path f]] (update-in d [path :text] f)) (disk-of g) (partition 2 edits)) g {}))
(defn- replacing [& from-to] (fn [s] (reduce (fn [s [a b]] (str/replace s a b)) s (partition 2 from-to))))

(defn- var-id [g nm] (some #(when (and (= nm (:name %)) (not (:external? %))) (:id %)) (vals (:vars g))))
(defn- text [g path] (:text ((disk-of g) path)))
(defn- unit [g nm] (get-in g [:units (get-in g [:vars (var-id g nm) :unit])]))
(defn- nodes [u] (mapcat #(tree-seq :children :children %) (:items u)))
(defn- uses? [g nm used] (boolean (some #(= (var-id g used) (:target-var %)) (nodes (unit g nm)))))
(defn- differing [a b] (set (for [[id u] (:units b) :when (not= u (get-in a [:units id]))] id)))

(deftest which-files
  (is (= ["a.clj" "docs/x"] (layout/projects ["docs/x" "a.clj" ".clodolt/base" ".cpcache/1.cp" "web/.cpcache/1.cp" "a.clj"])))
  (is (= [true false true true false] (map (layout/shown? #{".config/tool.edn"}) ["src/a.clj" "src/.env" ".config" ".config/tool.edn" ".config/.x"])))
  (is (= [true true false] (map layout/graph-file? ["a.clj" "x/.y/z.edn" "clj"])))
  (is (every? layout/outside? ["../x" "/x" "a//b" "a/./b" ".git/hooks/x" "a/.JJ/x" "C:x" "a\nb"]))
  (is (not-any? layout/outside? ["a/b" ".github/x" "..a"])))

(deftest hashes
  (let [h layout/file-hash, content (.getBytes "x")]
    (is (= (h {:text "x"}) (h {:content content}) (h {:content content :executable? false})))
    (is (distinct? (h {:text "x"}) (h {:text "y"}) (h {:content content :executable? true})))))

(deftest an-unedited-view-says-what-the-graph-does
  (is (= g (:graph (edited g))) "hidden files included")
  (is (= g (:graph (edited g "src/a/util.clj" (replacing "\n\n" "\n\n\n   ")))) "layout is not a change"))

(deftest an-edited-body
  (let [{after :graph :keys [report]} (edited g "src/a/util.clj" (replacing "(inc x)" "(+ x 2)"))]
    (is (= {:kept 7 :changed 1 :added 0 :removed 0 :re-resolved 0} (:units report)) "the EDN files are units too")
    (is (= #{(:id (unit g "helper"))} (differing g after)))
    (is (= (map #(var-id g %) ["helper" "other" "run"]) (map #(var-id after %) ["helper" "other" "run"])) "ids stay")))

(deftest a-rename-is-inferred
  (testing "from its definition and one caller; the link and the other file follow"
    (let [{after :graph :keys [report]} (edited g "src/a/util.clj" (replacing "(defn helper" "(defn assist" "(helper x))" "(assist x))"))]
      (is (= [["a.util/helper" "a.util/assist"]] (:renamed report)))
      (is (= (assoc-in g [:vars (var-id g "helper") :name] "assist") after) "nothing else is another")
      (is (str/includes? (text after "src/a/core.clj") "(u/assist (u/assist x))"))
      (is (str/includes? (text after "src/a/util.clj") "See [[assist]]"))))
  (testing "from the same body"
    (is (= [["a.util/other" "a.util/another"]] (:renamed (:report (edited g "src/a/util.clj" (replacing "(defn other" "(defn another")))))))
  (testing "of a namespace, whose id stays"
    (let [{after :graph :keys [report]} (edited g "src/a/util.clj" (replacing "(ns a.util)" "(ns a.helpers)" "(defn other" "(defn more [] 1)\n\n(defn other")
                                                "src/a/core.clj" (replacing "[a.util :as u]" "[a.helpers :as u]"))
          ns-id (fn [g nm] (some #(when (= nm (:name %)) (:id %)) (vals (:namespaces g))))]
      (is (= [["a.util" "a.helpers"]] (:namespaces-renamed report)))
      (is (= 1 (:added (:units report))))
      (is (= (ns-id g "a.util") (ns-id after "a.helpers"))))))

(deftest deleting-a-used-var-is-refused
  (let [e (try (edited g "src/a/util.clj" #(str/replace % #"(?s)\(defn helper.*?\(inc x\)\)" "")) nil (catch clojure.lang.ExceptionInfo e e))]
    (is (re-find #"a\.util/helper" (str (some-> e ex-message))))
    (is (= #{"src/a/core.clj" "src/a/util.clj"} (set (map :path (:uses (ex-data e))))))))

(deftest a-changed-macro-re-resolves-its-users
  (let [m (build {"m.clj" {:text "(ns m)\n\n(defmacro m [x] `(quote ~x))\n\n(defn helper [] 1)\n\n(defn f [] (m helper))\n"}})
        ;; as macro expansion would have it: f came through m, and helper was data
        m (assoc-in m [:units (:id (unit m "f")) :macros] #{(var-id m "m")})
        asked (atom [])
        disk (update-in (disk-of m) ["m.clj" :text] str/replace "(defmacro m [x] `(quote ~x))" "(defn m [x] x)")
        {after :graph :keys [report]} (layout/rebuilt (fn [_ expand?] (swap! asked conj expand?) {}) disk m {})]
    (is (= [true] @asked) "what was read with expansion is again")
    (is (= [false true] (map #(uses? % "f" "helper") [m after])))
    (is (= 1 (:re-resolved (:units report))))))

(deftest merging-resolves-again-what-the-other-side-changed
  (let [base (build {"m.clj" {:text "(ns m)\n\n(defn m [x] x)\n\n(defn helper [] 1)\n\n(defn f [] (m helper))\n\n(defn g [] 1)\n"}})
        ours (:graph (edited base "m.clj" (replacing "(defn g [] 1)" "(defn g [] 2)")))
        theirs (:graph (edited base "m.clj" (replacing "(defn m [x] x)" "(defmacro m [x] `(quote ~x))")))
        given (atom [])
        {after :graph :keys [report]} (layout/merged (fn [disk] (swap! given conj disk) known) base ours theirs {})]
    (is (empty? (:conflicts report)))
    (is (= [true false] (map #(uses? % "f" "helper") [ours after])) "f called m, which is a macro now")
    (is (= [["m.clj"]] (map keys @given)) "known of the files merged")
    (is (str/includes? (text after "m.clj") "(defn g [] 2)")))
  (testing "where nothing needs it, nothing is asked"
    (is (= (:units g) (:units (:graph (layout/merged (fn [_] (throw (ex-info "asked" {}))) g g g {})))))))

(def ^:private halves
  {"j/s.clj" {:text "(ns j.s)\n\n(defn go [x] x)\n"} "c/s.cljs" {:text "(ns c.s)\n\n(defn go [x] x)\n"}
   "NOTES" {:content (.getBytes "x")}
   "x.cljc" {:text "(ns x\n  (:require #?(:clj [j.s :as s] :cljs [c.s :as s])))\n\n(defn f [x] (s/go (h x)))\n\n(defn h [x] x)\n"}})
(defn- one [text] (first (syntax/parse text)))
(defn- aged
  "Graph `g` as it was read before platforms were understood."
  [g]
  (let [plain (fn plain [n] (cond-> (if (:targets n) (one "s/go") n) (:children n) (update :children (partial mapv plain))))]
    (-> g
        (update :units update-vals (fn [u] (update u :items (partial mapv plain))))
        (update :requires update-vals (fn [items] (if (some (comp :on :edge) items)
                                                    [{:literal (one "#?(:clj [j.s :as s] :cljs [c.s :as s])")}]
                                                    items))))))

(deftest what-is-read-again
  (let [now (build halves), old (aged now), again (partial layout/reread (constantly known))
        texts (fn [g] (update-vals (dissoc (disk-of g) "NOTES") :text))
        two? (fn [g] (boolean (some :targets (nodes (unit g "f")))))]
    (is (= [false true] (map two? [old (again old)])) "what was not understood is")
    (is (= now (again old)) "ids and all, as if it had been read so")
    (is (= (texts old) (texts (again old))))
    (testing "what is understood already stays"
      (is (= now (again now)))
      (is (= g (again g))))
    (testing "what only the graph knows is kept"
      (let [f (:id (unit g "run"))
            hidden (assoc-in g [:units f :items 0 :children 3] (assoc (one "(weird a.util/other)") :children
                                                                     [(one "weird") {:tag :symbol :role :reference :target-var (var-id g "other") :spelling :alias}]))]
        (is (uses? hidden "run" "other"))
        (is (= (nodes (unit hidden "run")) (nodes (unit (again hidden) "run"))))))
    (testing "open conflicts are"
      (let [side #(:graph (edited g "src/a/util.clj" (replacing "(inc x)" %)))
            m (:graph (layout/merged (constantly known) g (side "(+ x 1)") (side "(+ x 2)") {}))]
        (is (= m (again m)))))
    (testing "work begun before is merged with it"
      (let [work (:graph (edited old "x.cljc" (replacing "(s/go (h x))" "(s/go [(h x)])")))
            named (assoc-in old [:vars (var-id old "h") :name] "hh")]
        (doseq [[a b] [[work (again old)] [(again old) work] [work (again named)]]
                :let [{m :graph :keys [report]} (layout/merged (constantly known) old a b {})]]
          (is (empty? (:conflicts report)))
          (is (re-find #"\(s/go \[\(hh? x\)\]\)" (text m "x.cljc")))
          (is (two? (again m))))
        (is (two? (:graph (layout/merged (constantly known) old named (again old) {}))))))))

(deftest a-place-in-conflict-in-a-view
  (let [path "src/a/util.clj", whole (fn [& names] (str "(ns a.util)\n" (str/join (for [n names] (str "\n(defn " n "\n  [x]\n  x)\n")))))
        g (build {path {:text (whole "one" "two" "three" "four")}})
        moved (fn [& names] (:graph (edited g path (constantly (apply whole names)))))
        m (:graph (layout/merged (constantly known) g (moved "four" "one" "two" "three") (moved "one" "four" "two" "three") {}))
        open (fn [f] (let [{:keys [graph report]} (edited m path f)] [(count (:conflicts graph)) (:conflicts report)]))]
    (is (= [:order] (map :kind (vals (:conflicts m)))))
    (is (= [1 {:resolved 0 :open 1}] (open (replacing "(defn two\n  [x]\n  x)" "(defn two\n  [x]\n  [x])"))))
    (is (= [0 {:resolved 1 :open 0}] (open #(str/replace % #";; conflict .*\n" ""))))
    (is (= [0 {:resolved 1 :open 0}] (open #(str/replace % #"(?s);; conflict .*?\n\(defn four.*?x\)\n" ""))) "it is gone")))

(deftest conflicts-in-a-view
  (let [side #(:graph (edited g "src/a/util.clj" (replacing "(inc x)" %)))
        m (:graph (layout/merged (constantly known) g (side "(+ x 1)") (side "(+ x 2)") {}))
        resolved (fn [s] (str/replace s #"(?s);; <<<<<<< conflict.*?;; >>>>>>> conflict \w+\n" "(defn helper\n  [x]\n  (+ x 3))\n"))]
    (is (= [:unit] (map :kind (vals (:conflicts m)))))
    (testing "an edit elsewhere leaves it open"
      (let [{after :graph :keys [report]} (edited m "src/a/util.clj" (replacing "(defn other [x] (helper x))" "(defn other [x] (helper (helper x)))"))]
        (is (= {:resolved 0 :open 1} (:conflicts report)))
        (is (= (:conflicts m) (:conflicts after)))))
    (testing "without its markers it is resolved"
      (let [{after :graph :keys [report]} (edited m "src/a/util.clj" resolved)]
        (is (= {:resolved 1 :open 0} (:conflicts report)))
        (is (empty? (:conflicts after)))
        (is (str/includes? (text after "src/a/util.clj") "(+ x 3)"))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no end marker" (edited m "src/a/util.clj" #(str/replace % #";; >>>>>>> .*\n" ""))))))

(deftest what-says-the-same-is-left-as-written
  (let [mine "(ns a.core\n  (:require\n   [clojure.string]\n   [a.util :as u]))\n\n;; ----\n;; Running\n;; ----\n\n(defn run [x]\n    (u/helper x))   ; runs\n\n\n(defn   twice [x] (u/helper x))\n"
        disk {"src/a/core.clj" {:text mine} "src/a/util.clj" {:text util}}
        g (build disk)
        writes (fn [disk g2 opts] (update-vals (layout/view-writes disk g g2 (assoc opts :keep-layout? true)) :text))
        read-as (fn [f] (:graph (layout/rebuilt known (update-in disk ["src/a/core.clj" :text] f) g {})))]
    (is (not= (syntax/parse mine) (syntax/parse (text g "src/a/core.clj"))) "its ns form is printed in another way")
    (testing "not touched, whatever else changed"
      (is (= {} (writes disk g {})))
      (is (= ["src/a/util.clj"] (keys (writes disk (:graph (layout/rebuilt known (update-in disk ["src/a/util.clj" :text] str/replace "inc" "dec") g {})) {})))))
    (testing "nor once an edit of it was taken"
      (let [f #(str/replace % "(u/helper x))   ;" "(u/helper (inc x)))   ;"), g2 (read-as f)]
        (is (= {} (writes (update-in disk ["src/a/core.clj" :text] f) g2 {:says (constantly g2)})))))
    (testing "written for one form, the others stay, the ns form and the space between too"
      (is (= {"src/a/core.clj" (str/replace mine "(defn   twice [x] (u/helper x))" "(defn twice [x] (u/helper (u/helper x)))")}
             (writes disk (read-as #(str/replace % "(defn   twice [x] (u/helper x))" "(defn twice [x] (u/helper (u/helper x)))")) {}))))
    (testing "an ns form that says something else is written"
      (is (str/includes? (get (writes disk (read-as #(str/replace % "[clojure.string]" "[clojure.string]\n   [clojure.set :as set]")) {}) "src/a/core.clj") "clojure.set")))))

(deftest what-is-written
  (let [disk (disk-of g)
        assist (assoc-in g [:vars (var-id g "helper") :name] "assist")
        writes (fn [disk g2 opts] (layout/view-writes disk g g2 opts))]
    (is (= {} (writes disk g {})))
    (is (= (update-vals disk layout/file-hash) (update-vals (writes {} g {}) layout/file-hash)) "all, where there is nothing")
    (is (= #{"src/a/core.clj" "src/a/util.clj"} (set (keys (writes disk assist {})))))
    (testing "what is laid out otherwise says the same"
      (is (= {} (writes (update-in disk ["src/a/util.clj" :text] str/replace "[x]" "[ x  ]") g {}))))
    (testing "gone from the graph, gone from the disk; other files by their bytes"
      (is (= {".gitignore" nil} (writes disk (update g :assets dissoc ".gitignore") {})))
      (is (= {} (writes (dissoc disk ".gitignore") (update g :assets dissoc ".gitignore") {})))
      (is (= [".gitignore"] (keys (writes disk (assoc-in g [:assets ".gitignore" :executable?] true) {})))))
    (testing "in a directory of one's own, the forms that did not change keep their layout"
      (let [mine (update-in disk ["src/a/util.clj" :text] str/replace "(defn other [x] (helper x))" ";; mine\n(defn   other [x]\n (helper x))")
            [changed] (vals (writes mine (:graph (edited g "src/a/util.clj" (replacing "(inc x)" "(dec x)"))) {:keep-layout? true}))]
        (is (str/includes? (:text changed) "(defn   other [x]\n (helper x))"))
        (is (str/includes? (:text changed) "(dec x)"))))))
