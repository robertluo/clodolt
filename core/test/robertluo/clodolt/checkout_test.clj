(ns robertluo.clodolt.checkout-test
  "What goes between a directory's value and a project's, and effects on
  directories: nothing here is on a disk."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.checkout :as checkout]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.toy :refer [refused]]))

(defn- known [_ _] {})
(def ^:private files
  {"conf.edn" {:text "{:paths [\"src\"]}\n"}
   "NOTES" {:content (.getBytes "notes\n") :executable? false}
   "src/a/util.clj" {:text "(ns a.util)\n\n(defn   helper [x]\n    (inc x))\n\n(defn other [x] (helper x))\n"}
   "src/a/core.clj" {:text "(ns a.core\n  (:require [a.util :as u]))\n\n(defn run [x] (u/helper x))\n"}})
(defn- directory [files] {:directory "/p/d" :files files :view nil :base nil :bare? (empty? files)})

(def ^:private g (:graph (layout/read-in known files {})))
(def ^:private helper (some #(when (= "helper" (:name %)) (:id %)) (vals (:vars g))))
(def ^:private assist (assoc-in g [:vars helper :name] "assist"))

(defn- target
  "Change `change` of project t holding graph `g`, as `checkout/view` takes it."
  [change g & [more]]
  (merge {:project "t" :change change :commit (str change "-commit") :graph g
          :entities (update-vals (shape/entities change g) (fn [es] (mapv #(dissoc % :change/id) es)))}
         more))
(defn- done [d effects] (:db-after (checkout/applied d effects)))
(defn- shows [d target & [opts]] (done d (checkout/view known d target (or opts {}))))
(defn- edit [d path f] (update-in d [:files path :text] f))
(defn- refusal [d & effects]
  (try (checkout/applied d (vec effects)) nil (catch clojure.lang.ExceptionInfo e ((juxt :type :index) (ex-data e)))))

(def ^:private viewed (shows (directory {}) (target "k" g {:branch "main"})))

(deftest a-directory-becomes-a-view
  (is (= (set (keys files)) (set (keys (:files viewed)))))
  (is (= {:project "t" :change "k" :commit "k-commit" :branch "main"} (:view viewed)))
  (is (= {:tx-data []} (checkout/view known viewed (target "k" g {:branch "main"}) {})) "it shows it already")
  (testing "one where the project lives does as it is, and is linked"
    (let [d (shows (directory files) (target "k" g))]
      (is (= files (:files d)))
      (is (true? (:linked? (:view d))))
      (is (str/includes? (get-in (shows (shows (directory files) (target "k" g)) (target "l" (assoc-in g [:vars (some #(when (= "run" (:name %)) (:id %)) (vals (:vars g))) :name] "go")))
                                 [:files "src/a/util.clj" :text])
                         "(defn   helper [x]\n    (inc x))")
          "what did not change keeps its layout")))
  (testing "linked, a file is written for what it does not say yet, not for how it says it"
    (let [own "(ns a.own\n  (:require\n   [clojure.string]))\n(defn f [] 1)\n"
          files (assoc files "src/a/own.clj" {:text own})
          g (:graph (layout/read-in known files {}))
          named (fn [n] (assoc-in g [:vars (some #(when (= "helper" (:name %)) (:id %)) (vals (:vars g))) :name] n))
          linked (shows (directory files) (target "k" g))
          renamed (edit linked "src/a/util.clj" #(str/replace % "defn   helper" "defn   assist"))]
      (is (= files (:files (shows linked (target "l" g)))))
      (is (= own (get-in (shows linked (target "l" (named "assist"))) [:files "src/a/own.clj" :text])))
      (is (= [own true] ((juxt #(get-in % [:files "src/a/own.clj" :text]) #(str/includes? (get-in % [:files "src/a/core.clj" :text]) "assist"))
                         (shows renamed (target "k" (named "assist")) {:edits-taken? true})))
          "a rename edited in one file is written where it is used")))
  (testing "elsewhere, it says where"
    (is (= "http://h" (:server (:view (shows (directory {}) (target "k" g {:server "http://h"})))))))
  (refused #"do not say" (shows (directory {"src/a/util.clj" {:text "(ns a.util)\n"}}) (target "k" g)))
  (refused #"is a view of project t, not of u" (shows viewed (target "k" g {:project "u"}))))

(deftest a-view-shows-another-change
  (let [d (shows viewed (target "l" (assoc-in assist [:assets "bin/x"] {:path "bin/x" :content (.getBytes "x") :executable? true})))]
    (is (= "l" (:change (:view d))))
    (is (str/includes? (get-in d [:files "src/a/core.clj" :text]) "(u/assist x)"))
    (is (true? (get-in d [:files "bin/x" :executable?])))
    (is (= (:files viewed) (:files (shows d (target "k" g)))) "and back: what is gone is removed"))
  (testing "not when it holds edits, unless they are taken; its branch is kept then"
    (let [d (edit viewed "src/a/core.clj" #(str % "\n(def mine 1)\n"))]
      (refused #"holds edits not in change k \(.*definitions written" (shows d (target "l" assist)))
      (is (= ["l" "main"] ((juxt :change :branch) (:view (shows d (target "l" assist) {:edits-taken? true}))))))))

(deftest edits-of-a-view
  (is (= [] (:tx-data (checkout/synced known viewed {}))))
  (let [{[[k q v] & more] :tx-data :keys [report]} (checkout/synced known (edit viewed "src/a/util.clj" #(str/replace % "defn helper" "defn assist")) {})]
    (is (= [:operations nil nil] [k q more]))
    (is (= {:op/kind :sync :op/change "k" :op/base "k-commit" :op/branch "main"} (select-keys v [:op/kind :op/change :op/base :op/branch])))
    (is (= [["assist" "k"]] (map (juxt :var/name :change/id) (:vars (:op/entities v)))))
    (is (= [["a.util/helper" "a.util/assist"]] (:renamed report))))
  (testing "a file gone"
    (is (= {:assets ["NOTES"]} (update-vals (into {} (filter (comp seq val)) (:op/removed (peek (first (:tx-data (checkout/synced known (update viewed :files dissoc "NOTES") {})))))) vec)))))

(deftest reading-a-project-in
  (let [project {:name "t" :heads {"main" "c"} :graph-at (constantly {}) :admin? true}
        read (fn [project & [opts]] (checkout/imported known (directory files) project (or opts {})))
        {:keys [tx-data report tx-meta]} (read project)]
    (is (= [:changes :operations :branches :project] (map first tx-data)))
    (is (= {:branch/name "main" :branch/commit "c"} (second (nth tx-data 2))))
    (is (= {:project/directory "/p/d"} (peek (peek tx-data))) "where it lives is kept")
    (is (= [:changes :operations :branches] (map first (:tx-data (read (assoc project :admin? false))))) "by who may")
    (is (every? (set (map :var/name (:vars (:op/entities (peek (second tx-data)))))) ["helper" "other" "run"]))
    (is (= "Import d" (:description tx-meta)))
    (is (= {:files 3 :assets 1 :expansion-errors []} (select-keys report [:files :assets :expansion-errors])))
    (refused #"already holds" (read (assoc project :graph-at {"c" g})))
    (refused #"No branch b" (read project {:branch "b"}))
    (is (= 3 (count (:tx-data (checkout/imported known (directory {}) (dissoc project :admin?) {})))) "an empty one too")))

(deftest effects-on-a-directory
  (let [was (layout/file-hash (get-in viewed [:files "NOTES"]))
        write [:assets {:asset/path "NOTES" :asset/was was} {:asset/content (.getBytes "more\n")}]
        gone [:files {:file/path "conf.edn"} nil]]
    (let [{:keys [db-after written]} (checkout/applied viewed [write gone [:files nil {:file/path "a.clj" :file/text "1"}]])]
      (is (= ["NOTES" "a.clj" "conf.edn"] written))
      (is (= ["more\n" nil {:text "1"}] [(String. ^bytes (get-in db-after [:files "NOTES" :content])) (get-in db-after [:files "conf.edn"]) (get-in db-after [:files "a.clj"])])))
    (is (= [] (:written (checkout/applied viewed [[:assets nil {:asset/path "NOTES" :asset/content (.getBytes "notes\n")}]]))) "as wanted already")
    (testing "computed from what is there no more"
      (is (= [:conflict 1] (refusal viewed write [:assets {:asset/path "NOTES" :asset/was was} {:asset/content (.getBytes "x")}])
             (refusal viewed gone gone)) "each sees those before it")
      (is (= [:conflict 0] (refusal viewed [:assets nil {:asset/path "NOTES" :asset/content (.getBytes "x")}])))
      (is (= [:conflict 0] (refusal viewed [:view {:view/commit "x"} nil]))))
    (testing "what is no effect here"
      (doseq [[why e] {"out of it" [:assets nil {:asset/path "../x" :asset/content (byte-array 0)}]
                       "a tool's" [:assets nil {:asset/path ".git/hooks/x" :asset/content (byte-array 0)}]
                       "code is no asset" [:assets nil {:asset/path "x.clj" :asset/content (byte-array 0)}]
                       "nor the other way" [:files nil {:file/path "x" :file/text ""}]
                       "no collection" [:colours nil {}] "nothing" [:files nil nil] "not in the shape" [:files nil {:file/path "a.clj" :file/txt ""}]}]
        (is (= [:invalid-mutation 0] (refusal viewed e)) why))
      (refused #"Effects are a vector" (checkout/applied viewed 1)))))

(deftest what-is-there-already
  (let [r (checkout/applied viewed [[:assets nil {:asset/path ".secret" :asset/content (.getBytes "theirs")}]
                                    [:assets {:asset/path "NOTES"} {:asset/content (.getBytes "x")}]])]
    (is (= [".secret"] (checkout/unread r)))
    (is (nil? (checkout/check-unread r {})))
    (is (nil? (checkout/check-unread r {".secret" {:content (.getBytes "theirs") :executable? false}})) "it says the same")
    (refused #"is there already" (checkout/check-unread r {".secret" {:content (.getBytes "mine") :executable? false}}))
    (refused #"is there already" (checkout/check-unread r {".secret" {:directory? true}}))))

(deftest what-it-takes-on-the-disk
  (let [kinds (fn [d effects] (map first (checkout/steps (checkout/applied d effects))))
        view (fn [d change] (checkout/view known d (target change g) {}))]
    (is (= [:file :file :file :file :base :state] (kinds (directory {}) (view (directory {}) "k"))) "what it shows is last")
    (is (= [:base :state :linked] (kinds (directory files) (view (directory files) "k"))))
    (let [linked (shows (directory files) (target "k" g))]
      (is (= [:base :state] (kinds linked (view linked "l"))) "linked once"))
    (is (= [:no-view] (kinds viewed [[:view {} nil]])))
    (is (= [[:file "NOTES" nil]] (checkout/steps (checkout/applied viewed [[:assets {:asset/path "NOTES"} nil]]))))
    (is (= [] (checkout/steps (checkout/applied viewed []))))))

(deftest library-names-no-longer-used
  (let [lib "(ns a.core\n  (:require [clojure.set :as set]))\n\n(defn f [x] (set/union x))\n"
        g (:graph (layout/read-in known {"src/a/core.clj" {:text lib}} {}))
        f (some #(when (= "f" (:name %)) (:unit %)) (vals (:vars g)))
        without (-> (edits/edited :definitions g {:definition/id f} {:definition/code "(defn f [x] x)"} f)
                    (update :requires update-vals (constantly [])))
        d (shows (directory {}) (target "k" without))
        written (fn [d] (:op/entities (last (first (:tx-data (checkout/synced known d {}))))))]
    (is (some #(= "union" (:name %)) (vals (:vars without))) "the graph still has it")
    (is (= [] (:tx-data (checkout/synced known d {}))) "that no file says so is no edit")
    (is (= "j" (:change (:view (shows d (target "j" g))))) "so another change can be shown")
    (testing "a namespace of the project by its name takes its place"
      (let [d (assoc-in d [:files "src/clojure/set.clj"] {:text "(ns clojure.set)\n\n(defn union [x] x)\n"})
            {:keys [namespaces vars]} (written d)
            [_ _ {:op/keys [entities removed]}] (first (:tx-data (checkout/synced known d {})))
            now (views/patched without "k" entities removed)]
        (is (= [["clojure.set"] ["union"]] [(map :ns/name namespaces) (map :var/name vars)]))
        (is (nil? (things/check now nil)) "one thing by each name, and all there")))))

(deftest a-folder-with-hidden-files
  (let [shown (target "k" (:graph (layout/read-in known (assoc files ".gitignore" {:content (.getBytes "/out\n") :executable? false}
                                                                     ".conf/a.edn" {:text "{:a 1}\n"}) {})))
        d (directory files)]
    (is (= #{".gitignore" ".conf/a.edn"} (checkout/unlisted d shown)) "to be looked for")
    (is (= #{".gitignore"} (checkout/unlisted (assoc-in d [:files ".conf/a.edn"] {:text ""}) shown)) "but for those that are held")
    (is (= #{} (checkout/unlisted (directory {}) shown) (checkout/unlisted viewed shown)) "where nothing is there, or a view says")
    (is (= #{} (checkout/unlisted (update d :files dissoc "NOTES") (target "k" g))) "what is not hidden is not there")))
