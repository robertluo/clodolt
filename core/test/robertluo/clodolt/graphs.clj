(ns robertluo.clodolt.graphs
  "A project for tests of pure logic whose commits hold real graphs, and effects
  done to it: nothing is stored, and of libraries only clojure.core is known."
  (:require [clojure.test :refer [is]]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.checkout :as checkout]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.findings :as findings]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.toy :as toy]
            [robertluo.clodolt.clojure.view :as view]
            [robertluo.clodolt.writes :as writes]))

(defn known [_ _] {})

(defn graph
  "The graph of `files`, {path text}, or {path bytes}."
  [files]
  (:graph (layout/read-in known
                          (into {} (for [[path x] files]
                                     [path (if (layout/graph-file? path)
                                             {:text x}
                                             {:content (if (string? x) (.getBytes ^String x "UTF-8") x) :executable? false})]))
                          {})))

(defn graph-at [s c] (:snapshot (changes/commit s c)))

(def ^{:impure false} env
  "That of `changes`, `findings` and `writes`. No rule finds anything: a test says."
  (let [world (assoc (toy/world)
                     :graph-at graph-at
                     :hold (fn [s _ g] [s (cond-> {:snapshot g :code (str (hash g))} (:kinds g) (assoc :kinds (set (keys (:kinds g)))))])
                     :merge (partial layout/merged (constantly known))
                     :reread (partial layout/reread (constantly known))
                     :units-at (fn [s c ids] (let [g (graph-at s c)] (select-keys (:units g) (filter (set (mapcat :units (vals (:files g)))) ids))))
                     :found (constantly #{}) :found-in (constantly [])
                     :edit edits/edited :left-out edits/left-out :synced views/synced :new-id random-uuid
                     :new-change-id #(apply str (repeatedly 32 (fn [] (rand-nth "klmnopqrstuvwxyz"))))
                     :project "t" :server-admin? true)]
    (assoc world :violations (partial findings/violations world))))

(defn finding
  "`env`, its rules finding what `(found graph where)` says."
  [found]
  (let [world (assoc env :found (fn [s c where] (found (graph-at s c) where))
                         :found-in (fn [where example]
                                     (let [g (graph (into {} (map (juxt :path :text)) (decisions/sources example)))] (map :name (findings/told-of g (found g where))))))]
    (assoc world :violations (partial findings/violations world))))

(defn start
  "The state of a project whose main holds `files`."
  [files]
  (let [root (first (:parents (changes/commit toy/start ((changes/heads toy/start) "main"))))
        [s main] (changes/with-commit toy/start {:code "files" :snapshot (graph files) :parents [root] :change (apply str (repeat 32 "x"))
                                                 :description "Start" :author "ann" :email "" :date (java.util.Date. 1)})]
    (assoc s :heads {"main" main})))

(defn does
  "`effects` done to state `s`: [state temporary-ids]."
  ([s effects] (does env s effects))
  ([env s effects] ((juxt :state :tempids) (writes/all-done env s :admin (vec effects)))))

(defn operation
  "State `s` after `effects` as one operation of its log."
  [s effects]
  (first (changes/finished s (first (does s effects)) {:id (format "%012d-op" (count (force (:ops s)))) :user "ann"})))

(defn commit-of [s rev] (changes/resolve-rev (changes/heads s) (changes/commits s) rev))
(defn at "The graph at `rev`." [s rev] (graph-at s (commit-of s rev)))

(defn change
  "[state change]: a new change on `parents` with `edits`, functions of its id."
  [s parents & edits]
  (let [[s {:keys [x]}] (does s (into [[:changes nil {:change/id :x :change/parents parents}]] (map #(% :x)) edits))] [s x]))

(defn var-id [g ns nm]
  (some (fn [[id v]] (when (and (= nm (:name v)) (= ns (get-in g [:namespaces (:ns v) :name]))) id)) (:vars g)))
(defn unit-id [g ns nm] (get-in g [:vars (var-id g ns nm) :unit]))
(defn ns-id [g nm] (some (fn [[id n]] (when (= nm (:name n)) id)) (:namespaces g)))
(defn text [g path] (some (fn [[id f]] (when (= path (:path f)) (view/render g id))) (:files g)))

(defn code "Effect: the definition `id` of change `c` is `text`." [c id text]
  [:definitions {:change/id c :definition/id id} {:definition/code text}])

(defn entities
  "What collection `k` of the change at `rev` shows."
  [s rev k]
  (k (shape/entities rev (at s rev))))

(defn refused [re f] (is (thrown-with-msg? clojure.lang.ExceptionInfo re (f))))

;; ---------------------------------------------------------------------------
;; Directories

(def empty-directory {:directory "/p/d" :files {} :view nil :base nil :bare? true})

(defn shown
  "Directory value `d` made to show the change at `rev`."
  [d s rev & [opts]]
  (let [c (commit-of s rev), change (:change (changes/commit s c)), g (graph-at s c)]
    (:db-after (checkout/applied d (checkout/view known d {:project "t" :change change :commit c :graph g
                                                           :entities (update-vals (shape/entities change g) (fn [es] (mapv #(dissoc % :change/id) es)))}
                                                  (or opts {}))))))

(defn typed "What bringing the edits of view `d` to its project takes." [d]
  (:tx-data (checkout/synced known d {})))
