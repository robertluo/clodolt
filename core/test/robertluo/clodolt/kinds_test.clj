(ns robertluo.clodolt.kinds-test
  "Kinds of things a project declares, and those things: written, read, compared,
  merged, and kept by all that makes a graph anew."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.toy :refer [refused]]
            [robertluo.clodolt.writes :as writes]))

(def ^:private s0 (graphs/start {"src/a/util.clj" "(ns a.util)\n\n(defn helper [x] (inc x))\n"}))
(def ^:private g0 (graphs/at s0 "main"))
(def ^:private ticket
  {:ticket/title {:type :string :required? true} :ticket/state {:type [:enum :open :closed]} :ticket/labels {:type :string :many? true}
   :ticket/votes {:type :int}})
(defn- declares [k attributes] (fn [c] [:kinds nil {:change/id c :kind/name k :kind/attributes attributes}]))
(defn- redeclares [k attributes] (fn [c] [:kinds {:change/id c :kind/name k} {:kind/attributes attributes}]))
(defn- creates [k v] (fn [c] [k nil (assoc v :change/id c)]))
(defn- writes [k id v] (fn [c] [k {:change/id c :ticket/id id} v]))
(def ^:private id #uuid "00000000-0000-0000-0000-000000000001")
(def ^:private id2 #uuid "00000000-0000-0000-0000-000000000002")

(def ^:private start (graphs/change s0 ["main"] (declares :tickets ticket) (creates :tickets {:ticket/id id :ticket/title "Crash" :ticket/state :open :ticket/labels ["ui" "bug" "ui"]})))
(def ^:private s1 (first start))
(def ^:private c1 (second start))
(defn- does [s c & edits] (first (graphs/does s (map #(% c) edits))))
(defn- reader [s] {:state s :graph-at (partial graphs/graph-at s) :remembered (fn [_ _ f] (f))})
(defn- one [s k q] ((get-in (reads/collections-with (reads/kinds-in s)) [k :one]) (reader s) q))
(defn- tickets [s c] (mapv #(dissoc % :change/id) (one s :tickets {:change/id c})))
(defn- refusal [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.kinds)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest names-of-its-own-are-reserved
  (is (every? kinds/reserved (filter simple-keyword? (concat (keys reads/collections) (keys writes/code-key)))))
  (is (every? kinds/reserved-namespaces (map (comp namespace :db/ident) things/schema)))
  (is (every? kinds/reserved-namespaces (keep namespace (vals writes/code-key)))))

(deftest written-and-read
  (let [crash {:ticket/id id :ticket/title "Crash" :ticket/state :open :ticket/labels ["bug" "ui"]}]
    (is (= [crash] (tickets s1 c1)))
    (is (= {:change/id c1 :kind/name :tickets :kind/attributes ticket} (one s1 :kinds {:change/id c1 :kind/name :tickets})))
    (is (= (assoc crash :change/id c1) (one s1 :tickets {:change/id c1 :ticket/id id})))
    (is (= [[(assoc crash :change/id c1)] []] (map #(one s1 :tickets {:change/id c1 :ticket/state %}) [:open :closed])))
    (is (nil? (one s1 :tickets {:change/id (:change (changes/commit s1 (graphs/commit-of s1 "main")))})) "a change without the kind has none")
    (testing "only what a write says changes"
      (is (= [(assoc crash :ticket/state :closed)] (tickets (does s1 c1 (writes :tickets id {:ticket/state :closed})) c1)))
      (is (= [(dissoc crash :ticket/labels :ticket/state)] (tickets (does s1 c1 (writes :tickets id {:ticket/labels [] :ticket/state nil})) c1))))
    (testing "deleted, there is no trace"
      (is (= [] (tickets (does s1 c1 (writes :tickets id nil)) c1)))
      (is (= g0 (graphs/at (does s1 c1 (writes :tickets id nil) (fn [c] [:kinds {:change/id c :kind/name :tickets} nil])) c1))))
    (testing "a temporary id names one made in the same transaction"
      (let [[s ids] (graphs/does s1 [[:tickets nil {:change/id c1 :ticket/id :t :ticket/title "Slow"}]
                                     [:tickets {:change/id c1 :ticket/id :t} {:ticket/votes 3}]])]
        (is (uuid? (:t ids)))
        (is (= {:change/id c1 :ticket/id (:t ids) :ticket/title "Slow" :ticket/votes 3} (one s :tickets {:change/id c1 :ticket/id (:t ids)})))))
    (is (every? #(m/validate (schema/schema ::schema/own) %) (one s1 :tickets {:change/id c1})))
    (is (m/validate (schema/schema ::schema/kind) (one s1 :kinds {:change/id c1 :kind/name :tickets})))))

(deftest what-does-not-fit-is-refused
  (doseq [[re edit] [[#"no attribute :ticket/colour" (creates :tickets {:ticket/title "x" :ticket/colour "red"})]
                     [#"no :ticket/title, which is required" (creates :tickets {:ticket/state :open})]
                     [#"no :ticket/title, which is required" (writes :tickets id {:ticket/title nil})]
                     [#"Not a value of :ticket/state" (writes :tickets id {:ticket/state :lost})]
                     [#"Not a value of :ticket/votes" (writes :tickets id {:ticket/votes "3"})]
                     [#"takes several values" (writes :tickets id {:ticket/labels "ui"})]
                     [#"is .* already" (creates :tickets {:ticket/id id :ticket/title "x"})]
                     [#"known by :ticket/id" (creates :tickets {:tickt/id id2 :ticket/title "x"})]
                     [#"None of :tickets" (writes :tickets id2 {:ticket/votes 1})]
                     [#"No kind :bugs" (creates :bugs {:bug/title "x"})]
                     [#"is declared" (declares :tickets ticket)]
                     [#"in ticket already" (declares :issues {:ticket/name {:type :string}})]
                     [#"CloDolt's own" (declares :vars {:v/name {:type :string}})]
                     [#"CloDolt's own" (declares :issues {:var/name {:type :string}})]
                     [#"share one namespace" (declares :issues {:issue/a {:type :string} :b/c {:type :string}})]
                     [#"No type" (declares :issues {:issue/a {:type :text}})]
                     [#"No type" (declares :issues {:issue/a {:type [:enum]}})]
                     [#"Nothing known as :merge" (declares :issues {:issue/a {:type :string :merge :union}})]
                     [#"Not an attribute" (declares :issues {:issue/id {:type :uuid}})]
                     [#"has entities" (fn [c] [:kinds {:change/id c :kind/name :tickets} nil])]]]
    (is (re-find re (str (refusal #(does s1 c1 edit)))) (str re)))
  (is (re-find #"collection of that name"
               (str (refusal #(graphs/does (assoc graphs/env :taken [:evals]) s1 [((declares :evals {:e/x {:type :int}}) c1)]))))))

(deftest a-kind-changes-while-what-there-is-fits
  (let [now #(does s1 c1 (redeclares :tickets %))]
    (is (= [:ticket/due] (remove (set (keys ticket)) (keys (:kind/attributes (one (now (assoc ticket :ticket/due {:type :inst})) :kinds {:change/id c1 :kind/name :tickets}))))))
    (is (some? (now (assoc ticket :ticket/votes {:type :string}))) "nothing has it")
    (is (some? (now (assoc-in ticket [:ticket/state :type] [:enum :open :closed :lost]))))
    (doseq [k [(dissoc ticket :ticket/state) (assoc ticket :ticket/due {:type :inst :required? true}) (assoc-in ticket [:ticket/state :type] [:enum :closed])
               (assoc-in ticket [:ticket/title :many?] true) (update-keys ticket #(keyword "issue" (name %)))]]
      (is (some? (refusal #(now k)))))))

(deftest what-a-change-did
  (let [[s c] (graphs/change s1 [c1] (writes :tickets id {:ticket/state :closed}))
        diff (fn [c] (map (juxt :diff/collection :diff/status) (:diff/entries (one s :diffs {:change/id c}))))]
    (is (= [[:kinds :added] [:tickets :added]] (diff c1)))
    (is (= [[:tickets :changed]] (diff c)))
    (is (m/validate (schema/schema ::schema/diff) (one s :diffs {:change/id c})))
    (is (= [c c1] (map :history/change (one s :history {:change/id c :entity/id id}))))
    (is (= [] (one s :history {:change/id c :entity/id id2})))))

(defn- merging "The tickets of a merge of two changes on `c1`, doing `a` and `b`." [a b]
  (let [[s x] (apply graphs/change s1 [c1] a)
        [s y] (apply graphs/change s [c1] b)
        [s z] (graphs/change s [x y])]
    [(tickets s z) (one s :kinds {:change/id z :kind/name :tickets})]))

(deftest merged-attribute-by-attribute
  (let [slow (creates :tickets {:ticket/id id2 :ticket/title "Slow"})
        [[e & more]] (merging [(writes :tickets id {:ticket/state :closed :ticket/labels ["bug" "new"]})]
                              [(writes :tickets id {:ticket/votes 2 :ticket/labels ["ui" "bug" "old"]}) slow])]
    (is (= {:ticket/id id :ticket/title "Crash" :ticket/state :closed :ticket/votes 2 :ticket/labels ["bug" "new" "old"]} e))
    (is (= ["Slow"] (map :ticket/title more)))
    (is (= [["Crash 2"]] (map #(map :ticket/title %) (take 1 (merging [(writes :tickets id nil)] [(writes :tickets id {:ticket/title "Crash 2"})])))) "what one side changed is kept")
    (is (= #{:ticket/a :ticket/b} (set (remove (set (keys ticket)) (keys (:kind/attributes (second (merging [(redeclares :tickets (assoc ticket :ticket/a {:type :int}))]
                                                                                                         [(redeclares :tickets (assoc ticket :ticket/b {:type :int}))]))))))))
    (is (= :tickets (:kind/name (second (merging [(writes :tickets id nil) (fn [c] [:kinds {:change/id c :kind/name :tickets} nil])] [slow])))) "a kind something is of stays")
    (refused #"Both sides wrote :ticket/title" (merging [(writes :tickets id {:ticket/title "a"})] [(writes :tickets id {:ticket/title "b"})]))))

(deftest kept-by-what-makes-a-graph-anew
  (let [g (graphs/at s1 c1), of #(select-keys % [:kinds :entities])
        files (layout/files-of g any? {})]
    (is (= (of g)
           (of (layout/reread (constantly graphs/known) g))
           (of (:graph (layout/rebuilt graphs/known (assoc files "src/a/new.clj" {:text "(ns a.new)\n"}) g {})))
           (of (views/patched g c1 {} {:vars []}))))))
