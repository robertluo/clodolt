(ns robertluo.clodolt.kinds-test
  "Kinds of things a project declares, and those things: written, read, compared,
  merged, and kept by all that makes a graph anew."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [robertluo.clodolt.api.reads :as reads]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.checkout :as checkout]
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
(defn- reader [s] {:state s :graph-at (partial graphs/graph-at s) :may-touch? (constantly true) :remembered (fn [_ _ f] (f))})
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
                     [#"No type" (declares :issues {:issue/a {:type :long}})]
                     [#"No type" (declares :issues {:issue/a {:type [:enum]}})]
                     [#"Nothing known as :merged" (declares :issues {:issue/a {:type :string :merged :union}})]
                     [#"Not a way to merge" (declares :issues {:issue/a {:type :string :merge :union}})]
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
    ;; both are of one moment here, so in no order
    (is (= #{c c1} (set (map :history/change (one s :history {:change/id c :entity/id id})))))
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
    (is (= :tickets (:kind/name (second (merging [(writes :tickets id nil) (fn [c] [:kinds {:change/id c :kind/name :tickets} nil])] [slow])))) "a kind something is of stays")))

(defn- merge-of
  "[state change] of a merge of two changes on `c1`, doing `a` and `b`."
  [a b]
  (let [[s x] (apply graphs/change s1 [c1] a)
        [s y] (apply graphs/change s [c1] b)]
    (graphs/change s [x y])))
(defn- told "The conflicts of graph `g` as a client of the API has them." [g]
  (update-vals (:conflicts (unshape/graph (shape/entities "z" g))) #(dissoc % :sides)))
(defn- conflicts [[s z]] (one s :conflicts {:change/id z}))
(defn- kind-of [[s z]] (:kind/attributes (one s :kinds {:change/id z :kind/name :tickets})))
(defn- the-ticket [[s z]] (dissoc (one s :tickets {:change/id z :ticket/id id}) :change/id :ticket/id :ticket/labels))
(defn- with-kind [attributes & edits] (into [(redeclares :tickets attributes)] edits))
(def ^:private plain {:ticket/title "Crash" :ticket/state :open})

(deftest what-both-sides-wrote-is-a-conflict
  (let [[s z :as m] (merge-of [(writes :tickets id {:ticket/title "a" :ticket/votes 1})] [(writes :tickets id {:ticket/title "b" :ticket/state :closed})])
        [c :as cs] (conflicts m)
        resolving (fn [v & more] [(apply does s z (concat more [(fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} v])])) z])]
    (is (= {:ticket/title "a" :ticket/votes 1 :ticket/state :closed} (the-ticket m)) "ours stands, the rest is of both")
    (is (= [[:entity {:kind/name :tickets :entity/id id :entity/attributes [:ticket/title]}]] (map (juxt :conflict/kind :conflict/subject) cs)))
    (is (= {:base "Crash" :ours "a" :theirs "b"} (update-vals (:conflict/sides c) :ticket/title)))
    (is (m/validate (schema/schema ::schema/conflict) c))
    (testing "taking a side takes what is in conflict, and no more"
      (is (= [{:ticket/title "b" :ticket/votes 1 :ticket/state :closed} []] ((juxt the-ticket conflicts) (resolving {:conflict/take :theirs}))))
      (is (= "Crash" (:ticket/title (the-ticket (resolving {:conflict/take :base}))))))
    (testing "or it is written, and the conflict deleted"
      (is (= ["c" []] ((juxt (comp :ticket/title the-ticket) conflicts) (resolving nil (writes :tickets id {:ticket/title "c"}))))))
    (is (= [] (conflicts [(does s z (writes :tickets id nil)) z])) "nothing is left to resolve of what is deleted")
    (testing "it goes along"
      (let [g (graphs/at s z), of #(select-keys % [:entities :conflicts])
            [s2 y] (graphs/change s [z] (writes :tickets id {:ticket/votes 5}))]
        (is (= cs (map #(assoc % :change/id z :conflict/sides (update-vals (:conflict/sides %) (fn [e] (assoc e :change/id z)))) (conflicts [s2 y]))))
        (is (= (of g) (of (layout/reread (constantly graphs/known) g)) (of (views/patched g z {} {:vars []}))))
        (is (= (:conflicts g) (told g)))
        (is (= [] (conflicts [(does s z (fn [z] [:operations nil {:op/kind :sync :op/change z :op/removed {:conflicts [(:conflict/id c)]}}])) z])) "a view may resolve it")))))

(deftest a-rule-leaves-no-conflict
  (let [rules (-> ticket (assoc-in [:ticket/state :type] [:enum :open :fixed :closed]) (assoc-in [:ticket/state :merge] [:furthest :open :fixed :closed])
                  (assoc-in [:ticket/votes :merge] :max) (assoc-in [:ticket/labels :merge] :union))
        [s c] (apply graphs/change s1 [c1] (with-kind rules))
        [s x] (graphs/change s [c] (writes :tickets id {:ticket/state :closed :ticket/votes 2 :ticket/labels ["ui" "new"]}))
        [s y] (graphs/change s [c] (writes :tickets id {:ticket/state :fixed :ticket/votes 7 :ticket/labels ["bug" "ui" "old"]}))]
    (doseq [parents [[x y] [y x]], :let [[s z] (graphs/change s parents)]]
      (is (= {:ticket/title "Crash" :ticket/state :closed :ticket/votes 7} (the-ticket [s z])))
      (is (= ["new" "old" "ui"] (:ticket/labels (one s :tickets {:change/id z :ticket/id id}))))
      (is (= [] (conflicts [s z]))))))

(deftest kinds-both-sides-changed
  (let [state (fn [& states] (assoc-in ticket [:ticket/state :type] (into [:enum] states)))
        slow (creates :tickets {:ticket/id id2 :ticket/title "Slow"})]
    (testing "each thing of an attribute by itself"
      (let [m (merge-of (with-kind (state :open :lost)) (with-kind (assoc-in (state :open :closed :fixed) [:ticket/state :required?] true)))]
        (is (= {:type [:enum :open :lost :fixed] :required? true} (:ticket/state (kind-of m))))
        (is (= [] (conflicts m)))))
    (testing "one thing written differently is a conflict"
      (let [[s z :as m] (merge-of (with-kind (assoc ticket :ticket/votes {:type :string}) (writes :tickets id {:ticket/votes "many"}))
                                  (with-kind (assoc ticket :ticket/votes {:type :double}) (writes :tickets id {:ticket/votes 1.5})))
            [k e] (sort-by :conflict/kind #(compare %2 %1) (conflicts m))
            take-of (fn [s c] (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} {:conflict/take :theirs}])))]
        (is (= {:type :string} (:ticket/votes (kind-of m))))
        (is (= [[:kind {:kind/name :tickets :entity/attributes [:ticket/votes]}] [:entity {:kind/name :tickets :entity/id id :entity/attributes [:ticket/votes]}]]
               (map (juxt :conflict/kind :conflict/subject) [k e])))
        (is (every? #(m/validate (schema/schema ::schema/conflict) %) [k e]))
        (is (= (:conflicts (graphs/at s z)) (told (graphs/at s z))))
        (refused #"Not a value" (take-of s k))
        (refused #"Not a value" (take-of s e))
        (let [s (-> s (does z (writes :tickets id {:ticket/votes nil})) (take-of k) (take-of e))]
          (is (= [{:type :double} 1.5 []] [(:ticket/votes (kind-of [s z])) (:ticket/votes (the-ticket [s z])) (conflicts [s z])])))))
    (testing "what the other side used stays"
      (is (= ticket (kind-of (merge-of (with-kind (dissoc ticket :ticket/votes)) [(writes :tickets id {:ticket/votes 1})]))))
      (is (= [:enum :open :closed] (:type (:ticket/state (kind-of (merge-of (with-kind (state :open)) [(writes :tickets id {:ticket/state :closed})])))))))
    (testing "what an entity made meanwhile lacks is not required, which is told"
      (let [m (merge-of (with-kind (assoc-in ticket [:ticket/state :required?] true)) [slow])]
        (is (= [ticket [[:kind [:ticket/state]]]] [(kind-of m) (map (juxt :conflict/kind (comp :entity/attributes :conflict/subject)) (conflicts m))]))))
    (testing "a value that is of the type no more is told too, and one that can be is"
      (let [m (merge-of (with-kind (assoc ticket :ticket/votes {:type :string})) [(writes :tickets id {:ticket/votes 1})])]
        (is (= [plain [:entity]] [(the-ticket m) (map :conflict/kind (conflicts m))])))
      (let [m (merge-of (with-kind (assoc ticket :ticket/votes {:type :double :many? true})) [(writes :tickets id {:ticket/votes 1})])]
        (is (= [[1.0] []] [(:ticket/votes (the-ticket m)) (conflicts m)]))))
    (testing "nothing can be both"
      (refused #"has its attributes in" (merge-of (into [(writes :tickets id nil)] (with-kind {:issue/title {:type :string}})) [slow])))))

(deftest kept-by-what-makes-a-graph-anew
  (let [g (graphs/at s1 c1), of #(select-keys % [:kinds :entities])
        files (layout/files-of g any? {})]
    (is (= (of g)
           (of (layout/reread (constantly graphs/known) g))
           (of (:graph (layout/rebuilt graphs/known (assoc files "src/a/new.clj" {:text "(ns a.new)\n"}) g {})))
           (of (views/patched g c1 {} {:vars []}))))))

(def ^:private sum-of-votes
  ";; both counted\n(fn [base ours theirs]\n  {:ticket/votes (- (+ (:ticket/votes ours 0) (:ticket/votes theirs 0)) (:ticket/votes base 0))})")
(defn- merges-by [f] (fn [c] [:kinds {:change/id c :kind/name :tickets} {:kind/merge f}]))
(defn- merge-by
  "`merge-of` where the kind has merge function `f` before either side."
  [f a b]
  (let [[s c] (graphs/change s1 [c1] (merges-by f))
        [s x] (apply graphs/change s [c] a)
        [s y] (apply graphs/change s [c] b)]
    (graphs/change s [x y])))

(deftest a-kind-has-a-merge-function
  (let [f #(:kind/merge (one % :kinds {:change/id c1 :kind/name :tickets})), s (does s1 c1 (merges-by sum-of-votes))]
    (is (= sum-of-votes (f s)) "as it is written")
    (is (= ticket (:kind/attributes (one s :kinds {:change/id c1 :kind/name :tickets}))))
    (is (= "(fn [b o t] {:ticket/votes 1})" (f (does s c1 (merges-by '(fn [b o t] {:ticket/votes 1}))))) "or a form")
    (is (= sum-of-votes (f (does s c1 (redeclares :tickets (assoc ticket :ticket/due {:type :inst}))))))
    (is (= (graphs/at s1 c1) (graphs/at (does s c1 (merges-by nil)) c1)))
    (is (m/validate (schema/schema ::schema/kind) (one s :kinds {:change/id c1 :kind/name :tickets})))
    (refused #"Not a function that may be here" (does s1 c1 (merges-by "(fn [b o t] (slurp \"x\"))")))
    (refused #"Not a function of 3" (does s1 c1 (merges-by "(fn [b] b)")))))

(deftest merged-by-the-kinds-function
  (let [votes (fn [n & [more]] (writes :tickets id (merge {:ticket/votes n} more)))
        title #(writes :tickets id {:ticket/title %})
        [e] (conflicts (merge-by "(fn [b o t] (/ 1 0))" [(votes 2)] [(votes 3 {:ticket/state :closed})]))]
    (testing "what it says is so, the rest is merged as without it"
      (let [m (merge-by sum-of-votes [(votes 2 {:ticket/title "a"})] [(votes 3 {:ticket/title "b" :ticket/state :closed})])]
        (is (= {:ticket/title "a" :ticket/state :closed :ticket/votes 5} (the-ticket m)))
        (is (= [[:ticket/title]] (map (comp :entity/attributes :conflict/subject) (conflicts m))))))
    (testing "it may say all, and nil that there is none"
      (is (= [{:ticket/title "b"} []] ((juxt the-ticket conflicts) (merge-by "(fn [base ours theirs] (assoc theirs :ticket/votes nil :ticket/state nil))" [(title "a")] [(title "b")])))))
    (testing "not asked where one side alone wrote, or deleted"
      (is (= {:ticket/title "a" :ticket/state :open} (the-ticket (merge-by "(fn [b o t] {:ticket/votes 9})" [(title "a")] []))))
      (is (= {:ticket/title "a" :ticket/state :open} (the-ticket (merge-by "(fn [b o t] {:ticket/votes 9})" [(title "a")] [(writes :tickets id nil)])))))
    (testing "where it fails, what both wrote is a conflict that says why"
      (is (= ["Divide by zero" [:ticket/votes] #{2 3 nil}] [(:conflict/error e) (:entity/attributes (:conflict/subject e)) (set (map :ticket/votes (vals (:conflict/sides e))))]))
      (is (m/validate (schema/schema ::schema/conflict) e))
      (is (= [["Divide by zero" []]] (map (juxt :conflict/error (comp :entity/attributes :conflict/subject)) (conflicts (merge-by "(fn [b o t] (/ 1 0))" [(votes 2)] [(title "b")])))))
      (doseq [[re f] {#"no map" "(fn [b o t] 1)", #"no attribute of the kind" "(fn [b o t] {:ticket/colour 1})", #"Not a value" "(fn [b o t] {:ticket/votes \"1\"})"
                      #"which is required" "(fn [b o t] {:ticket/title nil})", #"changes the id" "(fn [b o t] {:ticket/id 1})", #"too much" "(fn [b o t] (loop [] (recur)))"}
              :let [m (merge-by f [(votes 2)] [(votes 3)])]]
        (is (= [{:ticket/title "Crash" :ticket/state :open :ticket/votes 2} 1] [(the-ticket m) (count (conflicts m))]))
        (is (re-find re (:conflict/error (first (conflicts m)))))))
    (testing "it is merged itself, and in conflict ours stands"
      (let [[f1 f2] (map #(str "(fn [b o t] {:ticket/votes " % "})") [1 2])
            [s z :as m] (merge-of [(merges-by f1) (votes 7)] [(merges-by f2) (votes 8)])
            [c :as cs] (conflicts m)
            how #(:kind/merge (one % :kinds {:change/id z :kind/name :tickets}))]
        (is (= [1 f1 1 [:kind/merge]] [(:ticket/votes (the-ticket m)) (how s) (count cs) (:entity/attributes (:conflict/subject c))]))
        (is (= (:conflicts (graphs/at s z)) (told (graphs/at s z))))
        (is (= f2 (how (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} {:conflict/take :theirs}])))))
        (is (= f1 (:kind/merge (let [[s z] (merge-of [(merges-by f1)] [(redeclares :tickets (assoc ticket :ticket/due {:type :inst}))])] (one s :kinds {:change/id z :kind/name :tickets})))))))))

;; ---------------------------------------------------------------------------
;; References

(def ^:private helper {:var/id (graphs/var-id g0 "a.util" "helper")})
(def ^:private util {:ns/id (graphs/ns-id g0 "a.util")})
(def ^:private linked
  (assoc ticket :ticket/about {:type [:ref :var/id :ns/id] :many? true} :ticket/blocks {:type [:ref :ticket/id]}))
(def ^:private linking
  "A ticket about code, and one that blocks it."
  (let [[s c] (graphs/change s1 [c1] (redeclares :tickets linked) (writes :tickets id {:ticket/about [util helper]})
                             (creates :tickets {:ticket/id id2 :ticket/title "First" :ticket/blocks {:ticket/id id}}))]
    [s c]))
(def ^:private s2 (first linking))
(def ^:private c2 (second linking))
(defn- ticket-in [s c id] (one s :tickets {:change/id c :ticket/id id}))
(defn- mentioned [s c q] (some->> (one s :mentions (assoc q :change/id c)) (map (juxt :mention/kind :mention/attributes (comp :ticket/title :mention/entity)))))
(defn- deletes-helper [c] [:definitions {:change/id c :definition/id (graphs/unit-id g0 "a.util" "helper")} nil])

(deftest an-entity-refers
  (is (= #{helper util} (set (:ticket/about (ticket-in s2 c2 id)))))
  (is (= {:ticket/id id} (:ticket/blocks (ticket-in s2 c2 id2))))
  (testing "and is found from the other end"
    (is (= [[:tickets [:ticket/about] "Crash"]] (mentioned s2 c2 helper) (mentioned s2 c2 util)))
    (is (= [[:tickets [:ticket/blocks] "First"]] (mentioned s2 c2 {:ticket/id id})))
    (is (= [] (mentioned s2 c2 {:ticket/id id2})))
    (is (nil? (mentioned s2 c2 {:var/id id})) "nothing is known by that")
    (is (nil? (mentioned s2 c2 {})))
    (is (= c2 (:change/id (:mention/entity (first (one s2 :mentions (assoc helper :change/id c2)))))))
    (is (every? #(m/validate (schema/schema ::schema/mention) %) (one s2 :mentions (assoc helper :change/id c2))))
    (is (= [[id] [id2] [id]] (for [q [{:ticket/about helper} {:ticket/blocks {:ticket/id id}} {:ticket/labels "ui"}]]
                               (map :ticket/id (one s2 :tickets (assoc q :change/id c2)))))))
  (testing "a temporary id does"
    (let [[s ids] (graphs/does s2 [[:tickets nil {:change/id c2 :ticket/id :a :ticket/title "A"}]
                                   [:tickets nil {:change/id c2 :ticket/id :b :ticket/title "B" :ticket/blocks {:ticket/id :a}}]])]
      (is (= {:ticket/id (:a ids)} (:ticket/blocks (ticket-in s c2 (:b ids)))))))
  (testing "to the thing, whatever it is called"
    (is (= (ticket-in s2 c2 id) (ticket-in (does s2 c2 (fn [c] [:vars (assoc helper :change/id c) {:var/name "aid"}])) c2 id)))))

(deftest what-is-referred-to-is-there
  (doseq [[re edit] [[#"to refer to" (writes :tickets id {:ticket/about [{:var/id id}]})]
                     [#"to refer to" (writes :tickets id {:ticket/blocks {:ticket/id #uuid "00000000-0000-0000-0000-000000000009"}})]
                     [#"to refer to" (writes :tickets id {:ticket/about [{:var/id (graphs/var-id g0 "clojure.core" "inc")}]})]
                     [#"Not a value of :ticket/blocks" (writes :tickets id {:ticket/blocks helper})]
                     [#"Not a value of :ticket/blocks" (writes :tickets id {:ticket/blocks id2})]
                     [#"cannot be required" (redeclares :tickets (assoc-in linked [:ticket/blocks :required?] true))]
                     [#"No type" (redeclares :tickets (assoc-in linked [:ticket/blocks :type] [:ref]))]
                     [#"No type" (redeclares :tickets (assoc-in linked [:ticket/blocks :type] [:ref :file/path]))]
                     [#"Not a way to merge" (redeclares :tickets (assoc-in linked [:ticket/blocks :merge] [:furthest :ticket/id]))]]]
    (is (re-find re (str (refusal #(does s2 c2 edit)))) (str re)))
  (testing "deleted, it falls out, and the diff says so"
    (let [[s c] (graphs/change s2 [c2] deletes-helper)]
      (is (= [util] (:ticket/about (ticket-in s c id))))
      (is (= #{[:vars :removed] [:definitions :removed] [:tickets :changed]}
             (set (map (juxt :diff/collection :diff/status) (remove (comp #{:namespaces :files} :diff/collection) (:diff/entries (one s :diffs {:change/id c})))))))
      (is (= [util helper] (sort-by (comp str first) (:ticket/about (ticket-in s c2 id)))) "but not where it was"))
    (let [s (does s2 c2 (writes :tickets id nil))]
      (is (= {:change/id c2 :ticket/id id2 :ticket/title "First"} (ticket-in s c2 id2)))))
  (testing "none dangles in what comes from elsewhere"
    (let [g (graphs/at s2 c2)]
      (is (nil? (kinds/check g nil)))
      (refused #"Dangling reference" (kinds/check (update g :vars dissoc (:var/id helper)) g)))))

(deftest references-are-merged
  (let [merge2 (fn [a b] (let [[s x] (apply graphs/change s2 [c2] a), [s y] (apply graphs/change s [c2] b)] (graphs/change s [x y])))
        about (fn [[s z] id] (set (:ticket/about (ticket-in s z id))))]
    (is (= #{helper util} (about (merge2 [(writes :tickets id2 {:ticket/about [helper]})] [(writes :tickets id2 {:ticket/about [util]})]) id2)))
    (testing "what one side deleted, the other referring to it"
      (let [[s z :as m] (merge2 [deletes-helper] [(writes :tickets id2 {:ticket/about [helper util]})])]
        (is (= [#{util} #{util} []] [(about m id) (about m id2) (conflicts m)]))
        (is (nil? (kinds/check (graphs/at s z) nil)))))
    (testing "written differently, a conflict, whose side may be gone"
      (let [third (creates :tickets {:ticket/id :c :ticket/title "Third"})
            [s z :as m] (merge2 [(writes :tickets id2 {:ticket/blocks nil :ticket/title "x"}) third] [(writes :tickets id2 {:ticket/title "y"}) (writes :tickets id nil)])
            [c] (conflicts m)
            s (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} {:conflict/take :base}]))]
        (is (= "First" (:ticket/title (ticket-in s z id2))))
        (is (nil? (kinds/check (graphs/at s z) nil)))))
    (testing "what each side lets it refer to"
      (let [with #(redeclares :tickets (assoc-in linked [:ticket/blocks :type] (into [:ref :ticket/id] %)))
            [s z] (merge2 [(with [:var/id])] [(with [:ns/id])])]
        (is (= [:ref :ticket/id :var/id :ns/id] (get-in (one s :kinds {:change/id z :kind/name :tickets}) [:kind/attributes :ticket/blocks :type])))))))

(deftest references-are-stored-and-sent
  (let [g (graphs/at s2 c2), empty-one (things/read-back nil [])
        {:keys [loaded txs]} (things/made empty-one g)
        packed (things/pack empty-one loaded)]
    (is (= g (:graph loaded)))
    (is (some #(= :db.type/ref (:db/valueType %)) (filter #(= :ticket/about (:db/ident %)) (apply concat txs))))
    (is (= g (:graph (:loaded (things/unpacked empty-one packed (things/id-of-sum (:sum loaded)))))))))

;; ---------------------------------------------------------------------------
;; In a directory

(def ^:private tickets-file "clodolt/tickets.edn")
(defn- file-in [d] (get-in d [:files tickets-file :text]))
(defn- typing "Directory value `d` with `f` done to the file of the tickets." [d f] (update-in d [:files tickets-file :text] f))
(defn- without-comments [text] (str/join "\n" (remove #(str/starts-with? (str/triml %) ";;") (str/split-lines text))))

(def ^:private noted
  "Tickets with all there may be of them."
  (let [[s c] (graphs/change s2 [c2] (merges-by sum-of-votes)
                             (redeclares :tickets (assoc linked :ticket/due {:type :inst} :ticket/cost {:type :double}))
                             (writes :tickets id {:ticket/title "Say \"no\"\nto \\ it" :ticket/due #inst "2027-01-02T03:04:05.678Z" :ticket/cost 2}))]
    [s c (graphs/shown graphs/empty-directory s c)]))

(deftest a-kind-is-a-file
  (let [[s c d] noted, g (graphs/at s c), of #(select-keys % [:kinds :entities])]
    (is (= (str "{:kind/name :tickets\n :kind/attributes\n {:ticket/about {:type [:ref :var/id :ns/id] :many? true}\n  :ticket/title {:type :string :required? true}}\n"
                " :entities\n [{:ticket/id #uuid \"00000000-0000-0000-0000-000000000001\"\n   :ticket/about [a.util a.util/helper]\n   :ticket/title \"Crash\"}\n\n"
                "  {:ticket/id #uuid \"00000000-0000-0000-0000-000000000002\"\n   :ticket/title \"First\"}]}")
           (without-comments (get (kinds/texts (assoc g :kinds {:tickets {:name :tickets :attributes (select-keys linked [:ticket/title :ticket/about])}}
                                                      :entities {:tickets {id2 {:ticket/id id2 :ticket/title "First"}
                                                                           id {:ticket/id id :ticket/title "Crash" :ticket/about #{util helper}}}}) str) tickets-file))))
    (testing "a view is what it shows, however it is laid out"
      (is (= [] (graphs/typed d) (graphs/typed (typing d #(str/replace % "\n   :ticket/" "   ,\n\n:ticket/")))))
      (is (contains? (layout/paths-of g) tickets-file)))
    (testing "in another project it says the same, its code by name"
      (let [there (:graph (layout/read-in graphs/known (:files d) {}))
            plain (fn [g] (without-comments (get (kinds/texts g str) tickets-file)))]
        (is (= (:kinds g) (:kinds there)))
        (is (= (plain g) (plain there)))
        (is (nil? (kinds/check there nil)))
        (is (not= (of g) (of there)) "whose ids are its own")))))

(deftest a-kind-is-edited-as-a-file
  (let [[s c d] noted
        synced (fn [d] (first (graphs/does s (graphs/typed d))))
        the (fn [s id] (ticket-in s c id))
        edit (fn [a b] (synced (typing d #(let [t (str/replace-first % a b)] (assert (not= t %) a) t))))]
    (is (= "Second" (:ticket/title (the (edit "\"First\"" "\"Second\"") id2))))
    (is (= (:ticket/about (the s id)) (:ticket/about (the (edit "\"First\"" "\"Second\"") id))))
    (testing "one without an id is new, once"
      (let [s2 (edit ":entities\n [" ":entities\n [{:ticket/title \"By hand\" :ticket/about [a.util/helper]}\n")
            [new :as all] (remove (comp #{id id2} :ticket/id) (tickets s2 c))
            g (graphs/at s2 c), text (:text ((layout/files-of g any? {}) tickets-file))
            again (kinds/read-back (dissoc g :kinds :entities) g {:tickets (str/replace text (re-pattern (str ":ticket/id #uuid \"" (:ticket/id new) "\"")) "")})]
        (is (= [["By hand" [helper]]] (map (juxt :ticket/title :ticket/about) all)))
        (is (= (:entities g) (:entities again)))))
    (testing "deleted there, deleted, and so is what refers to it"
      (let [s (synced (typing d #(str/replace % #"(?s)\[\{:ticket/id.*?\}\n\n  " "[")))]
        (is (= [{:ticket/id id2 :ticket/title "First"}] (tickets s c))))
      (is (= {} (select-keys (graphs/at (synced (update d :files dissoc tickets-file)) c) [:kinds :entities])) "no file, no kind"))
    (testing "a reference goes along with a rename, of the code or of both"
      (let [code #(assoc-in % [:files "src/a/util.clj" :text] "(ns a.util)\n\n(defn aid [x] (inc x))\n")]
        (doseq [d [(code d) (typing (code d) #(str/replace % "a.util/helper" "a.util/aid"))], :let [s (synced d)]]
          (is (= (graphs/var-id (graphs/at s c) "a.util" "aid") (some :var/id (:ticket/about (the s id)))))))
      (is (= [util] (:ticket/about (the (synced (assoc-in d [:files "src/a/util.clj" :text] "(ns a.util)\n\n(defn other [y] [y y])\n")) id))) "gone, it is out"))
    (testing "the kind changes there too"
      (is (= {:type :int} (get-in (one (edit ":ticket/votes {:type :int}" ":ticket/votes {:type :int}\n :ticket/size {:type :int}") :kinds {:change/id c :kind/name :tickets})
                                  [:kind/attributes :ticket/size]))))
    (doseq [[says a b] [[#"does not read" "{:kind/name" "{{:kind/name"] [#"is a map with :kind/name" ":kind/name :tickets" ":kind/name :bugs"] [#"no :all in a kind" ":entities" ":all"]
                        [#"nothing of the project's" "a.util/helper" "a.util/nothing"] [#"nothing of the project's" "a.util/helper" "clojure.core/inc"]
                        [#"which is not there" "{:ticket/id #uuid \"00000000-0000-0000-0000-000000000001\"}" "{:ticket/id #uuid \"00000000-0000-0000-0000-000000000007\"}"]
                        [#"Not a value of :ticket/cost" "2.0" "\"2\""] [#"two of :tickets are" "000000000002" "000000000001"] [#"No type" ":type :int" ":type :many"]]]
      (is (re-find says (str (refusal #(edit a b)))) (str says)))
    (testing "what only looks like one is data of the project's"
      (let [g (graphs/graph {"clodolt/tickets.edn" "{:a 1}\n"})]
        (is (nil? (:kinds g)))
        (refused #"where a directory has the kind" (kinds/check (kinds/with-kinds g {:tickets {:name :tickets :attributes ticket}} nil) nil))))))

(deftest conflicts-are-in-the-file
  (let [title #(writes :tickets id {:ticket/title %})
        [s z :as m] (merge-of (into [(title "a")] (with-kind (assoc ticket :ticket/votes {:type :string})))
                              (into [(title "b")] (with-kind (assoc ticket :ticket/votes {:type :double}))))
        d (graphs/shown graphs/empty-directory s z)
        resolved (fn [d] (map :conflict/kind (conflicts [(first (graphs/does s (graphs/typed d))) z])))
        without (fn [re] (typing d (fn [t] (str/join "\n" (remove #(re-find re %) (str/split-lines t))))))]
    (is (= #{:kind :entity} (set (map :conflict/kind (conflicts m)))))
    (is (re-find #"(?m)^  ;; .*:ticket/title written on both sides, this is as on .*; on .*: \{:ticket/title \"b\"\}; delete" (file-in d)))
    (is (= [] (graphs/typed d)))
    (is (= [:entity] (resolved (without #"^;; .*:ticket/votes written on both"))))
    (is (= [] (resolved (typing d without-comments))))))

(deftest merged-into-what-the-change-became
  (let [[s c d] noted
        s (does s c (writes :tickets id2 {:ticket/votes 3}))
        s (first (graphs/does s (graphs/typed (typing d #(str/replace % "\"First\"" "\"Second\"")))))]
    (is (= {:ticket/title "Second" :ticket/votes 3} (select-keys (ticket-in s c id2) [:ticket/title :ticket/votes])))))

(deftest all-of-any-kind
  (is (= #{id id2} (set (map :ticket/id (one s2 :entities {:change/id c2})))))
  (is (= [] (one s2 :entities {:change/id (:change (changes/commit s2 (graphs/commit-of s2 "main")))}))))

(deftest a-sync-tells-what-it-wrote
  (let [[_ _ d] noted
        told (fn [d] (:besides (:report (checkout/synced graphs/known d {}))))]
    (is (= {} (told d)))
    (is (= {:tickets {:changed 1 :added 1} :kinds {:changed 1} :assets {:added 1}}
           (told (-> (typing d #(-> % (str/replace "\"First\"" "\"Second\"") (str/replace ":entities\n [" ":entities\n [{:ticket/title \"New\"}\n")
                                    (str/replace ":ticket/votes {:type :int}" ":ticket/votes {:type :double}")))
                     (assoc-in [:files "notes"] {:content (.getBytes "x") :executable? false})))))
    (is (= {:tickets {:removed 2} :kinds {:removed 1}} (told (update d :files dissoc tickets-file))))))

;; ---------------------------------------------------------------------------
;; Text that names code

(def ^:private noting
  "A ticket whose text names a function twice, and what is none."
  (let [[s c] (graphs/change s2 [c2] (redeclares :tickets (assoc linked :ticket/text {:type :text}))
                             (writes :tickets id {:ticket/text "`util/helper` is `a.util/helper`,\nin `a.util`; `helper`, `util/none`"}))]
    [s c (graphs/shown graphs/empty-directory s c)]))
(def ^:private s3 (first noting))
(def ^:private c3 (second noting))
(defn- said "The text of a ticket as one reads it." [s c id] (let [t (:ticket/text (ticket-in s c id))] (if (vector? t) (apply str (map #(:name % %) t)) t)))
(defn- renames-helper [c] [:vars (assoc helper :change/id c) {:var/name "aid"}])

(deftest a-text-names-code
  (is (= ["`" (assoc helper :short 1 :name "util/helper") "` is `" (assoc helper :name "a.util/helper") "`,\nin `" (assoc util :name "a.util") "`; `helper`, `util/none`"]
         (:ticket/text (ticket-in s3 c3 id))))
  (is (= "`util/none`" (:ticket/text (ticket-in (does s3 c3 (writes :tickets id {:ticket/text "`util/none`"})) c3 id))) "one without is a string")
  (testing "and is found from there"
    (is (= [[:tickets [:ticket/about :ticket/text] "Crash"]] (mentioned s3 c3 helper)))
    (is (= [[:tickets [:ticket/text] "First"]] (mentioned (does s3 c3 (writes :tickets id nil) (writes :tickets id2 {:ticket/text "`util/helper`"})) c3 helper))))
  (testing "a rename reaches it, of a namespace too"
    (is (= "`util/aid` is `a.util/aid`,\nin `a.util`; `helper`, `util/none`" (said (does s3 c3 renames-helper) c3 id)))
    (is (= "`tool/helper` is `b.tool/helper`,\nin `b.tool`; `helper`, `util/none`"
           (said (does s3 c3 (fn [c] [:namespaces (assoc util :change/id c) {:ns/name "b.tool"}])) c3 id))))
  (testing "code is deleted, its name stays: the one it had last"
    (let [[s c] (graphs/change (does s3 c3 renames-helper) [c3] deletes-helper)]
      (is (= ["`util/aid` is `a.util/aid`,\nin `" (assoc util :name "a.util") "`; `helper`, `util/none`"] (:ticket/text (ticket-in s c id))))
      (is (nil? (kinds/check (graphs/at s c) nil)))))
  (testing "what was read can be written, changed, and what the names in it are is looked up"
    (let [t (:ticket/text (ticket-in s3 c3 id))
          s (does s3 c3 (writes :tickets id {:ticket/text (conj t " and `util/helper`")}))]
      (is (= (graphs/at s3 c3) (graphs/at (does s3 c3 (writes :tickets id {:ticket/text t})) c3)))
      (is (= (assoc helper :short 1 :name "util/helper") (nth (:ticket/text (ticket-in s c3 id)) 7)))))
  (testing "a name that something has only later is a link once it is read again"
    (let [s (does s3 c3 (fn [c] [:vars (assoc helper :change/id c) {:var/name "none"}]))
          g (graphs/at s c3), again (layout/reread (constantly graphs/known) g)]
      (is (= [3 4] (map #(count (filter map? (get-in % [:entities :tickets id :ticket/text]))) [g again])))
      (is (= (update g :entities dissoc :tickets) (update again :entities dissoc :tickets)))))
  (doseq [[re edit] [[#"Not a value of :ticket/text" (writes :tickets id {:ticket/text 1})]
                     [#"Not a value of :ticket/text" (writes :tickets id {:ticket/text ["see " helper]})]
                     [#"to refer to" (writes :tickets id {:ticket/text ["`" {:var/id id} "`"]})]
                     [#"is one text" (redeclares :tickets (assoc linked :ticket/text {:type :text :many? true}))]]]
    (is (re-find re (str (refusal #(does s3 c3 edit)))) (str re))))

(deftest a-text-is-merged
  (let [merge3 (fn [a b] (let [[s x] (apply graphs/change s3 [c3] a), [s y] (apply graphs/change s [c3] b)] (graphs/change s [x y])))]
    (testing "a rename there, a text here"
      (let [[s z :as m] (merge3 [renames-helper] [(writes :tickets id2 {:ticket/text "As `util/helper`"})])]
        (is (= ["As `util/aid`" []] [(said s z id2) (conflicts m)]))))
    (testing "deleted there, named here"
      (let [[s z :as m] (merge3 [deletes-helper] [(writes :tickets id2 {:ticket/text "As `util/helper`"})])]
        (is (= ["As `util/helper`" []] [(:ticket/text (ticket-in s z id2)) (conflicts m)]))))
    (testing "written on both sides, other paragraphs of it"
      (let [[s c] (graphs/change s3 [c3] (writes :tickets id2 {:ticket/text "It fails.\n\n- `util/helper`\n"}))
            [s x] (graphs/change s [c] renames-helper (writes :tickets id2 {:ticket/text "It fails on nil.\n\n- `util/aid`\n"}))
            [s y] (graphs/change s [c] (writes :tickets id2 {:ticket/text "It fails.\n\n- `util/helper`\n- `a.util`\n"}))
            [s z :as m] (graphs/change s [x y])]
        (is (= ["It fails on nil.\n\n- `util/aid`\n- `a.util`\n" []] [(said s z id2) (conflicts m)]))))
    (testing "written on both sides, one naming what the other deleted"
      (let [[s z :as m] (merge3 [deletes-helper (writes :tickets id2 {:ticket/text "ours, `a.util`"})] [(writes :tickets id2 {:ticket/text "theirs, `util/helper`"})])
            [c :as cs] (conflicts m), g (graphs/at s z)
            d (graphs/shown graphs/empty-directory s z)]
        (is (= [[:ticket/text]] (map (comp :entity/attributes :conflict/subject) cs)))
        (is (= "theirs, `util/helper`" (get-in c [:conflict/sides :theirs :ticket/text])))
        (is (= (map :detail (vals (:conflicts g))) (map :detail (vals (:conflicts (unshape/graph (shape/entities z g)))))))
        (is (re-find #"on .*: \{:ticket/text \"theirs, `util/helper`\"\}; delete" (file-in d)))
        (is (= [] (graphs/typed d)))
        (let [s (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} {:conflict/take :theirs}]))]
          (is (= "theirs, `util/helper`" (:ticket/text (ticket-in s z id2))))
          (is (nil? (kinds/check (graphs/at s z) nil))))))))

(deftest a-text-is-stored-and-sent
  (let [g (graphs/at s3 c3), empty-one (things/read-back nil [])
        {:keys [loaded]} (things/made empty-one g)
        packed (things/pack empty-one loaded)]
    (is (= g (:graph loaded)))
    (is (= g (:graph (:loaded (things/unpacked empty-one packed (things/id-of-sum (:sum loaded)))))))
    (is (= (select-keys g [:kinds :entities]) (select-keys (unshape/graph (shape/entities c3 g)) [:kinds :entities])))
    (is (every? #(m/validate (schema/schema ::schema/own) %) (one s3 :tickets {:change/id c3})))))

(deftest a-text-is-in-the-file
  (let [[s c d] noting
        synced (fn [d] (first (graphs/does s (graphs/typed d))))
        code #(assoc-in % [:files "src/a/util.clj" :text] %2), renamed "(ns a.util)\n\n(defn aid [x] (inc x))\n"
        edit (fn [d a b] (typing d #(let [t (str/replace-first % a b)] (assert (not= t %) a) t)))]
    (is (str/includes? (file-in d) ":ticket/text \"`util/helper` is `a.util/helper`,\nin `a.util`; `helper`, `util/none`\""))
    (is (= [] (graphs/typed d)))
    (testing "renamed in the code only, or there too, or with the text edited"
      (doseq [[d t] [[(code d renamed) "`util/aid` is `a.util/aid`,\nin `a.util`; `helper`, `util/none`"]
                     [(edit (code d renamed) "`util/helper`" "`util/aid`") "`util/aid` is `a.util/aid`,\nin `a.util`; `helper`, `util/none`"]
                     [(edit (code d renamed) "` is `" "` was `") "`util/aid` was `a.util/aid`,\nin `a.util`; `helper`, `util/none`"]]
              :let [s (synced d)]]
        (is (= [t 3] [(said s c id) (count (filter map? (:ticket/text (ticket-in s c id))))]))))
    (testing "a new name in it"
      (is (= [helper] (map #(dissoc % :name) (filter map? (:ticket/text (ticket-in (synced (edit d ":ticket/title \"First\"" ":ticket/title \"First\"\n :ticket/text \"`a.util/helper` `a/b`\"")) c id2)))))))
    (testing "gone, its name stays"
      (is (= ["`util/helper` is `a.util/helper`,\nin `" (assoc util :name "a.util") "`; `helper`, `util/none`"]
             (:ticket/text (ticket-in (synced (code d "(ns a.util)\n\n(defn other [y] [y y])\n")) c id)))))
    (testing "in another project it names that one's code"
      (let [there (:graph (layout/read-in graphs/known (:files d) {})), var-id (graphs/var-id there "a.util" "helper")]
        (is (= [{:var/id var-id :short 1} {:var/id var-id}] (filter :var/id (get-in there [:entities :tickets id :ticket/text]))))))))

;; ---------------------------------------------------------------------------
;; Values whose order counts

(def ^:private id3 #uuid "00000000-0000-0000-0000-000000000003")
(def ^:private listing
  "A ticket with steps, and one that says which come first."
  (let [[s c] (graphs/change s2 [c2] (redeclares :tickets (assoc linked :ticket/steps {:type :string :many? true :ordered? true}
                                                                        :ticket/order {:type [:ref :ticket/id :var/id] :many? true :ordered? true}))
                             (creates :tickets {:ticket/id id3 :ticket/title "Third"})
                             (writes :tickets id {:ticket/steps ["wake" "eat" "code"] :ticket/order [{:ticket/id id3} helper {:ticket/id id2}]}))]
    [s c (graphs/shown graphs/empty-directory s c)]))
(def ^:private s4 (first listing))
(def ^:private c4 (second listing))
(defn- steps [s c] (:ticket/steps (ticket-in s c id)))

(deftest values-in-order
  (is (= ["wake" "eat" "code"] (steps s4 c4)))
  (is (= [{:ticket/id id3} helper {:ticket/id id2}] (:ticket/order (ticket-in s4 c4 id))))
  (is (= ["code" "eat"] (steps (does s4 c4 (writes :tickets id {:ticket/steps ["code" "eat" "code"]})) c4)) "each once")
  (is (nil? (steps (does s4 c4 (writes :tickets id {:ticket/steps []})) c4)))
  (is (= [id] (map :ticket/id (one s4 :tickets {:change/id c4 :ticket/steps "eat"}))))
  (is (= [[:tickets [:ticket/order] "Crash"]] (mentioned s4 c4 {:ticket/id id3})))
  (testing "one that is gone is out, the others stay as they were"
    (is (= [helper {:ticket/id id2}] (:ticket/order (ticket-in (does s4 c4 (writes :tickets id3 nil)) c4 id))))
    (is (= [{:ticket/id id3} {:ticket/id id2}] (:ticket/order (ticket-in (does s4 c4 deletes-helper) c4 id)))))
  (testing "kept, sent, and told"
    (let [g (graphs/at s4 c4), {:keys [loaded]} (things/made (things/read-back nil []) g)]
      (is (= g (:graph loaded)))
      (is (= (:entities g) (:entities (unshape/graph (shape/entities c4 g)))))))
  (doseq [[re edit] [[#":ordered\? is of :many\?" (redeclares :tickets (assoc linked :ticket/steps {:type :string :ordered? true}))]
                     [#"would not be as it is" (redeclares :tickets (assoc-in linked [:ticket/labels :ordered?] true))]
                     [#"to refer to" (writes :tickets id {:ticket/order [{:ticket/id #uuid "00000000-0000-0000-0000-000000000009"}]})]]]
    (is (re-find re (str (refusal #(does s2 c2 edit) ) (refusal #(does s4 c4 edit)))) (str re))))

(deftest values-in-order-are-merged
  (let [says #(writes :tickets id {:ticket/steps %})
        merge4 (fn [a b] (let [[s x] (graphs/change s4 [c4] (says a)), [s y] (graphs/change s [c4] (says b))] (graphs/change s [x y])))]
    (let [[s z :as m] (merge4 ["wake" "wash" "eat" "code"] ["code" "wake" "eat" "sleep"])]
      (is (= [["code" "wake" "wash" "eat" "sleep"] []] [(steps s z) (conflicts m)])))
    (testing "one moved to two places"
      (let [[s z :as m] (merge4 ["code" "wake" "eat"] ["wake" "code" "eat" "sleep"])
            [c :as cs] (conflicts m), g (graphs/at s z)]
        (is (= [["code" "wake" "eat" "sleep"] [[:ticket/steps]]] [(steps s z) (map (comp :entity/attributes :conflict/subject) cs)]))
        (is (= (map :detail (vals (:conflicts g))) (map :detail (vals (:conflicts (unshape/graph (shape/entities z g)))))))
        (is (re-find #"on .*: \{:ticket/steps \[\"wake\" \"code\" \"eat\" \"sleep\"\]\}; delete" (file-in (graphs/shown graphs/empty-directory s z))))
        (is (= ["wake" "code" "eat" "sleep"] (steps (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id c)} {:conflict/take :theirs}])) z)))))
    (testing "in order on one side only, or no list there"
      (let [with #(redeclares :tickets (assoc linked :ticket/steps %))
            [s0* c0*] (graphs/change s2 [c2] (with {:type :string :many? true}) (says ["b" "a"]))
            [s x] (graphs/change s0* [c0*] (says nil) (with {:type :string :many? true :ordered? true}) (says ["b" "a"]))
            [s y] (graphs/change s [c0*] (writes :tickets id2 {:ticket/steps ["d" "c"]}))
            [s z] (graphs/change s [x y])]
        (is (= [["b" "a"] ["c" "d"]] [(steps s z) (:ticket/steps (ticket-in s z id2))]))
        (is (nil? (kinds/check (graphs/at s z) nil)))))))

(deftest values-in-order-are-in-the-file
  (let [[s c d] listing
        synced (fn [d] (first (graphs/does s (graphs/typed d))))]
    (is (str/includes? (file-in d) ":ticket/steps {:type :string :many? true :ordered? true}"))
    (is (str/includes? (file-in d) (str ":ticket/order [{:ticket/id #uuid \"" id3 "\"} a.util/helper {:ticket/id #uuid \"" id2 "\"}]")))
    (is (= [] (graphs/typed d)))
    (is (= ["eat" "wake" "code"] (steps (synced (typing d #(str/replace % "\"wake\" \"eat\"" "\"eat\" \"wake\""))) c)))))

;; ---------------------------------------------------------------------------
;; Values that are data

(def ^:private with-data (assoc linked :ticket/learnt {:type :data}))
(def ^:private learnt {:owner "a.util" :checks [{:expr "(helper 1)" :is "2"} {:expr "(helper\n  nil)" :throws true}] :seen #{1 :a} "none" nil})
(def ^:private knowing (graphs/change s2 [c2] (redeclares :tickets with-data) (writes :tickets id {:ticket/learnt learnt})))
(defn- learns [v] (writes :tickets id {:ticket/learnt v}))
(defn- learnt-in [s c] (:ticket/learnt (ticket-in s c id)))

(deftest an-attribute-has-data
  (let [[s c] knowing, of (fn [v] (learnt-in (does s c (learns v)) c))]
    (is (= learnt (learnt-in s c)))
    (doseq [v [{} [] #{} false "text" [{:a 1}] #{[1]} {:var/id helper} {:ticket/id id} [{:var/id helper}] {:edn 1} {:var/id :v :name :n} {:a {:ticket/id :t}}]]
      (is (= [v v] [(of v) (of (of v))]) (pr-str v)))
    (is (= [1 [2]] (of '(1 (2)))))
    (is (nil? (of nil)) "nil takes it out")
    (testing "what is no data is refused, by its place"
      (is (re-find #"Not data in :ticket/learnt, at \[:checks 1\]: clojure.lang.Ratio, 1/2" (refusal #(of {:checks [1 1/2]})))))
    (is (re-find #"is one value" (refusal #(does s c (redeclares :tickets (assoc with-data :ticket/learnt {:type :data :many? true}))))))
    (testing "it is found by all of it, not by what is in it"
      (let [s (does s c (learns ["a" "b"])), found (fn [v] (map :ticket/id (one s :tickets {:change/id c :ticket/learnt v})))]
        (is (= [[id] []] [(found ["a" "b"]) (found "a")]))))
    (testing "what looks like a reference in it is none"
      (let [s (does s c (writes :tickets id {:ticket/about []}) (learns {:var/id helper}))]
        (is (= [] (kinds/mentions (graphs/at s c) helper)))))))

(deftest a-string-becomes-data
  (let [[s c] (graphs/change s2 [c2] (redeclares :tickets (assoc linked :ticket/learnt {:type :string})) (learns "{:a 1}"))
        s (does s c (redeclares :tickets with-data))]
    (is (= "{:a 1}" (learnt-in s c)) "as the string it is")
    (is (= {:a 1} (learnt-in (does s c (learns {:a 1})) c)))
    (is (re-find #"Not a value of :ticket/learnt, :string" (refusal #(does (does s c (learns {:a 1})) c (redeclares :tickets (assoc linked :ticket/learnt {:type :string}))))))
    (testing "in a database too, which has text for both"
      (let [[was is] (map #(graphs/at % c) [s (does s c (learns [1]))])
            stored (:loaded (things/made (things/read-back nil []) was))]
        (is (= is (:graph (:loaded (things/made stored is)))))))))

(deftest data-is-stored-and-sent
  (let [[s c] knowing, g (graphs/at s c), empty-one (things/read-back nil []), {:keys [loaded]} (things/made empty-one g)]
    (is (= g (:graph loaded)))
    (is (= g (:graph (:loaded (things/unpacked empty-one (things/pack empty-one loaded) (things/id-of-sum (:sum loaded)))))))
    (is (= (:entities g) (:entities (unshape/graph (shape/entities c g)))))))

(deftest data-both-sides-wrote
  (let [[s c] knowing
        both (fn [a b] (let [[s x] (graphs/change s [c] (learns a)), [s y] (graphs/change s [c] (learns b))] (graphs/change s [x y])))
        in-first (fn [k v] (assoc-in learnt [:checks 0 k] v))
        took (fn [[s z] side] (learnt-in (does s z (fn [z] [:conflicts {:change/id z :conflict/id (:conflict/id (first (conflicts [s z])))} {:conflict/take side}])) z))]
    (testing "what is of different parts of it is all there"
      (let [[s z :as m] (both (update learnt :checks conj {:expr "3"}) (-> (in-first :is "4") (dissoc :owner)))]
        (is (= [(-> (in-first :is "4") (dissoc :owner) (update :checks conj {:expr "3"})) []] [(learnt-in s z) (conflicts m)]))))
    (testing "of one part, that part is in conflict"
      (let [[s z :as m] (both (assoc (in-first :is "3") :new 1) (assoc (in-first :is "4") :newer 2))
            [k] (conflicts m), g (graphs/at s z), as (fn [is] (assoc (in-first :is is) :new 1 :newer 2))]
        (is (= [(as "3") [[:ticket/learnt :checks 0 :is]] [:ticket/learnt]]
               [(learnt-in s z) (:conflict/paths k) (:entity/attributes (:conflict/subject k))]))
        (is (m/validate (schema/schema ::schema/conflict) k))
        (is (= (:conflicts g) (told g)))
        (is (= [(as "3") (as "4") (as "2")] (map (partial took m) [:ours :theirs :base])) "a side is taken of that part alone")))
    (testing "one side took all of it out"
      (let [m (both nil (in-first :is "4"))]
        (is (= [[:ticket/learnt]] (:conflict/paths (first (conflicts m)))))
        (is (= [nil (in-first :is "4") learnt] (map (partial took m) [:ours :theirs :base])))))))

(deftest a-part-of-data-is-written
  (let [[s c] knowing, of (fn [v] (learnt-in (does s c (writes :tickets id v)) c))]
    (is (= (-> learnt (assoc-in [:checks 0 :is] "3") (dissoc :owner) (assoc :a {:b {:ticket/id :t}}))
           (of {[:ticket/learnt :checks 0 :is] "3" [:ticket/learnt :owner] nil [:ticket/learnt :a :b] {:ticket/id :t}})))
    (is (= [7] (of {[:ticket/learnt] [7]})) "the path of all of it")
    (testing "with what else is written, of one that had none"
      (let [s (does s c (writes :tickets id2 {[:ticket/learnt :runs] [1] :ticket/title "Two"}))]
        (is (= ["Two" {:runs [1]}] ((juxt :ticket/title :ticket/learnt) (ticket-in s c id2))))))
    (doseq [[re v] [[#"at \[:checks 5\]: a vector of 2" {[:ticket/learnt :checks 5] 1}] [#"no places" {[:ticket/learnt :seen 1] 2}]
                    [#"no parts" {[:ticket/learnt :owner :x] 2}] [#"no :data" {[:ticket/title 0] "x"}] [#"no :data" {[:ticket/lost 0] "x"}]
                    [#"written whole" {:ticket/learnt 1 [:ticket/learnt :a] 2}]
                    [#"which is written too" {[:ticket/learnt :a] 1 [:ticket/learnt :a :b] 2}]
                    [#"Not data in" {[:ticket/learnt :a] 1/2}]]]
      (is (re-find re (or (refusal #(of v)) "")) (pr-str v)))))

(deftest what-is-wanted-of-each
  (let [[s c] knowing, s (does s c (writes :tickets id2 {:ticket/title "Two"}))
        of (fn [only & [more]] (one s :tickets (merge {:change/id c :entity/only only} more)))]
    (is (= #{{:ticket/id id :ticket/title (:ticket/title (ticket-in s c id)) :ticket/learnt {:checks (:checks learnt)}} {:ticket/id id2 :ticket/title "Two"}}
           (set (of [:ticket/title [:ticket/learnt :checks]]))))
    (is (= {:ticket/id id :ticket/learnt {:checks {1 {:throws true}} "none" nil}} (of [[:ticket/learnt :checks 1 :throws] [:ticket/learnt "none"] [:ticket/learnt :lost]] {:ticket/id id})) "each at its path, nil too")
    (is (= {:ticket/id id :ticket/learnt learnt} (of [[:ticket/learnt :checks] :ticket/learnt] {:ticket/id id})) "a part comes with the whole")
    (is (= [{:ticket/id id2}] (of [] {:ticket/title "Two"})) "found by what is not asked for")
    (is (= {:ticket/id id :ticket/about (:ticket/about (ticket-in s c id))} (of [:ticket/id :ticket/about] {:ticket/id id})))
    (doseq [[re only] [[#"no attribute :ticket/lost" [:ticket/lost]] [#"no :data" [[:ticket/title 0]]] [#"says what is wanted" :ticket/title] [#"says what is wanted" [[]]]]]
      (is (re-find re (or (refusal #(of only)) "")) (pr-str only)))))

(deftest a-write-says-what-it-read
  (let [[s c] knowing
        after (fn [was v] (fn [c] [:tickets {:change/id c :ticket/id id :entity/was was} v]))
        why (fn [was] (try (does s c (writes :tickets id2 {:ticket/title "Two"}) (after was {[:ticket/learnt :owner] "b"})) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))
        now (ticket-in s c id)]
    (is (every? nil? (map why [{} {[:ticket/learnt :checks] (:checks learnt)} {:ticket/learnt learnt} (select-keys now [:ticket/title :ticket/about :ticket/learnt])
                               {[:ticket/learnt :runs] nil} {:ticket/blocks nil} {[:ticket/learnt :checks 1 :throws] true}])))
    (is (= #{:conflict} (set (map why [{[:ticket/learnt :checks] []} {:ticket/learnt nil} {:ticket/title "Other"} {:ticket/about []} {[:ticket/learnt :runs] 1}]))))
    (is (= #{:invalid-mutation} (set (map why [{[:ticket/title 1] "a"} {:ticket/lost 1} [1] {[] 1}]))))
    (testing "what an effect before it wrote is what it finds"
      (is (= "c" (:owner (learnt-in (does s c (after {[:ticket/learnt :owner] "a.util"} {[:ticket/learnt :owner] "b"}) (after {[:ticket/learnt :owner] "b"} {[:ticket/learnt :owner] "c"})) c)))))
    (testing "a deletion may say so too"
      (is (= [nil :conflict] (for [t [(:ticket/title now) "Other"]] (try (does s c (after {:ticket/title t} nil)) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))

(deftest data-is-in-the-file
  (let [[s c] knowing, d (graphs/shown graphs/empty-directory s c)
        synced (fn [d] (first (graphs/does s (graphs/typed d))))]
    (is (str/includes? (file-in d) (str ":ticket/learnt {\"none\" nil\n                   :checks [{:expr \"(helper 1)\", :is \"2\"}\n"
                                        "                            {:expr \"(helper\n  nil)\"\n                             :throws true}]")))
    (is (= [] (graphs/typed d)))
    (is (= (assoc learnt :owner 'a.b) (learnt-in (synced (typing d #(str/replace % ":owner \"a.util\"" ":owner a.b"))) c)) "a symbol there is a symbol")))
