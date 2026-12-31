(ns robertluo.clodolt.web.own-test
  "The pages of what a project declares: whatever its kinds are."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.own :as own]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]
            robertluo.clodolt.web.within))

(def ^:private a #uuid "0000000a-0000-0000-0000-000000000000")
(def ^:private b #uuid "0000000b-0000-0000-0000-000000000000")
(def ^:private v #uuid "0000000c-0000-0000-0000-000000000000")
(def ^:private n #uuid "0000000d-0000-0000-0000-000000000000")
(def ^:private kind
  {:kind/name :tickets
   :kind/attributes {:ticket/title {:type :string} :ticket/state {:type [:enum :open :closed]} :ticket/due {:type :inst}
                     :ticket/labels {:type :string :many? true} :ticket/about {:type [:ref :var/id :ns/id] :many? true} :ticket/after {:type [:ref :ticket/id]}}})
(def ^:private crash {:change/id "c1" :ticket/id a :ticket/title "Crash" :ticket/state :open :ticket/labels ["bug" "ui"] :ticket/about [{:var/id v} {:ns/id n}]})
(def ^:private slow {:change/id "c1" :ticket/id b :ticket/title "Slow" :ticket/after {:ticket/id a}})
(def ^:private answers
  {:schema {:schema [:map [:projects [:map [:t [:map [:changes [:map-of :any :any]]]]]]]}
   :log {'changes [] 'branches []}
   :change {'b {:change/id "c1" :change/parents []}}
   :code {'ns [{:ns/id n :ns/name "a.b" :ns/external? false}] 'vs [{:var/id v :var/ns n :var/name "f"}] 'fs []}
   :kinds {'ks [kind]} :own {'es [slow crash]}
   :mentions {'ms [{:mention/kind :tickets :mention/attributes [:ticket/after] :mention/entity slow}]}
   :history {'h [{:history/change "c1" :history/base nil :history/entries [{:diff/collection :tickets :diff/status :added :diff/new crash}]}]}
   :diff {'d {:diff/change "c1" :diff/base nil
              :diff/entries [{:diff/collection :kinds :diff/status :added :diff/new kind}
                             {:diff/collection :tickets :diff/status :changed :diff/old (assoc crash :ticket/state :closed) :diff/new crash}
                             {:diff/collection :tickets :diff/status :removed :diff/old {:ticket/id b :ticket/title "Gone"}}]}}})

(defn- at
  "The state at `path`, all that its page needs being here."
  ([path] (at path answers))
  ([path answers]
   (loop [s (state/navigate state/initial (route/parse path)), left 10]
     (let [ks (state/to-fetch s)]
       (if (or (empty? ks) (zero? left)) s (recur (reduce #(state/arrived %1 %2 (get answers (first %2) {})) s ks) (dec left)))))))
(defn- parts [s] (tree-seq coll? seq (views/page s)))
(defn- text [s] (str/join " " (filter string? (parts s))))
(defn- links [s] (set (keep :href (filter map? (parts s)))))

(deftest the-examples-hold
  (doseq [v (mapcat (comp vals ns-interns) '[robertluo.clodolt.web.own robertluo.clodolt.web.within]), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " (pr-str args)))))

(deftest what-it-is-called
  (is (= ["Crash" "0000000a" "b" "N"]
         [(own/title kind crash) (own/title kind {:ticket/id a}) (own/title {:kind/attributes {:x/z {:type :string} :x/a {:type :string}}} {:x/id a :x/z "z" :x/a "b"})
          (own/title {:kind/attributes {:x/a {:type :string} :x/name {:type :string}}} {:x/id a :x/a "a" :x/name "N"})])))

(deftest pages-of-a-kind
  (testing "its kinds are in the left pane, beside what is in the change"
    (is (contains? (links (at "/p/t/c/main/k/bugs")) "/p/t/c/main/k/tickets")))
  (testing "all of it"
    (let [s (at "/p/t/c/main/k/tickets")]
      (is (every? (partial str/includes? (text s)) ["Crash" "Slow" "bug" "ui" "open" "a.b/f" "title" "state"]))
      (is (every? (links s) [(str "/p/t/c/main/k/tickets/" a) "/p/t/c/main/v/a.b/f" "/p/t/c/main/ns/a.b"])))
    (is (str/includes? (text (at "/p/t/c/main/k/bugs")) "declares no such kind"))
    (is (str/includes? (text (at "/p/t/c/main/k/tickets" (assoc answers :own {}))) "None yet")))
  (testing "one, and what refers to it"
    (let [s (at (str "/p/t/c/main/k/tickets/" a))]
      (is (contains? (:data s) [:mentions "t" "c1" {:ticket/id a}]))
      (is (str/includes? (text s) "Referred to by"))
      (is (every? (links s) [(str "/p/t/c/main/k/tickets/" b) (str "/p/t/c/main/h/k/tickets/" a) "/p/t/c/main/v/a.b/f"])))
    (is (str/includes? (text (at (str "/p/t/c/main/k/tickets/" v))) "None of")))
  (testing "from a var too"
    (is (contains? (links (at "/p/t/c/main/v/a.b/f")) (str "/p/t/c/main/k/tickets/" b))))
  (testing "its history"
    (let [s (at (str "/p/t/c/main/h/k/tickets/" a))]
      (is (contains? (:data s) [:history "t" "c1" {:entity/id a} {:first 50}]))
      (is (every? (partial str/includes? (text s)) ["History of" "Crash" "added"])))))

(deftest what-a-change-did-to-them
  (let [t (text (at "/p/t/c/main"))]
    (is (not (str/includes? t "Nothing.")))
    (is (every? (partial str/includes? t) ["kind " "Crash" "Gone" "state" "closed" " → " "open"]))))

(deftest a-project-without-kinds-asks-for-no-more
  (let [s (at "/p/t/c/main/v/a.b/f" (assoc answers :kinds {}))]
    (is (not-any? (comp #{:own :mentions} first) (keys (:data s))))
    (is (not (str/includes? (text s) "Kinds")))))

(deftest a-text-links-to-code
  (let [text ["Not on `" {:var/id v :short 1 :name "b/f"} "`,\nof `" {:ns/id n :name "a.b"} "`"]
        noted (assoc slow :ticket/note text)
        here (-> answers (assoc-in [:kinds 'ks] [(assoc-in kind [:kind/attributes :ticket/note] {:type :text})]) (assoc :own {'es [noted crash]}))
        page (fn [path] (tree-seq coll? seq (views/page (at path here))))]
    (is (= ["Not on `b/f`," "one" ""] (map own/first-line [text "\none" ""])))
    (is (= [true false false false] (map own/text? [text "a" [{:var/id v}] ["a"]])))
    (is (= "Not on `b/f`," (own/title {:kind/attributes {:ticket/note {:type :text}}} noted)))
    (testing "on its page a name in it is a link, as it is written there"
      (let [p (page (str "/p/t/c/c1/k/tickets/" b))]
        (is (some #{[:code "b/f"]} p))
        (is (some #{"Not on `"} p))))
    (testing "in the table it is one line"
      (is (some #{[:td "Not on `b/f`,"]} (page "/p/t/c/c1/k/tickets"))))))

(deftest a-page-reads-as-its-file
  (let [pages {:kind/name :pages :kind/format {:notes ["*"]}
               :kind/attributes {:page/path {:type :string} :page/sections {:type [:ref :section/id] :many? true :ordered? true}}}
        sections {:kind/name :sections :kind/part-of :pages :kind/attributes {:section/title {:type :text} :section/text {:type :text} :section/level {:type :int}}}
        answers (assoc answers :kinds {'ks [pages sections]} :mentions {'ms []}
                       :own {'es [{:page/id a :page/path "docs/a.md" :page/sections [{:section/id b} {:section/id n}]}
                                  {:section/id b :section/level 0 :section/text "Before all"}
                                  {:section/id n :section/level 1 :section/title "Use" :section/text ["Calls `" {:var/id v :name "a.b/f"} "`"]}]})
        s (at (str "/p/t/c/main/k/pages/" a) answers)]
    (is (= :page/sections (own/parts pages)))
    (is (nil? (own/parts sections)))
    (is (re-find #"(?s)docs/a.md.*Before all.*Use.*Calls `.*a.b/f" (text s)) "in order, what it names being links")
    (is (some #(re-find #"/f$" %) (links s)))
    (is (some #(str/ends-with? % (str n)) (links s)) "each part is a page too")
    (let [t (text (at "/p/t/c/main/k/pages" answers))]
      (is (re-find #"docs/a.md" t))
      (is (re-find #"\b2\b" t) "of many parts, how many"))))

(deftest a-big-value-is-opened-in-parts
  (let [learnt (pr-str (array-map :owner "a.b" :evidence (vec (repeat 40 "It was so."))))
        with (fn [e] (assoc e :ticket/title "Crash" :ticket/learnt learnt))
        answers (-> answers (assoc :own {'es [(with crash)]})
                    (assoc-in [:diff 'd :diff/entries] [{:diff/collection :tickets :diff/status :changed :diff/old crash :diff/new (with crash)}]))
        open (fn [s label] (let [action (some (fn [x] (when (and (vector? x) (= :div.fold-head (first x)) (some #{[:code label]} x)) (get-in x [1 :on :click 0]))) (parts s))]
                             (first (actions/act s action))))]
    (doseq [path ["/p/t/c/main" (str "/p/t/c/main/k/tickets/" a)] :let [s (at path answers)]]
      (is (str/includes? (text s) "{:owner :evidence}") path)
      (is (not (str/includes? (text s) "It was so.")) path)
      (let [s2 (open s "{:owner :evidence}")]
        (is (str/includes? (text s2) "[40 items]"))
        (is (not (str/includes? (text s2) "It was so.")) "each part by itself")
        (is (str/includes? (text (open s2 "[40 items]")) "It was so."))
        (is (= (text s) (text (open s2 "{:owner :evidence}"))) "and closed")))
    (let [t (text (at "/p/t/c/main/k/tickets" (assoc-in answers [:kinds 'ks 0 :kind/attributes :ticket/learnt] {:type :string})))]
      (is (and (str/includes? t "{:owner :evidence}") (not (str/includes? t "It was so."))) "in a table, what it holds"))))

(deftest data-is-shown-by-its-parts
  (let [learnt {:owner "a.b" :evidence (vec (repeat 40 "It was so.")) 1 {:var/id v} :checks [{:is "2"}]}
        with (fn [e learnt] (assoc e :ticket/learnt learnt))
        entry (fn [old new] {:diff/collection :tickets :diff/status :changed :diff/old old :diff/new new})
        answers (-> answers (assoc-in [:kinds 'ks 0 :kind/attributes :ticket/learnt] {:type :data}) (assoc :own {'tickets [crash slow]} :entity {'e (with crash learnt)})
                    (assoc-in [:diff 'd :diff/entries] [(entry crash (with crash learnt))
                                                        (entry (with slow learnt) (with slow (-> learnt (assoc-in [:checks 0 :is] "3") (dissoc :owner) (update :checks conj {:is "new"}))))]))
        only (vec (sort (keys (:kind/attributes kind))))
        one (at (str "/p/t/c/main/k/tickets/" a) answers), change (at "/p/t/c/main" answers), table (at "/p/t/c/main/k/tickets" answers)]
    (testing "what is of all of them is asked for without it, and one with it"
      (is (contains? (:data table) [:own "t" "c1" {:tickets only}]))
      (is (= [:sub {:projects {:t {:tickets {{:change/id "c1" :entity/only only} '?tickets}}}}] (state/request [:own "t" "c1" {:tickets only}])))
      (is (= [:sub {:projects {:t {:tickets {{:change/id "c1" :ticket/id a} '?e}}}}] (state/request [:entity "t" "c1" :tickets {:ticket/id a}])))
      (is (not-any? #{[:th "learnt"]} (parts table)))
      (is (some #{[:th "labels"]} (parts table))))
    (doseq [s [one change]]
      (is (re-find #"\{(:?\w+ ?){4}\}" (text s)) "folded")
      (is (not (str/includes? (text s) "It was so."))))
    (testing "a change says what differs in it, by its path"
      (is (re-find #"(?s):checks 0 :is.*2.* → .*3.*:checks 1.*added.*\{:is \"new\"\}.*:owner.*removed.*a\.b" (text change))))
    (is (str/includes? (text (at (str "/p/t/c/main/k/tickets/" a) (assoc answers :entity {'e nil}))) "None of"))))
