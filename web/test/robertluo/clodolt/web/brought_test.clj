(ns robertluo.clodolt.web.brought-test
  "Pages that a project brings: what each asks for, and what is shown of it.
  What draws is a plain function here, as the interpreter makes one."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.brought :as brought]
            [robertluo.clodolt.web.events :as events]
            [robertluo.clodolt.web.excerpts :as excerpts]
            [robertluo.clodolt.web.libraries :as libraries]
            [robertluo.clodolt.web.own :as own]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]))

(deftest examples-hold
  (doseq [v [#'brought/standing-in #'brought/unreadable #'brought/asked #'brought/data #'brought/missing
             #'brought/page #'brought/action #'brought/told #'brought/unwritable #'brought/written #'events/fill #'libraries/copied #'excerpts/answer #'own/parts]
          [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v))))

(deftest what-is-no-hiccup
  (doseq [[x said] {["p" "x"] #"begins with", [:p {:on {:click [:ui/set :a 1]}}] #"a list of actions", [:div [:my/link "x"]] #"no element :my/link"
                     [:p {:class 1}] #"has :class as 1", [:p {:class ["a b"]}] #"has :class", [:p {:style 1}] #"has :style", [:p {:on [1]}] #"has :on", [:p {"a" 1}] #"has"}]
    (is (thrown-with-msg? Exception said (brought/page {:action identity} x))))
  (is (seq? (last (brought/page {} [:ul (map (fn [n] [:li n]) [1 2])]))) "what is many stays many, and no element"))

(defn- id [n] (java.util.UUID. 0 n))
(def ^:private tickets-kind {:kind/name :tickets :kind/attributes {:ticket/title {:type :string}}})
(def ^:private crash {:change/id "c1" :ticket/id (id 1) :ticket/title "Crash"})
(def ^:private view {:change/id "c1" :view/id (id 2) :view/name "Board" :view/draw {:var/id (id 3)} :view/pull {:var/id (id 4)} :view/shows :tickets})
(def ^:private excerpt {:excerpt/change "c1" :excerpt/namespaces [] :excerpt/outside []})
(def ^:private answers
  {:schema {:schema [:map [:projects [:map [:t [:map [:changes [:map-of :any :any]]]]]]]}
   :projects {'t {:project/name "t" :project/trusted? true}}
   :log {'changes [] 'branches []}
   :change {'b {:change/id "c1" :change/parents []}}
   :code {'ns [{:ns/id (id 5) :ns/name "a.b" :ns/external? false}] 'fs []
          'vs [{:var/id (id 3) :var/ns (id 5) :var/name "page"} {:var/id (id 4) :var/ns (id 5) :var/name "wanted"}]}
   :kinds {'ks [tickets-kind brought/kind]} :own {'es [crash view]}
   :excerpts {'x excerpt} :shown {'ts [crash]}})

(defn- draw [{:keys [ts]} {:keys [state]}]
  {:hiccup [:ul {:class "board"}
            [:button {:on {:click [[:ui/set :state :open]]}} "Open"] [:button {:on {:click [[:go {:ticket/id (id 1)}]]}} "Go"]
            (for [t ts] [:li [:clodolt/link {:to t}] " " state])
            [:clodolt/link {:to {:ticket/id (id 9)}} "Lost"]]})

(def ^:private program {:draw draw :pattern '{:tickets {{} ?ts}}})

(defn- at
  "The state at `path`, all that its page needs being here, and its code
  being what `program` is."
  ([path] (at path answers program))
  ([path answers program]
   (loop [s (state/navigate state/initial (route/parse path)), left 12]
     (let [ks (state/to-fetch s), of (state/program-wanted s)]
       (cond (zero? left) (throw (ex-info "It never ends" {}))
             (seq ks) (recur (reduce #(state/arrived %1 %2 (get answers (first %2) {})) s ks) (dec left))
             of (recur (state/programmed s of program) (dec left))
             :else s)))))

(defn- parts [s] (tree-seq coll? seq (views/page s)))
(defn- text [s] (str/join " " (filter string? (parts s))))
(defn- shows [s x] (str/includes? (text s) x))
(defn- board? [s] (boolean (some #(= "board" (:class %)) (filter map? (parts s)))))
(defn- clicks [s] (into #{} (mapcat (comp :click :on)) (filter map? (parts s))))
(defn- does [s & as] (reduce #(first (actions/act %1 %2)) s as))
(def ^:private own-path (str "/p/t/c/main/views/" (id 2)))
(def ^:private kind-path "/p/t/c/main/k/tickets")

(deftest a-page-brought
  (testing "in the menu, beside what is in the change, with a page of its own"
    (is (some #{own-path} (keep :href (filter map? (parts (at "/p/t/c/main/k/none"))))))
    (is (= own-path (route/path (route/parse own-path)))))
  (doseq [path [own-path kind-path] :let [s (at path)]]
    (testing path
      (is (contains? (:data s) [:excerpts "t" "c1" [(id 3) (id 4)]]))
      (is (= [:sub {:projects {:t {:tickets {{:change/id "c1"} '?ts}}}}] (state/request [:shown "t" "c1" (:pattern program)])))
      (is (board? s))
      (is (some #{(str "/p/t/c/main/k/tickets/" (id 1))} (keep :href (filter map? (parts s)))) "a link is to what it names")
      (is (every? (clicks s) [[:view/set :state :open] [:navigate {:page :entity :kind "tickets" :id (str (id 1)) :project "t" :rev "main"}]]))
      (testing "with a map of its own"
        (let [s (does s [:view/set :state "chosen"])]
          (is (shows s "chosen"))
          (is (not (shows (does (state/navigate s (route/parse path)) [:toast/close 0]) "chosen")) "as long as the page is open")))
      (testing "or the plain one"
        (let [s (does s [:ui/set :plain? true])]
          (is (not (board? s)))
          (is (shows s "Crash"))
          (is (board? (does s [:ui/set :plain? false]))))))))

(deftest it-writes
  (let [[_ fx] (actions/act (at own-path) [:view/transact [[:tickets {:ticket/id (id 1)} {:ticket/title "Mended"}]]])]
    (is (= [[:write {:pattern {:projects {:t {:operations {[nil {:op/kind :transact :op/description "View Board"
                                                                 :op/effects [[:tickets {:change/id "c1" :ticket/id (id 1)} {:ticket/title "Mended"}]]}] '?operations}}}}
                     :what "Board" :then nil}]] fx) "in the change that is shown, as one operation")))

(deftest its-code-changes
  (let [s (at own-path), k [:excerpts "t" "c1" [(id 3) (id 4)]]
        s (state/arrived s k {'x (assoc excerpt :excerpt/outside [{:excerpt/name "a/b" :excerpt/by []}])})]
    (is (board? s) "what it was is shown until then")
    (is (= {:draw "a.b/page" :pull "a.b/wanted" :view (id 2)} (dissoc (state/program-wanted s) :excerpt)))))

(deftest not-drawn
  (doseq [[why answers program said]
          [["it fails" answers (assoc program :draw (fn [_ _] {:error {:message "Oh" :at "a.b/page"}})) "Oh (in a.b/page)"]
           ["its code does not load" answers {:error {:message "No m/g" :missing [{:excerpt/name "m/g" :excerpt/by ["a.b/page"]}]}} "used by a.b/page"]
           ["it is no hiccup" answers (assoc program :draw (fn [_ _] {:hiccup ["x" 1]})) "begins with"]
           ["it would write" answers (assoc program :pattern '{:tickets {[nil {}] ?t}}) "only reads"]
           ["what draws it was deleted" (assoc answers :own {'es [crash (dissoc view :view/draw)]}) program "not in this change"]]]
    (testing why
      (doseq [path [own-path kind-path] :let [s (at path answers program)]]
        (is (shows s said))
        (is (shows s "Crash") "the plain page is there"))))
  (testing "of a project not trusted nothing is asked for"
    (let [s (at own-path (assoc-in answers [:projects 't :project/trusted?] false) program)]
      (is (shows s "from another server"))
      (is (shows s "Crash"))
      (is (not-any? (comp #{:excerpts :shown} first) (keys (:data s))))
      (is (nil? (:program s)))))
  (testing "a kind called :views that is another is a kind"
    (let [s (at kind-path (assoc answers :kinds {'ks [tickets-kind {:kind/name :views :kind/attributes {:view/name {:type :string}}}]}) program)]
      (is (not (board? s)))
      (is (shows s "Crash")))))
