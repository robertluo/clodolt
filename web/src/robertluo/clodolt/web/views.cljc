(ns robertluo.clodolt.web.views
  "The web client's pages, as Replicant hiccup: functions of the state
  (`web.state`). Links are plain `[:a {:href path}]`, routed by the client;
  actions are data (`web.actions`). Placeholders the client fills in:
  `:event.target/value`, the value of an input, and `:event/key`, the key
  pressed."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.brought :as brought]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.colours :as colours]
            [robertluo.clodolt.web.compared :as compared]
            [robertluo.clodolt.web.content :as content]
            [robertluo.clodolt.web.diff :as diff]
            [robertluo.clodolt.web.files :as files]
            [robertluo.clodolt.web.graph :as graph]
            [robertluo.clodolt.web.marked :as marked]
            [robertluo.clodolt.web.own :as own]
            [robertluo.clodolt.web.printed :as printed]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.search :as search]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views.code :as vc]
            [robertluo.clodolt.web.within :as within]))

;; ---------------------------------------------------------------------------
;; Bits

(defn- date [d]
  #?(:cljs (when d (.toLocaleString d))
     :clj (when d (subs (str (.toInstant ^java.util.Date d)) 0 16))))

(defn short-id [change] (some-> change (subs 0 (min 12 (count change)))))

(defn- link [r & body] (into [:a {:href (route/path r)}] body))

(defn- in-change
  "A route in the route's project and change."
  [s r]
  (merge (select-keys (:route s) [:project :rev]) r))

(defn- change-link [s c & body]
  (into [:a.change {:href (route/path {:page :change :project (get-in s [:route :project]) :rev c}) :title c}]
        (or (seq body) [(short-id c)])))

(defn- history-link
  "A link to the history of what route `r` shows."
  [s r]
  [:a.history {:href (route/path (in-change s (assoc r :page :history)))} "History"])

(defn- role-badge [role]
  [:span {:class ["badge" (str "role-" (name role))]} (name role)])

(defn- waiting
  "What a page shows for data `k` not here: its error, or that it comes."
  [{:keys [errors]} k]
  (if-let [e (get errors k)]
    [:div.error [:p (state/error-message e)] [:button {:on {:click [[:retry]]}} "Try again"]]
    [:p.note "Loading…"]))

(defn- button
  ([label action] (button label action nil))
  ([label action {:keys [class title disabled?]}]
   [:button (cond-> {:on {:click [action]} :class (or class [])}
              title (assoc :title title)
              disabled? (assoc :disabled true))
    label]))

(defn- show-more
  "The button to see more of a list, as `state/listed` and `state/part` have
  it, and how many of how many are shown, or of more, where that is not known."
  [{:keys [errors] :as s} {:keys [items more? coming? key total]}]
  (cond (get errors key) (waiting s key)
        (or more? coming?) [:div.row (button (if coming? "Loading…" "Show more") [:list/more (pop key)] {:disabled? coming?})
                            [:span.note (str (count items) (when total (str " of " total)) " shown")]]))

(defn- confirm-button
  "A button that asks once more before doing `action`."
  [s label action]
  (if (= action (get-in s [:ui :confirm]))
    (button (str "Really " (str/lower-case label) "?") [:confirm action] {:class ["danger"]})
    (button label [:confirm action])))

(defn- text-input
  "An input bound to `[:ui k]`, doing `on-enter` on Enter, `:ui/value` in
  it standing for the text."
  [s k placeholder on-enter]
  [:input.text {:type "text" :placeholder placeholder :value (or (get-in s [:ui k]) "")
                :on {:input [[:ui/set k :event.target/value]]
                     :keydown [[:ui/enter :event/key k on-enter]]}}])

(defn- ref-href
  "Where a reference node of index `ix` links: its var's page, a
  namespace's page."
  [s ix]
  (fn [n]
    (case (:node/kind n)
      :ref (when-let [v (get-in ix [:var-by-id (:ref/var n)])]
             (route/path (in-change s {:page :var :ns (:ns/name (code/ns-of-var ix v)) :name (:var/name v)})))
      :ns-ref (when-let [ns (get-in ix [:ns-by-id (:ref/ns n)])]
                (when-not (:ns/external? ns) (route/path (in-change s {:page :ns :ns (:ns/name ns)}))))
      nil)))

(defn- ns-of-file [ix path]
  (get-in ix [:ns-by-id (:file/ns (get-in ix [:file-by-path path]))]))

;; ---------------------------------------------------------------------------
;; What the project declares

(defn- place-of
  "Where the page of `v` is, {:var/id id} say, and what that is called:
  [route name]; nil when it is not there."
  [s ix {:keys [kinds kind-of of]} {v :var/id n :ns/id c :change/id view :view/id :as e}]
  (let [a (when (map? e) (own/id-attribute (dissoc e :var/id :ns/id)))]
    (cond v (when-let [x (get-in ix [:var-by-id v])] [(in-change s {:page :var :ns (:ns/name (code/ns-of-var ix x)) :name (:var/name x)}) (code/qualified-name ix x)])
          n (when-let [x (get-in ix [:ns-by-id n])] [(in-change s {:page :ns :ns (:ns/name x)}) (:ns/name x)])
          a (when-let [x (get of (own/link e))]
              [(in-change s (if view {:page :view :id (str view)} {:page :entity :kind (name (kind-of a)) :id (str (own/id e))}))
               (own/title (kinds (kind-of a)) x)])
          c [{:page :change :project (get-in s [:route :project]) :rev c} (short-id c)])))

(defn- entity-link
  "A link to entity `e` of a kind, by what it is called."
  [s {:keys [kinds kind-of]} e]
  (if-let [n (kind-of (own/id-attribute e))]
    (link (in-change s {:page :entity :kind (name n) :id (str (own/id e))}) (own/title (kinds n) e))
    (own/title nil e)))

(defn- own-value
  "Value `v` of an attribute: what it refers to is a link."
  [s ix o v]
  (cond
    (nil? v) [:span.muted "none"]
    (own/text? v) (for [p v] (if (string? p) p (own-value s ix o p)))
    (sequential? v) (interpose ", " (map (partial own-value s ix o) v))
    (:var/id v) (if-let [[r called] (place-of s ix o v)] (link r [:code (or (:name v) called)]) [:span.muted "a var that is gone"])
    (:ns/id v) (if-let [[r called] (place-of s ix o v)] (link r [:code called]) [:span.muted "a namespace that is gone"])
    (and (map? v) (own/id-attribute v)) (entity-link s o (get-in o [:of v] v))
    (map? v) [:code (pr-str v)]
    (inst? v) (date v)
    (keyword? v) [:code (name v)]
    :else (str v)))

(def ^:private of-text "`printed/of-text`, once for a text: a page is drawn often." (memoize printed/of-text))

(def ^:private of-data "`printed/of-data`, once for a value." (memoize printed/of-data))

(defn- folded
  "What `printed` has of a value, a part drawn once it was opened: `at` is where
  it is, as `[:ui :open]` knows it."
  [s at {:keys [text code brief items]}]
  (cond
    code [:code.said code]
    (nil? brief) [:span.said text]
    :else
    (let [open? (get-in s [:ui :open at])]
      [:div.fold
       [:div.fold-head {:on {:click [[:tree/open at (not open?)]]}} [:span.twisty (if open? "▾" "▸")] [:code brief]]
       (when open?
         (if text
           [:div.said text]
           [:ul.plain (map-indexed (fn [i [label x]] [:li [:span.muted label " "] (folded s (conj at i) (printed/of-part x))]) items)]))])))

(defn- own-said
  "As `own-value`, of attribute `a`; a big one is folded, `at` telling it from
  others."
  [s ix o at a v]
  (cond (and (some? v) (own/data? o a)) (folded s [:value at] (of-data v))
        (string? v) (folded s [:value at] (of-text v))
        :else (own-value s ix o v)))

(defn- data-diff
  "What differs between `was` and `is`, data, `at` telling them from others:
  each part by its path."
  [s at was is]
  (let [p (state/part s [:within at] (within/changes was is))
        shown (fn [c side] (folded s [:value (conj at (:path c) side (side c))] (of-data (side c))))]
    [:div
     [:ul.plain
      (for [[i {:keys [path] :as c}] (map-indexed vector (:items p))]
        [:li {:replicant/key i}
         (when (seq path) [:code.muted (within/place path)]) " "
         (cond (not (contains? c :was)) (list [:span.badge.added "added"] " " (shown c :is))
               (not (contains? c :is)) (list [:span.badge.removed "removed"] " " (shown c :was))
               :else (list (shown c :was) " → " (shown c :is)))])]
     (show-more s p)]))

(defn- own-parts
  "Entity `e`, a file, as it reads: its parts, the `links`, in order, each what
  it is called, and its texts."
  [s ix {:keys [kinds kind-of of] :as o} links]
  (for [l links :let [part (get of l)] :when part
        :let [kind (kinds (kind-of (own/id-attribute part))), called (own/naming kind)]]
    [:section.part {:replicant/key (str (own/id part))}
     [:h3 (when-some [t (get part called)] (list (own-value s ix o t) " "))
      (link (in-change s {:page :entity :kind (name (:kind/name kind)) :id (str (own/id part))}) "§")]
     (for [[a {:keys [type]}] (sort-by (comp str key) (:kind/attributes kind)) :when (and (= :text type) (not= a called) (get part a))]
       [:div.said (own-value s ix o (get part a))])]))

(defn- own-diff
  "What was done to the kinds of the project and what is of them: diff `entries`
  of the change `at` names."
  [s ix at entries]
  (let [o (or (state/own-of s) (own/index [] [])), p (state/part s [:own-diff at] entries)]
    [:div
     [:h3 "Of the project's kinds"]
     [:ul.plain
      (for [{:diff/keys [collection status old new]} (:items p)
            :let [e (or new old), kind? (= :kinds collection), at [at (own/id e)]]]
        [:li {:replicant/key (str collection (if kind? (:kind/name e) (own/id e)))}
         [:span {:class ["badge" (name status)]} (name status)] " "
         (cond kind? (list "kind " [:code (name (:kind/name e))])
               (= :removed status) (list [:span.muted (name collection) " "] (own/title (get-in o [:kinds collection]) e))
               :else (list [:span.muted (name collection) " "] (entity-link s o e)))
         (when (= :changed status)
           [:ul.plain (for [[a was is] (if kind? (own/changed (:kind/attributes old) (:kind/attributes new)) (own/changed old new))]
                        [:li (name a) ": "
                         (if (and (not kind?) (own/data? o a) (some? was) (some? is))
                           (data-diff s (conj at a) was is)
                           (list (own-said s ix o (conj at a :was) a was) " → " (own-said s ix o (conj at a :is) a is)))])])
         (when (and kind? (= :changed status) (not= (:kind/merge old) (:kind/merge new))) [:div.muted "its merge function"])])]
     (show-more s p)]))

;; ---------------------------------------------------------------------------
;; Projects

(defn- projects-page [{:keys [data] :as s}]
  (let [ps (state/projects s)
        k [:projects (vec (keys ps))]
        found (get data k)]
    [:section
     [:h1 "Projects"]
     (cond
       (nil? ps) (waiting s [:schema])
       (empty? ps) [:p.note "You hold a role in no project."]
       (nil? found) (waiting s k)
       :else
       [:table.list
        [:thead [:tr [:th "Project"] [:th "Description"] [:th "Role"] [:th "Created"]]]
        [:tbody
         (for [[p role] ps
               :let [{:project/keys [description created unreadable]} (get found p)]]
           [:tr {:replicant/key p}
            [:td (link {:page :log :project p} [:strong p])]
            [:td (if (str/blank? description) [:span.muted "—"] description)
             (when unreadable [:div.banner "It cannot be read: " unreadable])]
            [:td (role-badge role)]
            [:td.muted (date created)]])]])]))

(defn- unknown-project [p]
  [:section [:h1 p] [:p.note "No project " [:code p] " is yours to see."]])

;; ---------------------------------------------------------------------------
;; The log

(def ^:private row-h 30)
(def ^:private lane-w 16)

(defn- graph-cell
  "Row `row` of the change graph, as wide as its own lanes: the text after it
  starts there, as jj has it, however wide other rows are."
  [{:keys [lane lanes lines]} change]
  (let [x #(+ (/ lane-w 2) (* % lane-w))
        y #(* % row-h)
        w (* lanes lane-w)]
    [:svg.graph {:width w :height row-h :viewBox (str "0 0 " w " " row-h)}
     (for [[[i a] [j b]] lines]
       (let [x1 (x i) y1 (y a) x2 (x j) y2 (y b)]
         [:path {:d (if (= x1 x2)
                      (str "M" x1 " " y1 " L" x2 " " y2)
                      (let [m (/ (+ y1 y2) 2)] (str "M" x1 " " y1 " C" x1 " " m " " x2 " " m " " x2 " " y2)))}]))
     [:circle {:cx (x lane) :cy (y 0.5) :r 5
               :class (cond-> [(if (:change/immutable? change) "immutable" "mutable")]
                        (:change/conflicted? change) (conj "conflicted"))}]]))

(defn- pick-banner [s]
  (when-let [pick (get-in s [:ui :pick])]
    [:div.banner
     [:span (let [id (short-id (:source pick))]
              (case (:kind pick)
                :rebase (str "Pick the change to rebase " id " onto.")
                :merge (str "Pick the change to merge with " id ".")
                :squash (str "Pick the change to fold " id " into, with all between them.")))]
     (button "Cancel" [:log/cancel] {:class ["small"]})]))

(defn- subject
  "The first line of `description`, what a change says of itself, for a list,
  where a click opens the change."
  [description]
  (if-let [{:keys [subject]} (marked/message description)]
    (into [:span] (marked/inline subject {:links? false}))
    [:span.muted "(no description)"]))

(defn- line-choice
  "Which changes are on the left: all, or a line of them, that of a branch or of
  the change shown."
  [{:keys [route data ui] :as s}]
  (let [line (:line ui)
        shown (when (route/change-route? route) (:change/id (state/change-of s)))
        names (sort (map :branch/name (get data [:branches (:project route)])))
        changes (distinct (remove nil? [(:change/id line) shown]))
        gone (when-not (some #{(:branch/name line)} names) (:branch/name line))
        option (fn [l label] [:option {:replicant/key (graph/line-text l) :value (graph/line-text l) :selected (= l line)} label])]
    [:label.line-choice {:title "A line is a change and all it sits on"} "Show "
     [:select {:on {:change [[:log/line :event.target/value]]}}
      (option nil "all changes")
      (for [b (cond->> names gone (cons gone))] (option {:branch/name b} (str "the line of " b)))
      (for [c changes] (option {:change/id c} (str "the line of " (subs c 0 (min 8 (count c))) (when (= c shown) ", shown here"))))]]))

(defn- changes-pane
  "The left pane's change graph, newest first, all of it or a line. A change
  clicked opens on the right (or, while picking, is the one picked)."
  [{:keys [route] :as s}]
  (let [k (state/log-key s)
        {:keys [items more?] :as listed} (state/listed s k)
        changes (graph/versions items)
        rows (graph/rows changes more?)
        by-node (into {} (map (juxt :node identity)) changes)
        current (when (route/change-route? route) (:change/id (state/change-of s)))]
    (list
     (pick-banner s)
     (line-choice s)
     (cond
       (not listed) (waiting s (state/list-key s k))
       (empty? items) [:p.note "No change is here."]
       :else
       [:div.log
        (for [{node :change :as row} rows
              :let [c (by-node node), change (:change/id c), one-of? (not= node change)
                    d (:change/description c)]]
          [:div {:replicant/key node
                 :class (cond-> ["log-line"] (= change current) (conj "on"))
                 :title (str change "\n" (get-in c [:change/author :author/name]) " · " (date (:change/date c))
                             (when-not (str/blank? d) (str "\n\n" d)))
                 :on {:click [[:log/select change]]}}
           (graph-cell row c)
           [:code.change (subs change 0 (min 8 (count change)))]
           (when one-of? [:span.badge {:title "This change is here in several versions, this being one"} "version " (subs node 0 (min 7 (count node)))])
           [:span.desc (subject d)]
           (for [b (:change/branches c)] [:span.badge.branch b])
           (when (:change/conflicted? c) [:span.badge.conflict "conflict"])])
        (show-more s listed)]))))

(defn- with-project
  "The page of the route's project, once its role is known: `(f p role)`."
  [{:keys [route] :as s} f]
  (let [p (:project route)
        ps (state/projects s)]
    (cond
      (nil? ps) (waiting s [:schema])
      (not (contains? ps p)) (unknown-project p)
      :else (f p (ps p)))))

(defn- untrusted
  "That the project's code does not run by itself, and what to do about it."
  [s]
  (when (false? (state/trusted? s))
    [:div.banner
     [:span "This project is from another server. "
      "Pages it brings run once it is trusted: they may do what you may."]
     (if (state/server-admin? s) (confirm-button s "Trust this project" [:project/trust]) [:span.muted "A server admin can say so."])]))

(defn- standing
  "How a branch is to the same one of a remote, in words, and what that means:
  [words meaning], the meaning nil where the words say it."
  {:examples {[{:branch/state :even}] ["in step" nil]
              [{:branch/state :ahead :branch/ahead 1 :branch/behind 0}] ["1 change ahead" "what is here is not there yet"]
              [{:branch/state :diverged :branch/ahead 2 :branch/behind 1}] ["diverged: 2 changes here, 1 there" "each has what the other lacks: merge the two"]}}
  [{:branch/keys [state ahead behind]}]
  (let [n #(str % (if (= 1 %) " change" " changes"))]
    (case state
      :even ["in step" nil]
      :ahead [(str (n ahead) " ahead") "what is here is not there yet"]
      :behind [(str (n behind) " behind") "what is there has not moved the branch here"]
      :diverged [(str "diverged: " (n ahead) " here, " behind " there") "each has what the other lacks: merge the two"]
      :rewritten [(str "rewritten there: " (n ahead) " here, " behind " there") "what was there is there no more; nothing was moved here"]
      :there ["only there" "no branch of that name is here"]
      :here ["only here" "it was not sent yet"]
      :none ["never brought" nil])))

(defn- remote-section
  "A remote of the project: how each of its branches is to ours, and what is in
  the way."
  [{:remote/keys [name url only out away left branches]}]
  (let [trouble (fn [what {:keys [why since]}] [:div.banner [:span what ", since " (date since) ": " why]])]
    [:section.remote {:replicant/key name}
     [:h3 name " " [:span.muted url]]
     (when only
       [:p.note (if (seq only) (str "Only " (str/join ", " (sort only)) (if (next only) " are" " is") " followed.") "No branch is followed.")])
     [:p.note (if (seq out) (str "What is added to " (str/join ", " (sort out)) " here goes out.") "Nothing goes out.")]
     (when away (trouble "It does not answer" away))
     (if (seq branches)
       [:ul.plain
        (for [{:branch/keys [failing unsent state] :as b} branches
              :let [[words meaning] (standing b)]]
          [:li {:replicant/key (:branch/name b)}
           [:span.badge.branch (:branch/name b)] " " [:span {:class ["standing" (clojure.core/name state)]} words]
           (when meaning [:span.muted " · " meaning])
           (when failing (trouble (str "Commit " (subs (:commit failing) 0 (min 8 (count (:commit failing)))) " could not be brought") failing))
           (when unsent (trouble (str "Not sent from change " (short-id (:change unsent)) " on") unsent))])]
       [:p.note "None of its branches is here yet."])
     (when (seq left)
       [:ul.plain (for [[b why] (sort left)] [:li {:replicant/key b} [:span.badge b] [:span.muted " is not followed: " why]])])]))

(defn- project-page
  "The right pane before a change is chosen: the project, its branches."
  [{:keys [data] :as s}]
  (with-project s
    (fn [p role]
      (let [k [:branches p]]
        [:section
         [:h1 p " " (role-badge role)]
         [:p.note "Choose a change on the left: what it changed, its code, and what can be done to it open here."]
         (untrusted s)
         [:h2 "Branches"]
         (if (get data k)
           [:ul.plain
            (for [{:branch/keys [name change protected?]} (sort-by :branch/name (get data k))]
              [:li {:replicant/key name} [:span.badge.branch name] " " (change-link s change)
               (when protected? [:span.muted " · protected"])])]
           (waiting s k))
         (when-let [remotes (seq (get data [:remotes p]))]
           (list [:h2 "Remotes"]
                 [:p.note "As they were when last fetched from."]
                 (map remote-section remotes)))
         [:h2 "Operations"]
         [:p (link {:page :ops :project p} "The operation log") [:span.muted ": who did what, undo and restore."]]]))))

;; ---------------------------------------------------------------------------
;; Operations

(defn- named-change
  "Change `c` of an operation: a link to it, while it is there."
  [s c]
  (if (state/gone? s c)
    [:code.gone {:title (str c "\nIs there no more: abandoned, or folded into another")} (short-id c)]
    (change-link s c)))

(defn- moved
  "How an operation moved a branch."
  [s [branch from to]]
  [:div.branch-at {:replicant/key branch} [:span.badge.branch branch] " "
   (cond (nil? from) (list "made at " (named-change s to))
         (nil? to) (list "deleted, was at " (named-change s from))
         :else (list (named-change s from) " → " (named-change s to)))])

(defn- ops-page [{:keys [route] :as s}]
  (let [p (:project route)
        ps (state/projects s)
        k [:ops p]
        {:keys [items] :as listed} (state/operations s)
        now (:op/id (first items))]
    (cond
      (nil? ps) (waiting s [:schema])
      (not (contains? ps p)) (unknown-project p)
      :else
      [:section
       [:h1 "Operations " [:span.muted "of " p]]
       (when (state/admin? s)
         [:div.row (confirm-button s "Undo the last operation" [:ops/undo])])
       (if listed
         (list
         [:table.list.ops
          [:thead [:tr [:th "When"] [:th "Who"] [:th "What"] [:th "Change"] [:th "Branches moved"] [:th]]]
          [:tbody
           (for [{:op/keys [id kind description user time change] :as op} items]
             [:tr {:replicant/key id}
              [:td.muted (date time) (when (= now id) (list " " [:span.badge.now {:title "The project is as this left it"} "now"]))]
              [:td user]
              [:td [:span.badge (name kind)] " " description
               (when (:op/undoes op) [:span.muted " (undoes " (subs (:op/undoes op) 0 8) ")"])]
              [:td (when change (named-change s change))]
              [:td (map (partial moved s) (:moves op))]
              [:td (when (and (state/admin? s) (not= now id)) (confirm-button s "Restore" [:ops/restore id]))]])]]
         (show-more s listed))
         (waiting s (state/list-key s k)))])))

;; ---------------------------------------------------------------------------
;; A change

(defn- branch-exists? [branches nm] (boolean (some #(= nm (:branch/name %)) branches)))

(defn- change-actions
  "What can be done to change `c` from the log."
  [s c branches]
  (let [id (:change/id c)
        mutable? (not (:change/immutable? c))
        on-it (filter #(= id (:branch/change %)) branches)
        nm (get-in s [:ui :branch])]
    [:div.actions
     [:div.row
      (button "New change on top" [:history/new [id] true])
      (when (and mutable? (seq (:change/parents c))) (button "Squash into parent" [:history/squash id]))
      (when (and mutable? (seq (:change/parents c))) (button "Squash down to…" [:log/pick :squash id] {:title "Then pick, on the left, the change to fold it and all between into"}))
      (when mutable? (button "Rebase onto…" [:log/pick :rebase id] {:title "Then pick the new parent on the left"}))
      (button "Merge with…" [:log/pick :merge id] {:title "Then pick the other change on the left"})
      (when mutable? (confirm-button s "Abandon" [:history/abandon id (first (:change/parents c))]))]
     [:div.row
      (text-input s :branch "branch name" [:branch/set nil id])
      (button (if (branch-exists? branches nm) "Move branch here" "Set branch here") [:branch/set nil id])
      (for [{:branch/keys [name protected?]} on-it
            :when (not protected?)]
        (confirm-button s (str "Delete " name) [:branch/delete name]))]]))

(defn- change-message
  "What change `c` says of itself, its first line as the page's title."
  [c]
  (let [{:keys [subject body trailers]} (marked/message (:change/description c))]
    (list
     (if subject (into [:h1] (marked/inline subject)) [:h1.muted "(no description)"])
     (when (seq body) (into [:div.message] (marked/blocks body)))
     (when (seq trailers) (into [:ul.plain.trailers] (map (fn [t] [:li t])) trailers)))))

(defn- change-header [s c]
  (let [id (:change/id c)
        mutable? (not (:change/immutable? c))
        describing (get-in s [:ui :describe])
        writer? (state/writer? s)]
    [:div.change-head
     (if (and describing mutable? writer?)
       [:div.describing
        [:textarea.describe {:rows (-> (count (str/split-lines describing)) (+ 2) (max 5) (min 24)) :value describing :placeholder "What it does, in a line; then why. Markdown."
                             :on {:input [[:ui/set :describe :event.target/value]]}}]
        [:div.row (button "Save" [:history/describe id]) (button "Cancel" [:ui/set :describe nil])]]
       (change-message c))
     [:p.meta
      [:code.change id] " · "
      (get-in c [:change/author :author/name]) " · " (date (:change/date c))
      (when (seq (:change/parents c)) (list " · parents " (interpose ", " (map #(change-link s %) (:change/parents c)))))
      (for [b (:change/branches c)] [:span.badge.branch b])
      (when (:change/immutable? c) [:span.badge "immutable"])
      (when (:change/conflicted? c) [:span.badge.conflict "conflicted"])
      (when (and mutable? writer? (not describing))
        (list " " (button "Describe" [:ui/set :describe (or (:change/description c) "")] {:class ["small"]})))]
     (when (= :project (state/side-level s))
       [:div.row
        (button "Browse files" [:ui/set :pane :change] {:title "What is in this change, on the left: its views, files and kinds"})
        (when (not= {:change/id id} (get-in s [:ui :line]))
          (button "Show its line" [:log/line (graph/line-text {:change/id id})] {:title "On the left, this change and what it sits on, no others"}))])
     (when writer? (change-actions s c (get-in s [:data [:branches (:project (:route s))]])))]))

(defn- side-code
  "A unit of a diff side, its changes marked."
  [s ix coll u marks cls]
  (let [ns (ns-of-file ix (get u (code/unit-attr coll "file")))]
    (vc/unit coll u {:ix ix :ns ns :href-of (ref-href s ix) :marks marks :mark-class cls})))

(defn- diff-entry [s ix {:diff/keys [collection status old new]}]
  (let [u (or new old)
        prefix (code/unit-kinds collection)]
    [:div {:class ["diff-entry" (name status)]}
     [:h3 [:span {:class ["badge" (name status)]} (name status)] " "
      (code/unit-label ix collection u)
      [:span.muted " · " (or (:ns/name (ns-of-file ix (get u (code/unit-attr collection "file"))))
                             (get u (code/unit-attr collection "file")))]]
     (case status
       :added (side-code s ix collection new #{[(code/unit-attr collection "form")]} "add")
       :removed (side-code s ix collection old #{[(code/unit-attr collection "form")]} "del")
       (let [{o :old n :new} (diff/diff-unit prefix old new)]
         [:div.sides
          [:div.side [:div.side-label "before"] (side-code s ix collection old o "del")]
          [:div.side [:div.side-label "after"] (side-code s ix collection new n "add")]]))]))

(def ^:private lines-compared "The lines of two texts compared, once for the two."
  (memoize (fn [old new] (some-> (diff/lines old new) diff/numbered diff/worded))))

(def ^:private step "How many lines more are shown at once, on either side." 20)

(defn- gap-row
  "The row for `n` lines left out, `shown` more having been asked for on either
  side, or on the one there is unless `between?`; the rest by `[:tree/open k …]`."
  [n shown between? k]
  [:div.gap "⋯ " (str n (if (= 1 n) " line" " lines")) " "
   (when (< (if between? (* 2 step) step) n)
     (button (str step " more" (when between? " on each side")) [:tree/open k (+ shown step)] {:class ["small"]}))
   (button (if (= 1 n) "Show it" "Show all") [:tree/open k (+ shown n)] {:class ["small"]})])

(defn- line-diff
  "Text `old` against `new`, those of the file at `path`, line by line: what
  changed, with some context, coloured, the words that differ marked. A line there
  is now is a link to it, by `href` of its number. `at` is where it is, as
  `[:ui :open]` knows what was opened of the rest."
  [s at path old new href]
  (let [ls (lines-compared old new)
        by-line (fn [t] (colours/by-line (get-in s [:colours [(colours/language path) t]])))
        [olds news] (map by-line [old new])
        opened (into {} (for [[k n] (get-in s [:ui :open]) :when (and n (vector? k) (= [:lines at path] (pop k)))] [(peek k) n]))]
    (cond
      (nil? ls) [:p.note "Too large to compare here."]
      (every? #(= :same (first %)) ls) nil
      :else
      [:div.compared
       (for [[op x i j words] (diff/hunks ls 3 opened)]
         (if (= :gap op)
           (let [shown (get opened i 0)]
             (gap-row x shown (and (pos? i) (< (+ i x shown shown) (count ls))) [:lines at path i]))
           [:div {:class [(str "l-" (name op))]}
            [:span.no (str i)] [:span.no (when j (if href [:a {:href (href j)} (str j)] (str j)))]
            [:span.sign (case op :add "+" :del "-" " ")]
            [:span.line (let [parts (if j (get news (dec j)) (get olds (dec i)))]
                           (colours/shown x (if words (colours/with-words x parts words) parts)))]]))])))

(defn- status-badge [status] [:span {:class ["badge" (name status)]} (name status)])

(defn- export-notes
  "What file entries `es` of namespaces say beyond the namespaces' own
  entries: how their export changed, by namespace id."
  [es]
  (into {}
        (for [[nid es] (group-by #(:file/ns (or (:diff/new %) (:diff/old %))) es)
              :let [{added :added removed :removed changed :changed} (group-by :diff/status es)
                    a (:diff/new (first added))
                    r (:diff/old (first removed))
                    notes (concat
                           (when (and a r) [(str "now exported to " (:file/path a) ", was " (:file/path r))])
                           (mapcat (fn [{:diff/keys [old new]}]
                                     (cond-> []
                                       (not= (:file/order old) (:file/order new)) (conj "definitions reordered")
                                       (not= (:file/head old) (:file/head new)) (conj "what comes before its definitions changed")
                                       (not= (:file/dialect old) (:file/dialect new))
                                       (conj (str "now ." (name (:file/dialect new))))))
                                   changed))]
              :when (seq notes)]
          [nid notes])))

(defn- file-entry
  "What diff `d`, {:at :base}, did to a file that is no code, entry `e`: its
  lines, or its picture, before and after."
  [s {:keys [at] :as d} {:diff/keys [status collection old new] :as e}]
  (let [asset? (= :assets collection), path ((if asset? :asset/path :file/path) (or new old))
        r (in-change s {:page (if asset? :asset :file) :path path}), open? (state/file-open? s at e)
        [a b :as texts] (state/texts-of s d e), pictures (map :asset/picture [old new])
        size (fn [f] (some-> (:asset/content f) content/size content/size-label))]
    [:li {:replicant/key path}
     [:button.twisty {:title (if open? "Fold" "Show what is in it") :on {:click [[:tree/open [:file at path] (not open?)]]}} (if open? "▾" "▸")]
     (status-badge status) " " (if (= :removed status) path (link r path))
     (when (and (= :changed status) (not= (:asset/executable? old) (:asset/executable? new)))
       [:span.muted (if (:asset/executable? new) " · now executable" " · no longer executable")])
     (when open?
       (list
        (when (and (some some? pictures) (apply not= (map (comp vec :asset/content) [old new])))
          [:div.sides
           (for [[label f] [["before" old] ["after" new]] :when f]
             [:div.side [:div.side-label label " · " (size f)] [:div.picture [:img {:src (:asset/picture f) :alt (str path ", " label)}]]])])
        (cond
          ;; both, or the only one there is
          (and (some some? texts) (or (not old) a) (or (not new) b))
          (line-diff s at path a b (when new #(route/path (assoc r :at (str "L" %)))))
          (not asset?) [:p.note "Loading…"]
          (not-any? some? pictures) [:p.note "Not text: " (str/join " → " (keep size [old new]))])))]))

(defn- diff-body
  "Diff `entries` of the change `at` names, by kind: namespaces, renames, data
  and other files, then each unit with its changed nodes marked. The units are
  those `listed`, when they come by themselves, `coming` the key of what is
  waited for; `base` is the change that this one is compared with."
  [s ix at entries & [listed coming base]]
  (let [of (fn [& colls] (filter #(contains? (set colls) (:diff/collection %)) entries))
        ix (code/with-vars ix (keep :diff/old (of :vars)))
        {units :items :as listed} (or listed (when-not coming (state/part s [:units at] (of :definitions :methods :extensions))))
        some-of (fn [k xs f] (let [p (state/part s [k at] xs)] (list [:ul.plain (map f (:items p))] (show-more s p))))
        renames (filter #(and (= :changed (:diff/status %)) (not= (:var/name (:diff/old %)) (:var/name (:diff/new %)))) (of :vars))
        namespaces (remove #(:ns/external? (or (:diff/new %) (:diff/old %))) (of :namespaces))
        {data true exports false} (group-by #(files/data? (or (:diff/new %) (:diff/old %))) (of :files))
        notes (export-notes exports)
        ;; a namespace whose only change is how it is exported
        export-only (for [[nid ns-notes] notes
                          :when (not-any? #(= nid (:ns/id (or (:diff/new %) (:diff/old %)))) namespaces)
                          :let [n (get-in ix [:ns-by-id nid])]
                          :when n]
                      {:diff/status :export :diff/new n :notes ns-notes})
        namespaces (concat namespaces export-only)
        assets (of :assets)
        decisions (of :decisions)
        platforms (of :platforms)
        own (remove #(#{:namespaces :files :vars :definitions :methods :extensions :assets :decisions :platforms} (:diff/collection %)) entries)]
    (list
     (when (and listed (every? empty? [units renames namespaces data assets decisions platforms own]))
       [:p.note "Nothing."])
     (when (seq decisions)
       [:div
        [:h3 "Decisions"]
        [:ul.plain (for [{:diff/keys [status old new]} decisions
                         :let [{:decision/keys [name why enforced?]} (or new old)]]
                     [:li (status-badge status) " " name
                      (when (and old new (not= (:decision/name old) name)) [:span.muted " (was " (:decision/name old) ")"])
                      (when enforced? [:span.muted " · enforced"])
                      (when (seq why) [:div.muted why])])]])
     (when (seq own) (own-diff s ix at own))
     (when (seq platforms)
       [:div
        [:h3 "Platforms"]
        [:ul.plain (for [{:diff/keys [status old new]} platforms
                         :let [{:platform/keys [name in]} (or new old)]]
                     [:li (status-badge status) " " [:code (str name)]
                      [:span.muted (if (seq in) (str " in " (str/join ", " in)) " for all code")]])]])
     (when (seq namespaces)
       [:div
        [:h3 "Namespaces"]
        (some-of :namespaces namespaces
                 (fn [{:diff/keys [status old new] :as e}]
                   (let [nm (:ns/name (or new old))]
                     [:li (if (= :export status) [:span.badge "export"] (status-badge status)) " "
                      (if (= :removed status) nm (link (in-change s {:page :ns :ns nm}) nm))
                      (when (and (= :changed status) (not= (:ns/name old) (:ns/name new)))
                        [:span.muted " (was " (:ns/name old) ")"])
                      (for [note (or (:notes e) (get notes (:ns/id (or new old))))]
                        [:span.muted " · " note])])))])
     (when (seq renames)
       [:div
        [:h3 "Renamed"]
        (some-of :renames renames
                 (fn [{:diff/keys [old new]}]
                     [:li [:code (:var/name old)] " → " [:code (:var/name new)]
                      [:span.muted " in " (:ns/name (code/ns-of-var ix new))]]))])
     (for [[k title es] [[:data "Data files" data] [:assets "Other files" assets]] :when (seq es)]
       [:div [:h3 title] (some-of k es (fn [e] (file-entry s {:at at :base base} e)))])
     (if listed
       (list (for [e units] (diff-entry s ix e)) (show-more s listed))
       (waiting s coming)))))

(defn- diff-section [s ix d units coming]
  [:section.diff
   [:h2 "What it changed" (when-let [b (:diff/base d)] (list [:span.muted " from "] (change-link s b)))]
   (diff-body s ix (:diff/change d) (:diff/entries d) units coming (:diff/base d))])

(defn- conflict-title [ix kind subject sides]
  (case kind
    :order (if-let [v (get-in ix [:var-by-definition (:definition/id subject)])] (code/qualified-name ix v) "a definition")
    :unit (let [u (some #(when (map? %) %) [(:ours sides) (:theirs sides) (:base sides)])]
            (if u (code/unit-label ix :definitions u) "a definition"))
    :asset (:asset/path subject)
    :decision (or (some :decision/name [(:ours sides) (:theirs sides)]) "a decision")
    (:entity :kind) (str (name (:kind/name subject)) ": " (str/join ", " (map name (:entity/attributes subject))))
    (if-let [v (get-in ix [:var-by-id (:var/id subject)])] (code/qualified-name ix v) "a name")))

(defn- conflicts-section [s ix c cs]
  (when (seq cs)
    [:section.conflicts
     [:h2 "Conflicts"]
     (for [{:conflict/keys [id kind subject sides labels error]} cs]
       [:div.conflict {:replicant/key (str id)}
        [:h3 [:span.badge.conflict (name kind)] " " (conflict-title ix kind subject sides)]
        (when error [:p.muted "The kind's merge function: " error])
        [:div.sides
         (for [side [:base :ours :theirs]
               :let [v (get sides side)]]
           [:div.side
            [:div.side-label (name side) (when-let [l (get labels side)] [:span.muted " · " l])]
            (cond
              (= :order kind) [:p (if v (list "after " (conflict-title ix :order v nil)) "first in the file")]
              (nil? v) [:p.muted "(none: deleted)"]
              (and (map? v) (:definition/id v)) (side-code s ix :definitions v nil nil)
              (map? v) [:pre.code (pr-str (dissoc v :change/id :asset/content))]
              :else [:pre.code (str v)])
            (when (and (state/writer? s) (#{:unit :rename :order :decision :entity :kind} kind))
              (button (str "Take " (name side)) [:conflict/take (:change/id c) id side]))])]
        (when (state/writer? s)
          [:div.row (button "Mark resolved as it is now" [:conflict/resolve (:change/id c) id])])])]))

(defn- test-link
  "A link to what test `nm`, \"a.b/f\", is defined as, showing `shown`."
  ([s nm] (test-link s nm nm))
  ([s nm shown]
   (let [[ns nm*] (str/split nm #"/" 2)]
     (link (in-change s {:page :var :ns ns :name nm*}) shown))))

(defn- thrown-text [{:result/keys [message type at]}]
  (str type ": " message (when-let [{:result/keys [name line]} (first at)] (str " (" name ", line " line ")"))))

(def ^:private told-apart "`compared/shown`, once for the same two texts." (memoize compared/shown))

(defn- values-said
  "Two values as rows, [label content] each; where they are collections of a
  kind, what differs is marked, and all there is can be asked for where some is
  left out."
  [labels values]
  (if-let [sides (told-apart (first values) (second values))]
    (concat (map vector labels sides)
            (when (some compared/shortened? sides)
              [["" [[:details [:summary "All of both"] (for [[l v] (map vector labels values)] (list [:p.muted l] [:pre (compared/whole v)]))]]]]))
    (map (fn [l v] [l [(compared/whole v)]]) labels values)))

(defn- failure-said
  "What a failure of a test says, [label content] each, what was seen after what
  was expected of it."
  [{:result/keys [arguments expected actual thrown path found]}]
  (let [text (fn [l t] (when t [[l [t]]]))
        {:keys [checked values known?]} (when-not thrown (compared/sides expected actual))]
    (concat (text "called with" arguments)
            (text "checked" checked)
            (cond values (values-said (if known? ["expected" "actual"] ["first" "second"]) values)
                  (and arguments expected actual) (values-said ["expected" "actual"] [expected actual])
                  :else (concat (text "expected" expected) (text "actual" actual)))
            (when path (text (str "at " path) (str found)))
            (text "threw" (some-> thrown thrown-text)))))

(defn- test-said
  "What is said of a test that failed besides its failures, [label content]
  each."
  [{:result/keys [failed late ended absent]}]
  (remove nil? [(when failed ["does not load" [(str (:result/name failed) ": " (:result/message failed))]])
                (when late ["too slow" [(str "not over after " late " ms")]])
                (when ended ["the process ended" [(:result/message ended)]])
                (when absent ["missing" ["not defined where it runs"]])]))

(defn- said-list [rows]
  (when (seq rows) (into [:dl.said-list] (mapcat (fn [[label content]] [[:dt label] [:dd (into [:pre] content)]])) rows)))

(defn- by-namespace
  "Tests or vars by `names`, \"a.b/f\" each, under their namespaces, once each."
  [s names]
  (into [:dl.by-ns]
        (mapcat (fn [[ns nms]]
                  [[:dt [:code ns]]
                   (into [:dd] (interpose ", ") (for [nm nms] (test-link s nm (second (str/split nm #"/" 2)))))]))
        (sort-by key (group-by #(first (str/split % #"/" 2)) (distinct names)))))

(def ^:private platform-names {:clj "JVM" :bb "babashka" :cljs "ClojureScript"})

(defn- failed-test
  "A test that failed: which, and what each of its failures says."
  [s by-platform? {:result/keys [name platform examples? failures seed out] :as t}]
  (let [[ns nm] (str/split name #"/" 2)]
    [:div.failed-test {:replicant/key [name platform]}
     [:h3 (test-link s name nm) (when examples? [:span.muted " examples"]) [:span.muted.in-ns " in " ns]
      (when by-platform? [:span.badge (platform-names platform)])]
     (said-list (test-said t))
     (for [{:result/keys [message line] :as f} failures]
       [:div.failure
        (when (or message line) [:p message (when line [:span.muted (if message (str " (line " line ")") (str "Line " line))])])
        (said-list (failure-said f))])
     (when seed [:p.muted "Made up from seed " [:code (str seed)]])
     (when (seq out) [:details [:summary "What it printed"] [:pre.code out]])]))

(defn- counts-text [{:keys [passed failed unknown]}]
  (str passed " passed" (when (pos? failed) (str ", " failed " failed")) (when (pos? unknown) (str ", " unknown " not run yet for this code"))))

(defn- tests-section [{:keys [data ui] :as s} p c]
  (when (state/runs-tests? s)
    (let [{:result/keys [counts by-platform failed-tests nowhere ignored unpinned passed?] :as r} (get data [:tests p c])
          {:keys [unknown left]} counts
          failed (state/part s [:failed c] failed-tests)]
      [:section.tests
       [:h2 "Tests "
        (when r [:span {:class ["badge" (case passed? true "added" false "removed" "changed")]}
                 (case passed? true "passed" false "failed" "not all known")])]
       (if-not r
         (waiting s [:tests p c])
         (list
          [:p (counts-text counts)
           (when (pos? left) [:span.muted (str " · " left (if (= 1 left) " asks" " ask") " the world: for the project's test command")])]
          (when by-platform
            (into [:ul.plain.platforms] (for [k [:clj :bb :cljs] :let [n (by-platform k)] :when n] [:li [:span.muted (platform-names k)] " " (counts-text n)])))
          (map #(failed-test s (some? by-platform) %) (:items failed))
          (show-more s failed)
          (when-let [names (seq (distinct (map :result/name nowhere)))]
            [:details [:summary (count names) " not run: the project is for no platform that takes them"] (by-namespace s names)])
          (when (seq unpinned)
            [:details [:summary "No result is kept: " (count unpinned) (if (next unpinned) " libraries" " library") " may change unnoticed"]
             (into [:ul] (map (fn [l] [:li [:code l]])) unpinned)])
          (when (seq ignored) [:p.muted "Nothing runs here on " (str/join ", " ignored) ", which the project says it is for."])))
       (when (and r (state/writer? s) (pos? unknown))
         (let [on? (= c (:testing ui))]
           [:div.row (button (if on? "Running…" (str "Run " unknown (if (= 1 unknown) " test" " tests"))) [:tests/run c] {:disabled? (boolean (:testing ui))})]))])))

(defn- untested-section
  "What the change adds with no pure test: what asks the world is left out, a
  test of that is no test of its logic."
  [{:keys [data] :as s} p c]
  (let [names (map :untested/name (remove :untested/impure? (get data [:untested p c]))), part (state/part s [:not-tested c] names)]
    (when (seq names)
      [:section.untested
       [:h2 "Not tested " [:span.badge.changed (count names)]]
       [:p.muted "No pure test reaches these, which the change adds or makes do something else."]
       (by-namespace s (:items part))
       (show-more s part)])))

(defn- with-change
  "The page of a change, once the change and its code are here: `(f c ix)`."
  [{:keys [route] :as s} f]
  (let [p (:project route)
        ps (state/projects s)
        c (state/change-of s)
        ix (state/code-of s)]
    (cond
      (nil? ps) (waiting s [:schema])
      (not (contains? ps p)) (unknown-project p)
      (state/versions-of-route s)
      [:section [:h1 "Several versions of " [:code (short-id (:rev route))]]
       [:p.note "This change is here as " (str/join " and as " (map #(subs % 0 (min 7 (count %))) (state/versions-of-route s)))
        ": it was rewritten in one place while a branch in another kept what it was. Its id does not say which is meant, so neither can be opened."]]
      ;; whether it is there in several versions, all changes say
      (and (state/no-change? s) (not (contains? (:data s) [:log p]))) (waiting s [:log p])
      (state/no-change? s) [:section [:h1 "No change " [:code (:rev route)]] [:p.note "No branch or change is named so here."]]
      (nil? c) (waiting s [:change p (:rev route)])
      (nil? ix) (waiting s [:code p (:change/id c)])
      :else (f c ix))))

(defn- change-page [{:keys [data route] :as s}]
  (with-change s
    (fn [c ix]
      (let [p (:project route) id (:change/id c)
            d (get data [:diff p id])
            cs (get data [:conflicts p id])]
        [:section
         (change-header s c)
         (conflicts-section s ix c cs)
         (tests-section s p id)
         (untested-section s p id)
         (if d (diff-section s ix d (state/listed s [:diff-units p id]) (state/list-key s [:diff-units p id])) (waiting s [:diff p id]))]))))

;; ---------------------------------------------------------------------------
;; A namespace

(defn- unit-section [s ix ns coll u]
  [:section.unit {:id (code/unit-label ix coll u) :replicant/key (str (second (code/unit-key coll u)))}
   (vc/unit coll u {:ix ix :ns ns :href-of (ref-href s ix)})])

(defn- ns-page [{:keys [data route] :as s}]
  (with-change s
    (fn [c ix]
      (let [p (:project route)
            id (:change/id c)
            ns (state/ns-of-route s)]
        (if (nil? ns)
          [:section [:h1 (:ns route)] [:p.note "No namespace " [:code (:ns route)] " in this change."]]
          (let [path (:ns/file ns)
                units (get data (state/units-key s p id ns))]
            [:section.ns-page
             [:div.title-row
              [:h1 (:ns/name ns)]
              [:span.muted " exported to " (link (in-change s {:page :file :path path}) path)]
              (history-link s {:of :ns :ns (:ns/name ns)})]
             (vc/ns-form ns {:ix ix :href-of (ref-href s ix)})
             (cond
               (nil? units) (waiting s (state/units-key s p id ns))
               (empty? units) [:p.note "No definitions yet."]
               :else (for [[coll u] units] (unit-section s ix ns coll u)))]))))))

;; ---------------------------------------------------------------------------
;; A var, a file

(defn- reference-link [s ix {:reference/keys [in count]}]
  (let [label (cond
                (:definition/id in) (if-let [v (get-in ix [:var-by-definition (:definition/id in)])]
                                      (link (in-change s {:page :var :ns (:ns/name (code/ns-of-var ix v)) :name (:var/name v)})
                                            (code/qualified-name ix v))
                                      "a definition")
                (:ns/id in) (let [ns (get-in ix [:ns-by-id (:ns/id in)])]
                              (link (in-change s {:page :ns :ns (:ns/name ns)}) "ns " (:ns/name ns)))
                (:file/path in) (link (in-change s {:page :file :path (:file/path in)}) (:file/path in))
                (:method/id in) "a method"
                (:extension/id in) "an extension"
                :else "?")]
    [:li label (when (> count 1) [:span.muted " ×" count])]))

(defn- mentioned-in
  "What of the project's kinds refers to what is shown: `ms`, as `:mentions`
  answers."
  [s ms]
  (when (seq ms)
    (let [o (state/own-of s)]
      (list [:h2 "Referred to by"]
            [:ul.plain (for [{:mention/keys [kind attributes entity]} ms]
                         [:li {:replicant/key (str (own/id entity))} [:span.muted (name kind) " "] (entity-link s o entity)
                          [:span.muted " · " (str/join ", " (map name attributes))]])]))))

(defn- var-page [{:keys [data route] :as s}]
  (with-change s
    (fn [c ix]
      (let [p (:project route) id (:change/id c)
            v (state/var-of-route s)]
        (if-not v
          [:section [:h1 (:ns route) "/" (:name route)] [:p.note "No such var in this change."]]
          (let [ns (code/ns-of-var ix v)
                d (when-let [did (:var/definition v)] (get data [:definition p id did]))
                refs (get data [:refs p id (:var/id v)])]
            [:section
             [:h1 [:span.muted (:ns/name ns) "/"] (:var/name v)
              (when (:var/macro? v) (list " " [:span.badge "macro"]))
              (when (:var/external? v) (list " " [:span.badge "library"]))
              (when-not (:var/external? v) (list " " (history-link s {:of :var :ns (:ns/name ns) :name (:var/name v)})))]
             (cond
               (:var/external? v) [:p.note "A library's var: its definition is not in the project."]
               (nil? (:var/definition v)) [:p.note "Defined by no definition of the project."]
               (nil? d) (waiting s [:definition p id (:var/definition v)])
               :else
               (list
                [:p.muted (link (in-change s {:page :ns :ns (:ns/name ns)}) "in " (:ns/name ns))]
                (vc/unit :definitions d {:ix ix :ns ns :href-of (ref-href s ix)})))
             [:h2 "Used in"]
             (cond
               (nil? refs) (waiting s [:refs p id (:var/id v)])
               (empty? refs) [:p.note "Nowhere."]
               :else [:ul.plain (for [r refs] (reference-link s ix r))])
             (mentioned-in s (get data [:mentions p id {:var/id (:var/id v)}]))]))))))

(defn- plain-page
  "What there is of kind `nm`, one that the project declares, as any is shown."
  [{:keys [route data] :as s} nm]
  (with-change s
    (fn [c ix]
      (let [{:keys [kinds by-kind] :as o} (state/own-of s)
            k (keyword nm), kind (get kinds k)
            named (own/naming kind)
            shown (sort-by str (remove #(or (= named %) (own/data? o %)) (keys (:kind/attributes kind))))
            es (sort-by (juxt (partial own/title kind) (comp str own/id)) (get by-kind k))
            part (state/part s [:of-kind k] es)
            asked (state/own-key s)]
        [:section
         [:h1 nm]
         (cond
           (nil? o) (waiting s [:kinds (:project route) (:change/id c)])
           (nil? kind) [:p.note "This change declares no such kind."]
           (not (contains? data asked)) (waiting s asked)
           (empty? es) [:p.note "None yet."]
           :else
           (list
            [:table.list
             [:thead [:tr [:th (when named (name named))] (for [a shown] [:th (name a)])]]
             [:tbody (for [e (:items part)]
                       [:tr {:replicant/key (str (own/id e))}
                        [:td (link (in-change s {:page :entity :kind nm :id (str (own/id e))}) (own/title kind e))]
                        (for [a shown] [:td (when-some [v (get e a)] (cond (= a (own/parts kind)) (str (count v))
                                                                                   (= :text (get-in kind [:kind/attributes a :type])) (own/first-line v)
                                                                                   :else (if (string? v) (or (:brief (of-text v)) (own/first-line v)) (own-value s ix o v))))])])]]
            (show-more s part)))]))))

(defn- drawn
  "What view `v` drew, of the page's: {:page hiccup}, {:error} or {:waits key}."
  [s ix {:view/keys [draw pull] :as v}]
  (let [{:keys [error] f :draw} (state/program s v)
        ks (state/view-keys s), late (first (remove (partial contains? (:data s)) ks))
        o (state/own-of s), place (partial place-of s ix o)
        no (some #(when (get-in s [:errors %]) %) ks)]
    (cond
      (not (and draw pull)) {:error {:message "What it is drawn by is not in this change"}}
      no {:error {:message (state/error-message (get-in s [:errors no]))}}
      error {:error error}
      (or late (nil? f)) {:waits late}
      :else
      (let [{:keys [hiccup error]} (f (get-in s [:data (last ks)]) (get-in s [:ui :view] {}))]
        (if error
          {:error error}
          (try {:page (brought/page {:link (fn [to body]
                                             (if-let [[r called] (place to)]
                                               (apply link r (or (seq body) [called]))
                                               (into [:span.muted] (or (seq body) ["something that is gone"]))))
                                     :text (fn [t] [:span (own-value s ix o t)])
                                     :action (partial brought/action (comp first place))}
                                    hiccup)}
               (catch #?(:clj Exception :cljs :default) e {:error {:message (ex-message e)}})))))))

(defn- view-page
  "The page of view `v`, one the project brings: what it draws, or why it does
  not, and then the plain page of the kind it stands in for."
  [s {:view/keys [name shows] :as v}]
  (with-change s
    (fn [_ ix]
      (let [plain? (get-in s [:ui :plain?])
            plain (when shows (plain-page s (clojure.core/name shows)))
            {:keys [page error waits]} (when (and (not plain?) (state/trusted? s)) (drawn s ix v))
            turn (fn [label to] (when shows [:div.row (button label [:ui/set :plain? to] {:class ["small"]})]))]
        (cond
          plain? [:section (turn (str "Show " name) false) plain]
          (nil? (state/trusted? s)) (waiting s [:projects [(get-in s [:route :project])]])
          (not (state/trusted? s)) [:section (untrusted s) (or plain [:h1 name])]
          error [:section [:div.banner [:span [:strong name] " cannot be drawn: " (brought/told error)]] plain]
          page [:section [:h1 name] (turn "Plain table" true) [:div.brought page]]
          :else [:section [:h1 name] (waiting s waits)])))))

(defn- kind-page
  "What there is of a kind that the project declares: by its own page for that,
  if it brings one."
  [{:keys [route] :as s}]
  (let [v (state/view-of-route (update s :ui dissoc :plain?))]
    (if v (view-page s v) (plain-page s (:kind route)))))

(defn- brought-page
  "A page that the project brings."
  [{:keys [route] :as s}]
  (if-let [v (state/view-of-route s)]
    (view-page s v)
    (with-change s
      (fn [c _]
        (let [k (some #(when-not (contains? (:data s) %) %) [[:kinds (:project route) (:change/id c)] (state/own-key s)])]
          [:section (if k (waiting s k) [:p.note "This change has no such view."])])))))

(defn- entity-page
  "One thing of a kind that the project declares: what it says, and what refers
  to it."
  [{:keys [route data] :as s}]
  (with-change s
    (fn [c ix]
      (let [{:keys [kinds of] :as o} (state/own-of s)
            p (:project route), l (state/entity-of-route s), all (state/entity-key s), e (if all (get data all) (get of l)), its-parts (own/parts (get kinds (keyword (:kind route))))
            asked (or all (state/own-key s))]
        [:section
         (cond
           (nil? o) (waiting s [:kinds p (:change/id c)])
           (and l (not (contains? data asked))) (waiting s asked)
           (nil? e) [:p.note "None of " (:kind route) " is this in the change."]
           :else
           (list
            [:h1 (own/title (get kinds (keyword (:kind route))) e) " " (history-link s {:of :entity :kind (:kind route) :id (:id route)})]
            [:p.muted (link (in-change s {:page :kind :kind (:kind route)}) (:kind route)) " " [:code (:id route)]]
            [:table.list [:tbody (for [[a v] (own/said e) :when (not= a its-parts)] [:tr {:replicant/key (str a)} [:th (name a)] [:td.said (own-said s ix o [(own/id e) a] a v)]])]]
            (when its-parts (own-parts s ix o (get e its-parts)))
            (mentioned-in s (get data [:mentions p (:change/id c) l]))))]))))

(defn- files-of
  "The files of the route's change, those that are here."
  [{:keys [route data] :as s}]
  (files/listed (state/code-of s) (get data [:assets (:project route) (:change/id (state/change-of s))]) (get data (state/pages-key s))))

(defn- place
  "Element `x`, the page being brought to it where the route names it, by its
  id."
  [{:keys [route]} [tag attrs & body :as x]]
  (if (and (map? attrs) (:id attrs) (= (:id attrs) (:at route)))
    (into [tag (assoc attrs :replicant/on-mount [[:page/at (:id attrs)]])] body)
    x))

(defn- by-syntax "Text `text` in `language`, coloured once that is known." [s language text]
  (colours/shown text (get-in s [:colours [language text]])))

(defn- text-of
  "File `text`, its lines numbered, each number a link to its line."
  [{:keys [route] :as s} text]
  (let [here (route/path (dissoc route :at))
        at (some->> (:at route) (re-find #"^L(\d+)$") second parse-long)]
    [:div.file-text {:replicant/key :text}
     [:pre.nums (for [n (range 1 (inc (content/lines text))) :let [id (str "L" n)]]
                  (place s [:a {:id id :href (str here "#" id) :replicant/key n} (str n)]))]
     [:pre.code.text (when at [:span.line-at {:style {:top (str "calc(0.6rem + " (* 1.5 (dec at)) "em)")}}]) (by-syntax s (colours/language (:path route)) text)]]))

(defn- markdown-of
  "Markdown `text` of the route's file, read as such: a link to a file of the
  change leads to its page, a picture in it is shown."
  [{:keys [data route] :as s} text]
  (let [fs (files-of s), from (:path route), c (:change/id (state/change-of s))
        to (fn [url] (some->> (files/led-to fs from url) (in-change s) route/path))
        image (fn [url alt] (if-let [src (:asset/picture (get data [:asset (:project route) c (:path (files/target from url))]))]
                              [:img {:src src :alt alt}]
                              [:span.muted alt]))]
    (into [:div.message.document {:replicant/key :document}] (map (partial place s)) (marked/document text {:to to :image image :coded (fn [l code] [:pre.code (by-syntax s l code)])}))))

(defn- file-buttons
  "What can be done with a file: `text` copied, `content` downloaded; and, where
  it reads as more than its text, that or its text shown."
  [{:keys [route]} {:keys [text content turn]}]
  [:div.row.file-buttons
   (when turn (button (if (:source? turn) (:label turn) "Source") [:ui/set :source? (not (:source? turn))] {:class ["small"]}))
   (when text (button "Copy" [:copy text] {:class ["small"]}))
   (button "Download" [:asset/download (:path route) (or content text)] {:class ["small"]})])

(defn- file-page [{:keys [data route] :as s}]
  (with-change s
    (fn [c ix]
      (let [k [:text (:project route) (:change/id c) (:path route)]
            ns (ns-of-file ix (:path route))
            t (get data k)]
        [:section {:replicant/key (:path route)}
         [:div.title-row
          [:h1 (:path route)]
          (if ns
            [:span.muted " how " (link (in-change s {:page :ns :ns (:ns/name ns)}) (:ns/name ns)) " is exported"]
            [:span.muted " data"])
          (when t (file-buttons s {:text t}))]
         (cond
           (contains? (:errors s) k) (waiting s k)
           (and (contains? data k) (nil? t)) [:p.note "Not a code file of this change."]
           (nil? t) (waiting s k)
           :else (text-of s t))]))))

(defn- asset-page
  "One of the project's other files: a picture, Markdown as it reads, or its
  text."
  [{:keys [data route] :as s}]
  (with-change s
    (fn [c _]
      (let [path (:path route)
            k [:asset (:project route) (:change/id c) path]
            {:asset/keys [content text picture executable?] :as a} (get data k)
            reads (cond picture "Picture" (and text (content/markdown? path)) "Preview")
            source? (and text (state/source? s))]
        [:section {:replicant/key path}
         [:div.title-row
          [:h1 path]
          (when a [:span.muted (content/size-label (content/size content)) (when executable? " · executable")])
          (when a (history-link s {:of :asset :path path}))
          (when a (file-buttons s {:text text :content content :turn (when (and reads text) {:label reads :source? source?})}))]
         (cond
           (contains? (:errors s) k) (waiting s k)
           (and (contains? data k) (nil? a)) [:p.note "No such file in this change."]
           (nil? a) (waiting s k)
           (and picture (not source?)) [:div.picture [:img {:src picture :alt path}]]
           (and reads (not source?)) (markdown-of s text)
           text (text-of s text)
           :else [:p.note "Not text."])]))))

(defn- history-page
  "The history of a var, a namespace, another file or something of the project's
  kinds, as seen from the route's change: each change that touched it, newest
  first, with what it did to it."
  [{:keys [route] :as s}]
  (with-change s
    (fn [c ix]
      (let [p (:project route)
            q (state/history-of s)
            k [:history p (:change/id c) q]
            {h :items :as listed} (when q (state/listed s k))
            {:keys [of ns name path kind id]} route
            [title back] (case of
                           :var [(list [:span.muted ns "/"] name) {:page :var :ns ns :name name}]
                           :ns [ns {:page :ns :ns ns}]
                           :asset [path {:page :asset :path path}]
                           :entity [(if-let [e (get-in (state/own-of s) [:of (state/entity-of-route s)])]
                                      (own/title (get-in (state/own-of s) [:kinds (keyword kind)]) e)
                                      (str kind " " (subs id 0 8)))
                                    {:page :entity :kind kind :id id}])]
        [:section.history
         [:div.title-row
          [:h1 [:span.muted "History of "] title]
          (link (in-change s back) "now")]
         (cond
           (nil? q) [:p.note (if (= :asset of) "Loading…" "Nothing by this name in this change.")]
           (nil? listed) (waiting s (state/list-key s k))
           (empty? h) [:p.note "No change before this one touched it."]
           :else
           (list
            (for [{:history/keys [change entries description author] at :history/date} h]
              [:div.step {:replicant/key change}
               [:h2 (change-link s change)
                " " (subject description)
                [:span.meta " · " (:author/name author) " · " (date at)]]
               (diff-body s ix change entries)])
            (show-more s listed)))]))))

(defn- not-found-page [{:keys [route]}]
  [:section [:h1 "Not found"] [:p.note "Nothing is at " [:code (:path route)] "."]])

;; ---------------------------------------------------------------------------
;; The left pane

(defn- tree-node [on? & body]
  (into [:div {:class (cond-> ["tree-node"] on? (conj "on"))}] body))

(defn- file-node
  "A file in the tree: the page of what it holds, and, of code, its vars when
  open."
  [{:keys [route] :as s} ix here {:keys [name path ns asset] :as f}]
  (let [{:keys [page]} route
        vars (when ns (->> (get-in ix [:vars-by-ns (:ns/id ns)]) (remove :var/external?) (sort-by :var/name)))
        open? (get-in s [:ui :open path] (= path here))]
    [:li {:replicant/key path}
     (tree-node (and (= path here) (not= :var page))
                [:span.twisty (when (seq vars) {:on {:click [[:tree/open path (not open?)]]}})
                 (when (seq vars) (if open? "▾" "▸"))]
                [:a {:href (route/path (in-change s (:route f)))
                     :title (cond ns (:ns/name ns)
                                  asset (str (content/size-label (:asset/size asset)) (when (:asset/executable? asset) " · executable")))}
                 name])
     (when (and open? (seq vars))
       [:ul.tree
        (for [v vars :let [vn (:var/name v), nm (:ns/name ns)]]
          [:li {:replicant/key vn}
           (tree-node (and (= :var page) (= nm (:ns route)) (= vn (:name route)))
                      [:span.twisty]
                      [:a {:href (route/path (in-change s {:page :var :ns nm :name vn}))
                           :class (when-not (:var/definition v) "muted")}
                       vn])])])]))

(defn- dir-nodes
  "What is in directory `d` of the tree, directories first; one is open when
  chosen so, or when what the page shows, the file at `here`, is in it."
  [s ix here {:keys [dirs files]}]
  [:ul.tree
   (for [{:keys [name path] :as d} dirs :let [open? (get-in s [:ui :open path] (files/within? path here))]]
     [:li {:replicant/key path}
      [:div.tree-node.dir {:on {:click [[:tree/open path (not open?)]]}} [:span.twisty (if open? "▾" "▸")] name]
      (when open? (dir-nodes s ix here d))])
   (for [f files] (file-node s ix here f))])

(defn- files-pane
  "The left pane's files of the route's change, as a tree, between the views it
  brings and the kinds it declares."
  [{:keys [route] :as s}]
  (let [c (state/change-of s)
        ix (when c (state/code-of s))
        page (:page route)]
    (cond
      (state/no-change? s) [:p.note "No such change."]
      (nil? c) (waiting s [:change (:project route) (:rev route)])
      (nil? ix) (waiting s [:code (:project route) (:change/id c)])
      :else
      (let [own (state/own-of s)
            all (files-of s)
            here (files/at all route)]
        [:div.tree
         (when-let [vs (seq (brought/views own))]
           (list
            [:h3 "Views"]
            [:ul.tree
             (for [{:view/keys [id] :as v} vs]
               [:li {:replicant/key (str id)}
                (tree-node (= id (:view/id (state/view-of-route s))) [:span.twisty] (link (in-change s {:page :view :id (str id)}) (:view/name v)))])]))
         [:h3 "Files"]
         (dir-nodes s ix here (files/tree all))
         (when-let [ks (seq (:kinds own))]
           (list
            [:h3 "Kinds"]
            [:ul.tree
             (for [[k] ks :let [nm (name k)]]
               [:li {:replicant/key nm}
                (tree-node (and (not here) (#{:kind :entity} page) (= nm (:kind route))) [:span.twisty] (link (in-change s {:page :kind :kind nm}) nm))])]))]))))

(defn- project-head
  "Above the project's changes: what the project has, its changes and the log of
  its operations."
  [{:keys [route]}]
  (let [ops? (= :ops (:page route))
        tab (fn [page on? label] [:a {:href (route/path {:page page :project (:project route)}) :class (when on? "on")} label])]
    [:nav.tabs (tab :log (not ops?) "Changes") (tab :ops ops? "Operations")]))

(defn- change-head
  "Above what is in the route's change: the way back to the project's changes,
  and which change it is."
  [{:keys [route] :as s}]
  (let [{:change/keys [id description branches conflicted?]} (state/change-of s)]
    [:div.side-change
     [:button.back {:title "Back to the changes of the project" :on {:click [[:ui/set :pane :project]]}} "‹ Changes"]
     [:a.side-title {:href (route/path (in-change s {:page :change})) :class (when (= :change (:page route)) "on") :title "What this change is"}
      (if id (subject description) (short-id (:rev route)))]
     (when id
       [:div.meta [:code.change (subs id 0 (min 8 (count id)))]
        (for [b branches] [:span.badge.branch b])
        (when conflicted? [:span.badge.conflict "conflict"])])]))

(defn- side-pane
  "The left pane, one level at a time: the project's changes, or what is in
  one."
  [s]
  (let [level (state/side-level s)
        [head body] (case level :project [project-head changes-pane] :change [change-head files-pane])]
    [:aside.pane.side
     (head s)
     ;; each scrolls on its own
     [:div.side-body {:replicant/key level} (body s)]]))

;; ---------------------------------------------------------------------------
;; The frame

(defn- searched
  "The search box: what it `finds`, and the `hits` of what is in it, [link-to
  content hint] each; nil while they are not here."
  [s finds hits]
  (let [q (get-in s [:ui :search])]
    [:div.search
     [:input.text {:type "search" :placeholder finds :aria-label finds :value (or q "")
                   :on {:input [[:ui/set :search :event.target/value]]}}]
     (cond
       (seq hits) [:ul.hits (for [[to content hint] hits]
                              [:li {:on {:click [[:ui/set :search ""]]}} [:a to content " " [:span.muted hint]]])]
       (and hits (search/asked q)) [:ul.hits [:li.muted.none "Nothing is found"]])]))

(defn- search-box
  "What it finds is as the left pane: among the project's changes one of them, in
  a change what is in it."
  [{:keys [route data ui] :as s}]
  (let [p (:project route), q (:search ui)]
    (cond
      (not (contains? (state/projects s) p)) nil
      (= :project (state/side-level s))
      (let [to (fn [c] (if (:pick ui) {:role "button" :on {:click [[:log/select c]]}} {:href (route/path {:page :change :project p :rev c})}))
            found (get data (state/search-key s))]
        (searched s "Find a change or branch"
                  (when found
                    (for [{:keys [change label description hint]} (search/in-project (get data [:branches p]) found q)]
                      [(to change) (if label [:span.badge.branch label] (subject description)) hint]))))
      :else
      (when-let [ix (state/code-of s)]
        (searched s "Find a var, namespace or file"
                  (for [{:keys [label hint route]} (search/found ix (files-of s) q)]
                    [{:href (route/path (in-change s route))} [:code label] hint]))))))

(defn- crumbs [{:keys [route] :as s}]
  (let [{:keys [project rev ns name page]} route]
    (when project
      [:nav.crumbs
       (link {:page :projects} "Projects") " / " (link {:page :log :project project} project)
       (when rev (list " / " (link {:page :change :project project :rev rev} (short-id rev))))
       (when (and ns (not= :ns page)) (list " / " (link (in-change s {:page :ns :ns ns}) ns)))
       (when name (list " / " name))])))

(defn- toasts [s]
  [:div.toasts
   (for [{:keys [id kind message]} (:toasts s)]
     [:div {:class ["toast" (name kind)] :replicant/key id :on {:click [[:toast/close id]]}} message])])

(defn- content [{:keys [route] :as s}]
  (case (:page route)
    :projects (projects-page s)
    :log (project-page s)
    :ops (ops-page s)
    :change (change-page s)
    :ns (ns-page s)
    :var (var-page s)
    :file (file-page s)
    :asset (asset-page s)
    :kind (kind-page s)
    :view (brought-page s)
    :entity (entity-page s)
    :history (history-page s)
    (not-found-page s)))

(defn page
  "The whole page of state `s`: in a project, two panes, its changes or what is
  in one on the left, and what is chosen there on the right."
  [{:keys [route] :as s}]
  [:div.app
   [:header.top
    (link {:page :projects} [:span.brand "CloDolt"])
    (crumbs s)
    (search-box s)]
   (if (contains? (state/projects s) (:project route))
     [:div.panes
      (side-pane s)
      [:main.pane.content [:div.page (content s)]]]
     [:main.page (content s)])
   (toasts s)])
