(ns robertluo.clodolt.web.actions
  "What the web client's actions do, pure: `(act state action)` answers
  [state effects]. Actions are data, from the pages (Replicant's event
  data) and from the client (a write answered, a key pressed). Effects are
  data the client runs: those of `web.editor`, and

    [:write {:pattern p :what \"Describe\" :then action}]
        one write on the API (POST /api); answered by [:wrote what result
        then] (`then` with the result added, when there is one) or
        [:write-failed what error else], `:else` being an action too
    [:navigate route]  [:later ms action]  [:scroll-to id]
    [:copy text]       answered by [:copied done?]

  Every write is one CloDolt operation (docs/api.md): the pages see what
  it did through their subscriptions."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.brought :as brought]
            [robertluo.clodolt.web.editor :as editor]
            [robertluo.clodolt.web.graph :as graph]
            [robertluo.clodolt.web.state :as state]))

(defn- project [s] (get-in s [:route :project]))

(defn- write
  "The effect of writing `sub` in the route's project."
  ([s what sub] (write s what sub nil))
  ([s what sub then]
   [:write {:pattern {:projects {(keyword (project s)) sub}} :what what :then then}]))

(defn- with-route
  "A route in the route's project and change."
  [s r]
  (merge (select-keys (:route s) [:project :rev]) r))

(defmulti act* (fn [_ [action]] action))

(defn act
  "What `action` does to state `s`: [state effects]."
  [s action]
  (act* s action))

(defmethod act* :default [s _] [s []])

(defmethod act* :retry [s _] [(state/retry s) []])

(defmethod act* :toast/close [s [_ id]] [(state/untoast s id) []])

(defmethod act* :ui/set [s [_ k v]] [(assoc-in s [:ui k] v) []])

(defmethod act* :list/more [s [_ k]] [(update-in s [:ui :more k] (fnil inc 0)) []])

(defmethod act* :view/set [s [_ k v]] [(assoc-in s [:ui :view k] v) []])

(defmethod act* :view/transact
  ;; all of it or nothing, as one operation
  [s [_ effects]]
  (let [nm (:view/name (state/view-of-route s))]
    [s [(write s nm {:operations {[nil {:op/kind :transact :op/description (str "View " nm)
                                        :op/effects (brought/written effects (:change/id (state/change-of s)))}] '?operations}})]]))

(defmethod act* :view/refused [s [_ message]] [(state/toast s :error message) []])

(defmethod act* :navigate [s [_ r]] [s [[:navigate (with-route s r)]]])

(defmethod act* :ui/enter
  [s [_ {:keys [key]} k on-enter]]
  (if (= "Enter" key)
    (act s (mapv #(if (= :ui/value %) (get-in s [:ui k]) %) on-enter))
    [s []]))

(defmethod act* :confirm
  [s [_ a]]
  (if (= a (get-in s [:ui :confirm]))
    (act (update s :ui dissoc :confirm) a)
    [(assoc-in s [:ui :confirm] a) []]))

;; ---------------------------------------------------------------------------
;; Writes answered

(defmethod act* :wrote
  [s [_ what result then]]
  (let [s (state/toast s :info (str what ": done"))]
    (if then (act s (cond-> then (some? result) (conj result))) [s []])))

(defmethod act* :write-failed
  [s [_ what error else]]
  (let [s (state/toast s :error (str what ": " (state/error-message error)))]
    (if else (act s else) [s []])))

;; ---------------------------------------------------------------------------
;; Tests

(defmethod act* :tests/run
  [s [_ c]]
  (if (get-in s [:ui :testing])
    [s []]
    [(assoc-in s [:ui :testing] c)
     [[:write {:pattern {:projects {(keyword (project s)) {:test-results {{:change/id c :result/run? true} '?t}}}}
               :what "Run tests" :then [:tests/ran (project s) c] :else [:tests/ran nil nil nil]}]]]))

(defmethod act* :tests/ran
  [s [_ p c result]]
  [(cond-> (update s :ui dissoc :testing) result (state/arrived [:tests p c] result)) []])

;; ---------------------------------------------------------------------------
;; History

(defmethod act* :log/select
  [s [_ c]]
  (let [{:keys [pick]} (:ui s)]
    (cond
      (and pick (not= c (:source pick)))
      (let [s (update s :ui dissoc :pick)]
        (case (:kind pick)
          :rebase (act s [:history/rebase (:source pick) c])
          :merge (act s [:history/merge (:source pick) c])
          :squash (act s [:history/squash-line c (:source pick)])
          [s []]))
      pick [(update s :ui dissoc :pick) []]
      :else [(assoc-in s [:ui :pane] :project)
             [[:navigate {:page :change :project (project s) :rev c}]]])))

(defmethod act* :log/pick
  [s [_ kind c]]
  [(-> s (assoc-in [:ui :pick] {:kind kind :source c}) (assoc-in [:ui :pane] :project)) []])

(defmethod act* :asset/download
  [s [_ path content]]
  [s [[:download (last (str/split path #"/")) content]]])

(defmethod act* :copy [s [_ text]] [s [[:copy text]]])
(defmethod act* :copied [s [_ done?]] [(if done? (state/toast s :info "Copied") (state/toast s :error "The browser did not let it be copied")) []])

(defmethod act* :page/at [s [_ id]] [s [[:scroll-to id]]])

(defmethod act* :tree/open [s [_ nm open?]] [(assoc-in s [:ui :open nm] open?) []])

(defmethod act* :project/trust [s _]
  [s [(write s "Trust the project" {:project {[{:project/name (project s)} {:project/trusted? true}] '?project}})]])

(defmethod act* :log/cancel [s _] [(update s :ui dissoc :pick :describe :confirm) []])

(defmethod act* :history/new
  [s [_ parents open?]]
  [s [(write s (if (= 2 (count parents)) "Merge" "New change")
             {:changes {[nil {:change/parents (vec parents)}] '?changes}}
             [:history/made open?])]])

(defmethod act* :history/made
  [s [_ open? result]]
  (let [c (:change/id (get result 'changes))]
    (cond
      (nil? c) [s []]
      open? [s [[:navigate (merge {:page :change :project (project s) :rev c} (when (map? open?) open?))]]]
      :else [s []])))

(defmethod act* :history/describe
  [s [_ c text]]
  (let [text (if (some? text) text (get-in s [:ui :describe]))]
    [(update s :ui dissoc :describe)
     [(write s "Describe" {:changes {[{:change/id c} {:change/description (str/trim (or text ""))}] '?changes}})]]))

(defmethod act* :history/abandon
  [s [_ c parent]]
  [s [(write s "Abandon" {:changes {[{:change/id c} nil] '?changes}}
             (when (= c (:change/id (state/change-of s)))
               [:navigate (if parent {:page :change :project (project s) :rev parent} {:page :log :project (project s)})]))]])

(defmethod act* :history/squash
  [s [_ c]]
  [s [(write s "Squash" {:operations {[nil {:op/kind :squash :op/change c}] '?operations}})]])

(defmethod act* :history/squash-line
  ;; as `robertluo.clodolt/squash` has it
  [s [_ from to]]
  (if-let [line (graph/line (state/changes s) from to)]
    [s [(write s "Squash" {:operations {[nil {:op/kind :transact
                                              :op/description (str "Squash " (count line) (if (next line) " changes" " change") " up to "
                                                                   (subs to 0 12) " into " (subs from 0 12))
                                              :op/effects (mapv (fn [c] [:operations nil {:op/kind :squash :op/change c}]) line)}]
                                        '?operations}})]]
    [(state/toast s :error "Squash: pick a change under this one, with no merge between them") []]))

(defmethod act* :history/rebase
  [s [_ c dest]]
  [s [(write s "Rebase" {:changes {[{:change/id c} {:change/parents [dest]}] '?changes}})]])

(defmethod act* :history/merge
  [s [_ a b]]
  (act s [:history/new [a b] true]))

(defmethod act* :branch/set
  [s [_ nm c exists?]]
  (let [nm (str/trim (or nm (get-in s [:ui :branch]) ""))
        exists? (if (some? exists?) exists? (boolean (some #(= nm (:branch/name %)) (get-in s [:data [:branches (project s)]]))))]
    (if (str/blank? nm)
      [s []]
      [(update s :ui dissoc :branch)
       [(write s (str "Branch " nm)
               {:branches {(if exists?
                             [{:branch/name nm} {:branch/change c}]
                             [nil {:branch/name nm :branch/change c}])
                           '?branches}})]])))

(defmethod act* :branch/delete
  [s [_ nm]]
  [s [(write s (str "Delete branch " nm) {:branches {[{:branch/name nm} nil] '?branches}})]])

(defmethod act* :ops/undo
  [s _]
  [s [(write s "Undo" {:operations {[nil {:op/kind :undo}] '?operations}})]])

(defmethod act* :ops/restore
  [s [_ op]]
  [s [(write s "Restore" {:operations {[nil {:op/kind :restore :op/restores op}] '?operations}})]])

;; ---------------------------------------------------------------------------
;; Code

(defmethod act* :conflict/take
  [s [_ c id side]]
  [s [(write s (str "Take " (name side)) {:conflicts {[{:change/id c :conflict/id id} {:conflict/take side}] '?conflicts}})]])

(defmethod act* :conflict/resolve
  [s [_ c id]]
  [s [(write s "Resolve" {:conflicts {[{:change/id c :conflict/id id} nil] '?conflicts}})]])

(defn- ns-file
  "The path of a new namespace's file, by the project's habit: under the
  source folder of its other namespaces."
  [ix nm]
  (let [rel (str (-> nm (str/replace "-" "_") (str/replace "." "/")) ".clj")
        sample (some #(when-let [f (:ns/file %)] [(:ns/name %) f]) (remove :ns/external? (:namespaces ix)))
        root (if-let [[n f] sample]
               (let [own (str (-> n (str/replace "-" "_") (str/replace "." "/")))]
                 (if-let [i (str/index-of f own)] (subs f 0 i) "src/"))
               "src/")]
    (str root rel)))

(defmethod act* :ns/create
  [s [_ c nm]]
  (let [nm (str/trim (or nm (get-in s [:ui :new-ns]) ""))]
    (if-not (re-matches #"[a-zA-Z][\w.*+!?<>=-]*" nm)
      [(state/toast s :error "A namespace's name is a symbol: a.b.c") []]
      [(update s :ui dissoc :new-ns)
       [(write s (str "New namespace " nm)
               {:namespaces {[nil {:change/id c :ns/name nm :ns/file (ns-file (state/code-of s) nm)}] '?namespaces}}
               [:navigate {:page :ns :ns nm}])]])))

(defmethod act* :ns/delete
  [s [_ c id]]
  [s [(write s "Delete namespace" {:namespaces {[{:change/id c :ns/id id} nil] '?namespaces}} [:navigate {:page :change}])]])

;; ---------------------------------------------------------------------------
;; Editing

(defmethod act* :edit/start
  [s [_ c path]]
  (editor/start s (project s) c path))

(defmethod act* :edit/stop [s _] (editor/stop s))

(defmethod act* :edit/create
  [s [_ text]]
  (let [[s fx] (editor/create s (or text (get-in s [:ui :new-def])))]
    [(update s :ui dissoc :new-def) fx]))
(defmethod act* :edit/select [s [_ k path]] (editor/select s k path))
(defmethod act* :edit/key [s [_ k]] (editor/key-down s k))
(defmethod act* :edit/input [s [_ text]] (editor/input-text s text))
(defmethod act* :edit/input-key [s [_ k]] (editor/input-key s k))
(defmethod act* :edit/choose [s [_ i]] (editor/input-choose s i))
(defmethod act* :edit/commit [s [_ k]] (editor/commit s k))
(defmethod act* :edit/discard [s [_ k]] (editor/discard s k))
(defmethod act* :edit/idle [s [_ n]] (editor/idle s n))
(defmethod act* :live/data [s [_ data]] (editor/live-data s data))
(defmethod act* :live/status [s [_ st]] (editor/status s st))
(defmethod act* :live/saved [s [_ k]] (editor/saved s k))
(defmethod act* :live/refused [s [_ k error]] (editor/refused s k error))

(defmethod act* :live/failed
  [s [_ what error]]
  [(state/toast s :error (str what ": " (state/error-message error))) []])
