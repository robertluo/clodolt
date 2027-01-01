(ns robertluo.clodolt.checkout
  "What directories hold, and what goes between one and a project. Pure: a
  directory is a value, {:directory :files :view :base :bare?} (as
  `robertluo.clodolt.directory/value` reads one), and `known` is as
  `robertluo.clodolt.layout` has it. See docs/data-model.md, Directories.

  An effect on a directory is [collection query value], as on a project:

    [:files  nil                         {:file/path p :file/text s}]
    [:files  {:file/path p :file/was h}  {:file/text s}]
    [:assets {:asset/path p :asset/was h} {:asset/content bytes :asset/executable? b}]
    [:view   {:view/commit c}            {:view/project :view/change :view/commit :view/entities …}]

  value nil removes a file. `:file/was` and `:asset/was` say what the file held
  (`file-hash`) when the effect was worked out. The view is what the directory
  shows: kept under .clodolt/."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.layout :as layout]))

(defn- refuse
  ([type message] (refuse type message {}))
  ([type message data] (throw (ex-info message (assoc data :type type)))))

(defn- edited? [{:keys [entities removed]}]
  (boolean (or (some seq (vals entities)) (some seq (vals removed)))))

(defn- edit-summary [{:keys [entities removed]}]
  (str/join ", " (concat (for [[k es] entities :when (seq es)] (str (count es) " " (name k) " written"))
                         (for [[k ids] removed :when (seq ids)] (str (count ids) " " (name k) " removed")))))

(defn- compared
  "What the files of directory value `d` say that entities `base` do not:
  `layout/rebuilt`'s answer, with `views/delta`'s."
  [known d change base opts]
  (let [old (unshape/graph base)
        {:keys [files resolved]} (formats/unmarked (:formats d) old (:files d))
        {:keys [graph] :as r} (update (layout/rebuilt known files (formats/as-files (:formats d) old) (assoc opts :resolved resolved))
                                      :graph #(formats/as-entities (:formats d) old %))]
    (-> (merge r (views/delta base (shape/entities change graph)))
        (update :report merge (formats/report (:formats d) old graph)))))

;; ---------------------------------------------------------------------------
;; From a directory to a project

(defn- besides
  "What a view has different from entities `base` that is no code, `entities` and
  `removed` being its delta: {what {:changed :added :removed}}, what being a collection,
  or the name of a kind the project declares; none where there is nothing."
  [base {:keys [entities removed]}]
  (let [kind-of (into {} (for [{:kind/keys [name attributes]} (concat (:kinds base) (:kinds entities))]
                           [(kinds/id-key {:attributes attributes}) name]))
        there (views/keyed base)]
    (reduce (fn [m [what how]] (update-in m [what how] (fnil inc 0)))
            {}
            (for [k [:assets :decisions :platforms :kinds :entities]
                  :let [id-of (views/id-keys k), what (fn [id] (if (= :entities k) (kind-of (key (first id))) k))]
                  [id how] (concat (for [e (k entities), :let [id (id-of e)]] [id (if (get-in there [k id]) :changed :added)])
                                   (for [id (k removed)] [id :removed]))]
              [(what id) how]))))

(defn synced
  "The effects writing the edits of view `d` into its change; `:read` is the
  code of its files by itself."
  [known {:keys [view base] :as d} opts]
  (let [{:keys [change commit branch]} view
        {:keys [report expansion-errors unread entities removed read] :as r} (compared known d change base opts)]
    {:read read
     :tx-data (if (edited? r)
                [[:operations nil
                  (cond-> {:op/kind :sync :op/change change :op/base commit
                           :op/entities (update-vals entities (fn [es] (mapv #(assoc % :change/id change) es)))
                           :op/removed removed}
                    branch (assoc :op/branch branch))]]
                [])
     :report (cond-> (assoc report :expansion-errors expansion-errors :besides (besides base r)) (seq unread) (assoc :libraries-unread unread))}))

(defn imported
  "The effects reading project directory `d` onto `branch` of a project, which
  holds no code yet, as one change. The project is told as {:name :heads
  :graph-at (fn [commit]) :admin?}, the last whether where it lives may be set."
  [known {:keys [directory] :as d} {:keys [name heads graph-at admin?]} {:keys [branch] :or {branch "main"} :as opts}]
  (let [tip (or (get heads branch) (refuse :not-found (str "No branch " branch)))
        _ (when (seq (:files (graph-at tip)))
            (refuse :invalid-mutation "The branch already holds a graph; import needs an empty one"))
        {read :graph :keys [sources assets expansion unread]} (layout/read-in known (:files d) opts)
        g (formats/as-entities (:formats d) {} read)
        title (str "Import " (peek (str/split directory #"[/\\\\]")))
        entities (into {} (for [[k es] (shape/entities :import g) :when (seq es)] [k (vec es)]))]
    {:tx-data (cond-> [[:changes nil {:change/id :import :change/parents [branch] :change/description title}]
                       [:operations nil {:op/kind :sync :op/change :import :op/entities entities}]
                       [:branches {:branch/name branch :branch/commit tip} {:branch/change :import}]]
                ;; where its tests run beside
                admin? (conj [:project {:project/name name} {:project/directory directory}]))
     :tx-meta {:description title}
     :report (cond-> (into {:files (count sources)
              :assets (count assets)
              :units (count (:units g))
              :nodes (reduce + (map #(count (mapcat (partial tree-seq :children :children) (:items %))) (vals (:units g))))
              :expansion-errors (layout/expansion-errors expansion)}
                           (formats/report (:formats d) {} g))
               (seq unread) (assoc :libraries-unread unread))}))

;; ---------------------------------------------------------------------------
;; From a project to a directory

(defn unlisted
  "The hidden files of the change `shown`, as `view` takes it, that directory
  value `d` does not hold and may well have: those of a directory that is no view
  are not listed, for nothing said they are the project's."
  [{:keys [view files bare?]} {g :graph}]
  (let [hidden? (fn [path] (some #(str/starts-with? % ".") (str/split path #"/")))]
    (if (or view bare?)
      #{}
      (into #{} (comp (filter hidden?) (remove files)) (concat (map :path (vals (:files g))) (keys (:assets g)) (kinds/file-paths g))))))

(defn- file-effect
  "The effect making the file at `path`, `here` now, be `file`."
  [path here file]
  (let [text? (:text (or file here))
        [k at was] (if text? [:files :file/path :file/was] [:assets :asset/path :asset/was])
        v (cond (nil? file) nil
                text? {:file/text (:text file)}
                :else {:asset/content (:content file) :asset/executable? (:executable? file)})]
    (if here
      [k {at path was (layout/file-hash here)} v]
      [k nil (assoc v at path)])))

(defn- check-synced [known {:keys [directory view base] :as d}]
  (let [r (compared known d (:change view) base {})]
    (when (edited? r)
      (refuse :conflict (str directory " holds edits not in change " (:change view) " (" (edit-summary r) "): bring them to the project first")))))

(defn view
  "The effects on directory `d` that make it show a change, told as {:project
  :server :change :commit :branch :entities :graph}: of which project, elsewhere
  when at a server, and its code both as entities and as a graph."
  [known {:keys [directory view base files bare?] :as d} {:keys [project server change commit branch entities] g :graph}
   {:keys [edits-taken? options] :as opts}]
  (let [as-files (partial formats/as-shown (:formats d))
        _ (when (and view (not= project (:project view)))
            (refuse :conflict (str directory " is a view of project " (:project view) ", not of " project)))
        branch (or branch (when edits-taken? (:branch view)))
        linked? (if view (:linked? view) (or (:linked? opts) (not bare?)))
        writes (cond
                 view (do (when-not edits-taken? (check-synced known d))
                          (layout/view-writes files (as-files (unshape/graph base)) (as-files g)
                                              ;; by itself, not as edits of the base: a rename there is in files yet to follow it
                                              {:keep-layout? linked? :says #(:graph (layout/read-in known % {}))}))
                 bare? (layout/view-writes {} {} (as-files g) (if options {:options options} {}))
                 ;; the project lives here already
                 :else (let [r (compared known d change entities {})]
                         (when (edited? r)
                           (refuse :conflict (str "The files of " directory " do not say what change " change " says ("
                                                  (edit-summary r) ")")))
                         {}))
        shown (cond-> {:view/project project :view/change change :view/commit commit}
                branch (assoc :view/branch branch)
                linked? (assoc :view/linked? true)
                server (assoc :view/server server))
        same? (= shown (when view (into {} (for [[k v] view :when v] [(keyword "view" (name k)) v]))))]
    {:tx-data (cond-> (vec (for [[path file] (sort-by key writes)] (file-effect path (files path) file)))
                (not same?) (conj [:view (when view {:view/commit (:commit view)}) (assoc shown :view/entities entities)]))}))

;; ---------------------------------------------------------------------------
;; Doing effects

(def ^:private shapes
  "What the effects on each collection hold: {collection {:query :create :update}}."
  (letfn [(closed [& es] (m/schema (into [:map {:closed true}] es)))
          (opt [k s] [k {:optional true} s])]
    (let [shown [[:view/project :string] [:view/change :string] [:view/commit :string] (opt :view/branch :string)
                 (opt :view/linked? :boolean) (opt :view/server :string) [:view/entities [:map-of :keyword [:vector :map]]]]]
      {:files {:query (closed [:file/path :string] (opt :file/was :string))
               :create (closed [:file/path :string] [:file/text :string])
               :update (closed [:file/text :string])}
       :assets {:query (closed [:asset/path :string] (opt :asset/was :string))
                :create (closed [:asset/path :string] [:asset/content bytes?] (opt :asset/executable? :boolean))
                :update (closed (opt :asset/content bytes?) (opt :asset/executable? :boolean))}
       :view {:query (closed (opt :view/commit :string))
              :create (apply closed shown)
              :update (apply closed shown)}})))

(defn- check-shape [effect]
  (let [[k q v] (when (and (vector? effect) (= 3 (count effect))) effect)
        {:keys [query create update]} (or (shapes k)
                                          (refuse :invalid-mutation "An effect on a directory is [collection query value], on :files, :assets or :view"))
        check (fn [s x] (when-let [e (m/explain s x)] (refuse :invalid-mutation (pr-str (me/humanize e)))))]
    (when (and (nil? q) (nil? v)) (refuse :invalid-mutation "An effect has a query or a value"))
    (when q (check query q))
    (when v (check (if q update create) v))))

(defn- done
  "Directory value `d` after `effect`."
  [{:keys [files view] :as d} [k q v :as effect]]
  (check-shape effect)
  (if (= :view k)
    (do (when (and (contains? q :view/commit) (not= (:view/commit q) (:commit view)))
          (refuse :conflict (str "The directory does not show commit " (:view/commit q) " any more")))
        (assoc d
               :view (when v (into {} (for [[k x] (dissoc v :view/entities)] [(keyword (name k)) x])))
               :base (:view/entities v)))
    (let [[at was] (if (= :files k) [:file/path :file/was] [:asset/path :asset/was])
          path (get (or q v) at)
          here (files path)
          wanted (cond (nil? v) nil
                       (= :files k) {:text (:file/text v)}
                       :else {:content (:asset/content v (:content here))
                              :executable? (boolean (:asset/executable? v (:executable? here)))})]
      (when (layout/outside? path) (refuse :invalid-mutation (str "Not a path in a project: " (pr-str path))))
      (when (not= (= :files k) (layout/graph-file? path))
        (refuse :invalid-mutation (str path " is one of " (if (= :files k) ":assets" ":files"))))
      (cond
        ;; it is as wanted already
        (and here wanted (= (layout/file-hash here) (layout/file-hash wanted))) d
        (and (nil? q) here) (refuse :conflict (str path " is there already"))
        (and q (nil? here)) (refuse :conflict (str path " is not there"))
        (and (contains? q was) (not= (get q was) (layout/file-hash here))) (refuse :conflict (str path " was edited meanwhile"))
        wanted (assoc-in d [:files path] wanted)
        :else (update d :files dissoc path)))))

(defn applied
  "Directory value `d` with `effects` done: {:db-before :db-after :written}, the
  paths of the files that are others then. Throws when one is refused, saying
  which."
  [d effects]
  (let [effects (if (map? effects) (:tx-data effects) effects)]
    (when-not (sequential? effects) (refuse :invalid-mutation "Effects are a vector of [collection query value]"))
    (let [after (reduce-kv (fn [d i effect]
                             (try (done d effect)
                                  (catch clojure.lang.ExceptionInfo e
                                    (throw (ex-info (ex-message e) (assoc (ex-data e) :effect effect :index i) e)))))
                           d (vec effects))
          after (assoc after :bare? (and (empty? (:files after)) (nil? (:view after)) (:bare? d)))]
      {:db-before d
       :db-after after
       :written (vec (sort (for [path (distinct (mapcat (comp keys :files) [d after]))
                                 :when (not (identical? (get-in d [:files path]) (get-in after [:files path])))]
                             path)))})))

(defn unread
  "Of the paths written in `r`, what `applied` answers, those `d` did not have a
  file at: one may be there that is not the project's."
  [{:keys [db-before db-after written]}]
  (filterv #(and (get-in db-after [:files %]) (not (get-in db-before [:files %]))) written))

(defn check-unread
  "Throws when `there`, {path file} of what is at the `unread` paths of `r`, holds
  something else than what is to be written. A directory is {:directory? true}."
  [{:keys [db-after]} there]
  (doseq [[path file] there]
    (when (or (:directory? file) (not= (layout/file-hash file) (layout/file-hash (get-in db-after [:files path]))))
      (refuse :conflict (str path " is there already, and is not one of the project's files")))))

(defn steps
  "What `r`, that `applied` answers, takes on the disk, in order: [:file path
  file] (nil for none), and last what the directory shows: [:base entities],
  [:state view], [:linked], or [:no-view]."
  [{:keys [db-before db-after written]}]
  (let [was (:view db-before), {:keys [view base files]} db-after]
    (-> (mapv (fn [path] [:file path (files path)]) written)
        (into (cond (identical? was view) nil
                    (nil? view) [[:no-view]]
                    :else (cond-> [[:base base] [:state view]]
                            (and (:linked? view) (not (:linked? was))) (conj [:linked])))))))
