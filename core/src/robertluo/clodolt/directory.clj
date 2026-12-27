(ns robertluo.clodolt.directory
  "Directories, as something to connect to like a project: `value` is what one
  holds at a moment, `transact` does effects to it. Between it and a project
  go effects, worked out from the values of both: `edits` are those on the
  project, bringing it what the directory says; `view` those on the directory,
  making it show a change. See docs/data-model.md, Directories.

  An effect on a directory is [collection query value], as on a project:

    [:files  nil                         {:file/path p :file/text s}]
    [:files  {:file/path p :file/was h}  {:file/text s}]
    [:assets {:asset/path p :asset/was h} {:asset/content bytes :asset/executable? b}]
    [:view   {:view/commit c}            {:view/project :view/change :view/commit :view/entities …}]

  value nil removes a file. `:file/was` and `:asset/was` say what the file held
  (`file-hash`) when the effect was worked out. The view is what the directory
  shows: kept under .clodolt/."
  (:require [clojure.java.io :as io]
            [malli.core :as m]
            [malli.error :as me]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.folder :as folder]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.remote :as remote]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as wc])
  (:import (java.io File)
           (java.nio.file Files)
           (java.security MessageDigest)
           (java.util HexFormat)))

(defn- refuse
  ([type message] (refuse type message {}))
  ([type message data] (throw (ex-info message (assoc data :type type)))))

;; ---------------------------------------------------------------------------
;; Values

(defn value
  "What directory `dir` holds now: {:directory :files {path {:text} or
  {:content :executable?}} :view :base :bare?}. `:view` is what it is a view
  of, `:base` the entities that showed, both nil when it is none; `:bare?`
  whether there is nothing in it, or no directory yet."
  [dir]
  (let [d (.getCanonicalFile (io/file dir))
        _ (when (and (.exists d) (not (.isDirectory d))) (refuse :invalid-mutation (str "Not a directory: " d)))
        view (when (.isFile (io/file d wc/state-path)) (wc/read-state d))
        base (when view (wc/read-base d))]
    {:directory (str d)
     :view view
     :base base
     :bare? (empty? (.list d))
     :files (if (.exists d)
              (project/as-disk (project/read-view d (concat (map :file/path (:files base)) (map :asset/path (:assets base)))))
              {})}))

(defn file-hash
  "What file `{:text}` or `{:content :executable?}` holds, as a hash."
  [{:keys [^String text ^bytes content executable?]}]
  (.formatHex (HexFormat/of)
              (.digest (doto (MessageDigest/getInstance "SHA-256") (.update (byte (if executable? 1 0))))
                       (if text (.getBytes text "UTF-8") content))))

(defn- sources-and-assets [files]
  {:sources (vec (for [[path {:keys [text]}] (sort-by key files) :when text] {:path path :text text}))
   :assets (into (sorted-map) (for [[path {:keys [content] :as f}] files :when content] [path (assoc f :path path)]))})

(defn- entities-of [db change]
  (into {} (for [k wc/colls] [k (mapv #(dissoc % :change/id) (api/code-entities db change k))])))

(defn- compared
  "What the files of directory value `d` say that entities `base` do not:
  `project/rebuild-from`'s answer, with `views/delta`'s."
  [d change base opts]
  (let [{:keys [graph] :as r} (project/rebuild-from (:directory d) (sources-and-assets (:files d)) (unshape/graph base) opts)]
    (merge r (views/delta base (shape/entities change graph)))))

;; ---------------------------------------------------------------------------
;; From a directory to a project

(defn- synced
  "The effects writing the edits of view `d` into its change."
  [{:keys [view base] :as d} opts]
  (let [{:keys [change commit branch]} view
        {:keys [report expansion-errors entities removed] :as r} (compared d change base opts)]
    {:tx-data (if (wc/edited? r)
                [[:operations nil
                  (cond-> {:op/kind :sync :op/change change :op/base commit
                           :op/entities (update-vals entities (fn [es] (mapv #(assoc % :change/id change) es)))
                           :op/removed removed}
                    branch (assoc :op/branch branch))]]
                [])
     :report (assoc report :expansion-errors expansion-errors)}))

(defn- read-in
  "What directory `d` holds, read as a project of its own: {:graph :sources
  :assets :expansion}."
  [{:keys [directory files]} {:keys [expand?]}]
  (let [{:keys [sources assets]} (sources-and-assets files)
        [code decided] (decisions/taken sources)
        cp (project/classpath directory)
        ex (when expand? (project/expansion directory cp code))
        g (assoc (graph/build code {:externals (project/externals directory cp) :expansion ex}) :assets assets)]
    {:graph (decisions/with-decisions g (decisions/read-back decided {} g)) :sources sources :assets assets :expansion ex}))

(defn violations
  "All that directory `d` holds that the decisions in it are against, as
  `history/violations` has it."
  [d]
  ;; reading code takes a while: not for nothing
  (if (get-in d [:files decisions/path])
    (history/graph-violations (:graph (read-in d {})))
    []))

(defn- imported
  "The effects reading project directory `d` onto `branch` of `db`, which holds
  no code yet, as one change."
  [{:keys [directory] :as d} db {:keys [branch] :or {branch "main"} :as opts}]
  (let [_ (when (remote/remote? db)
            (refuse :invalid-mutation (str directory " is no view of a change: make it one (view), or read it into a project here")))
        tip (or (get (ops/heads (:conn db)) branch) (refuse :not-found (str "No branch " branch)))
        _ (when (seq (:files (history/graph-at db tip)))
            (refuse :invalid-mutation "The branch already holds a graph; import needs an empty one"))
        {g :graph ex :expansion :keys [sources assets]} (read-in d opts)
        title (str "Import " (.getName (io/file directory)))
        entities (into {} (for [[k es] (shape/entities :import g) :when (seq es)] [k (vec es)]))]
    {:tx-data (cond-> [[:changes nil {:change/id :import :change/parents [branch] :change/description title}]
                       [:operations nil {:op/kind :sync :op/change :import :op/entities entities}]
                       [:branches {:branch/name branch :branch/commit tip} {:branch/change :import}]]
                ;; where its tests run beside
                (when-let [admin? (:server-admin? db)] (admin?)) (conj [:project {:project/name (:name db)} {:project/directory directory}]))
     :tx-meta {:description title}
     :report {:files (count sources)
              :assets (count assets)
              :units (count (:units g))
              :nodes (reduce + (map #(count (mapcat (partial tree-seq :children :children) (:items %))) (vals (:units g))))
              :expansion-errors (vec (for [[path {:keys [errors]}] ex, e errors] (str path ": " e)))}}))

(defn edits
  "The effects on project `db` that bring it what directory `d` says: the edits
  of a view into its change; of a directory that is none, all of it, onto a
  branch that holds no code."
  [d db opts]
  (if (:view d) (synced d opts) (imported d db opts)))

;; ---------------------------------------------------------------------------
;; From a project to a directory

(defn- file-effect
  "The effect making the file at `path`, `here` now, be `file`."
  [path here file]
  (let [text? (:text (or file here))
        [k at was] (if text? [:files :file/path :file/was] [:assets :asset/path :asset/was])
        v (cond (nil? file) nil
                text? {:file/text (:text file)}
                :else {:asset/content (:content file) :asset/executable? (:executable? file)})]
    (if here
      [k {at path was (file-hash here)} v]
      [k nil (assoc v at path)])))

(defn- unsynced! [{:keys [directory view base] :as d}]
  (let [r (compared d (:change view) base {})]
    (when (wc/edited? r)
      (refuse :conflict (str directory " holds edits not in change " (:change view) " (" (wc/edit-summary r) "): bring them to the project first")))))

(defn- shown-at
  "What a directory showing `rev` of `db`, a project here or elsewhere, is to
  hold: {:change :commit :branch :entities :graph}."
  [db rev]
  (if (remote/remote? db)
    (let [[r branch] (remote/change db rev (fn [q] (into {} (for [k wc/colls] [k {q (symbol (str "?" (name k)))}]))))
          {:change/keys [id commit]} (r 'change)
          entities (into {} (for [k wc/colls]
                              [k (mapv #(apply dissoc % :change/id views/derived) (r (symbol (name k))))]))]
      {:change id :commit commit :branch branch :entities entities :graph (unshape/graph entities)})
    (let [dag (history/commits (:conn db))
          commit (history/resolve-rev db dag rev)
          change (:change (dag commit))]
      {:change change :commit commit
       :branch (when (and (contains? (ops/heads (:conn db)) rev) (not (changes/hidden? rev))) rev)
       :entities (entities-of db change)
       :graph (history/graph-at db commit)})))

(defn view
  "The effects on directory `d` that make it show the change at `rev` in `db`."
  [{:keys [directory view base files bare?] :as d} db rev {:keys [edits-taken? options] :as opts}]
  (let [project (if (remote/remote? db) (:project (:remote db)) (:name db))
        _ (when (and view (not= project (:project view)))
            (refuse :conflict (str directory " is a view of project " (:project view) ", not of " project)))
        {:keys [change commit branch entities] g :graph} (shown-at db rev)
        branch (or branch (when edits-taken? (:branch view)))
        server (:url (:remote db))
        linked? (if view (:linked? view) (or (:linked? opts) (not bare?)))
        writes (cond
                 view (do (when-not edits-taken? (unsynced! d))
                          (project/view-writes files (unshape/graph base) g {:keep-layout? linked?}))
                 bare? (project/view-writes {} {} g (if options {:options options} {}))
                 ;; the project lives here already
                 :else (let [r (compared d change entities {})]
                         (when (wc/edited? r)
                           (refuse :conflict (str "The files of " directory " do not say what change " change " says ("
                                                  (wc/edit-summary r) ")")))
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

(defn- check-shape! [effect]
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
  (check-shape! effect)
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
      (when (store/outside? path) (refuse :invalid-mutation (str "Not a path in a project: " (pr-str path))))
      (when (not= (= :files k) (project/graph-file? path))
        (refuse :invalid-mutation (str path " is one of " (if (= :files k) ":assets" ":files"))))
      (cond
        ;; it is as wanted already
        (and here wanted (= (file-hash here) (file-hash wanted))) d
        (and (nil? q) here) (refuse :conflict (str path " is there already"))
        (and q (nil? here)) (refuse :conflict (str path " is not there"))
        (and (contains? q was) (not= (get q was) (file-hash here))) (refuse :conflict (str path " was edited meanwhile"))
        wanted (assoc-in d [:files path] wanted)
        :else (update d :files dissoc path)))))

(defn- applied [d effects]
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

(defn with [d effects] (applied d effects))

(defn- unseen!
  "Throws when a file to be written is there though `before` does not have it (one
  that is not the project's), and does not say the same."
  [{:keys [directory] :as before} after paths]
  (doseq [path paths
          :let [f (io/file directory path) wanted (get-in after [:files path])]
          :when (and wanted (not (get-in before [:files path])) (.exists f))]
    (when-not (and (.isFile f)
                   (= (file-hash wanted)
                      (file-hash (if (:text wanted)
                                   {:text (slurp f)}
                                   {:content (Files/readAllBytes (.toPath f)) :executable? (.canExecute f)}))))
      (refuse :conflict (str path " is there already, and is not one of the project's files")))))

(defonce ^:private locks (atom {}))   ; directory -> what its transactions lock

(defn- lock-of [dir]
  (let [path (.getCanonicalPath (io/file dir))]
    (get (swap! locks update path #(or % (Object.))) path)))

(defn transact
  "Does `effects` to directory `dir`: all are checked against what it holds
  first; then its files are written, one after the other, and last what it
  shows. Should that be cut short, the files written are edits of the view."
  [dir effects]
  (let [lock (lock-of dir)]
    (locking lock
      (let [before (value dir)
            {:keys [db-after written] :as r} (applied before effects)
            ^File d (io/file (:directory before))]
        (unseen! before db-after written)
        (doseq [path written] (project/write-file! d path (get-in db-after [:files path])))
        (when-not (identical? (:view before) (:view db-after))
          (if-let [view (:view db-after)]
            (do (wc/write-base! d (:base db-after))
                (wc/write-state! d view)
                (when (and (:linked? view) (not (:linked? (:view before)))) (folder/linked! (str d))))
            (.delete (io/file d wc/state-path))))
        r))))
