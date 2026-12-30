(ns robertluo.clodolt.directory
  "Directories, as something to connect to like a project: `value` is what one
  holds at a moment, `transact` does effects to it. Between it and a project
  go effects, worked out from the values of both: `edits` are those on the
  project, bringing it what the directory says; `view` those on the directory,
  making it show a change. What they are is `robertluo.clodolt.checkout`'s; here
  is what reads and writes."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.checkout :as checkout]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.mentions :as mentions]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.remote :as remote]
            [robertluo.clodolt.working-copy :as wc])
  (:import (java.io File)))

(defn- refuse [type message] (throw (ex-info message {:type type})))

(defn value
  "What directory `:directory` holds now, some of its files being in
  `:formats`, by name (`robertluo.clodolt.formats`), and `:folder` telling
  which are the project's (`robertluo.clodolt/connect`): these and {:files
  {path {:text} or {:content :executable?}} :view :base :bare?}. `:view` is
  what it is a view of, `:base` the entities that showed, both nil when it is
  none; `:bare?` whether there is nothing in it, or no directory yet."
  [{:keys [directory formats folder]}]
  (let [d (.getCanonicalFile (io/file directory))
        _ (when (and (.exists d) (not (.isDirectory d))) (refuse :invalid-mutation (str "Not a directory: " d)))
        view (when (.isFile (io/file d wc/state-path)) (wc/read-state d))
        base (when view (wc/read-base d))]
    {:directory (str d)
     :formats formats
     :folder folder
     :view view
     :base base
     :bare? (empty? (.list d))
     :files (if (.exists d)
              (project/read-files d (project/project-files d (set (concat (map :file/path (:files base)) (map :asset/path (:assets base))
                                                                 (kinds/paths-told base)))
                                                     (:files folder)))
              {})}))

(def ^:private last-read (atom nil))   ; [files graph]

(defn- graph-of
  "What the files of directory `d` say, as a project of its own. The last is
  kept: more than one thing is asked of it."
  [{:keys [directory formats files]}]
  (let [[of g] @last-read]
    (if (identical? of files)
      g
      (let [g (formats/as-entities formats {} (:graph (layout/read-in (project/known directory) files {})))]
        (reset! last-read [files g])
        g))))

(defn violations
  "All that directory `d` holds that the decisions in it are against, as
  `history/violations` has it."
  [d]
  ;; reading code takes a while: not for nothing
  (if (get-in d [:files decisions/path])
    (history/graph-violations (graph-of d))
    []))

(defn dead-names
  "`mentions/dead-names` of what directory `d` holds."
  [d]
  (if (some (fn [[path {:keys [text]}]] (when text (kinds/file-of {} path text))) (:files d))
    (mentions/dead-names (graph-of d))
    []))

(defn edits
  "The effects on project `db` that bring it what directory `d` says: the edits
  of a view into its change; of a directory that is none, all of it, onto a
  branch that holds no code."
  [{:keys [directory view] :as d} db opts]
  (let [known (project/known directory)]
    (cond
      view (checkout/synced known d opts)
      (remote/remote? db) (refuse :invalid-mutation (str directory " is no view of a change: make it one (view), or read it into a project here"))
      :else (checkout/imported known d
                               {:name (:name db) :heads (ops/heads (:conn db)) :graph-at #(history/graph-at db %)
                                :admin? (when-let [admin? (:server-admin? db)] (admin?))}
                               opts))))

(defn- entities-of [db change]
  (into {} (for [k wc/colls] [k (mapv #(dissoc % :change/id) (api/code-entities db change k))])))

(defn- shown-at
  "What a directory showing `rev` of `db`, a project here or elsewhere, is to
  hold, as `checkout/view` takes it."
  [db rev]
  (if (remote/remote? db)
    (let [[r branch] (remote/change db rev (fn [q] (into {} (for [k wc/colls] [k {q (symbol (str "?" (name k)))}]))))
          {:change/keys [id commit]} (r 'change)
          entities (into {} (for [k wc/colls]
                              [k (mapv #(apply dissoc % :change/id views/derived) (r (symbol (name k))))]))]
      {:project (:project (:remote db)) :server (:url (:remote db)) :change id :commit commit :branch branch :entities entities :graph (unshape/graph entities)})
    (let [dag (history/commits (:conn db))
          commit (history/resolve-rev db dag rev)
          change (:change (dag commit))]
      {:project (:name db) :change change :commit commit
       :branch (when (and (contains? (ops/heads (:conn db)) rev) (not (changes/hidden? rev))) rev)
       :entities (entities-of db change)
       :graph (history/graph-at db commit)})))

(defn view
  "The effects on directory `d` that make it show the change at `rev` in `db`."
  [{:keys [directory folder] :as d} db rev opts]
  (let [shown (shown-at db rev)
        hidden (checkout/unlisted d shown)
        ;; where git tells what is the project's, it told these are not
        found (when (seq hidden) (filter hidden (project/project-files directory hidden (:files folder))))]
    (checkout/view (project/known directory) (update d :files merge (project/read-files directory found)) shown opts)))

(defn with [d effects] (checkout/applied d effects))

(defonce ^:private locks (atom {}))   ; directory -> what its transactions lock

(defn- lock-of [dir]
  (let [path (.getCanonicalPath (io/file dir))]
    (get (swap! locks update path #(or % (Object.))) path)))

(defn- do! [^File d {:keys [linked]} [step a b]]
  (case step
    :file (project/write-file! d a b)
    :base (wc/write-base! d a)
    :state (wc/write-state! d a)
    :linked (when linked (linked (str d)))
    :no-view (.delete (io/file d wc/state-path))))

(defn transact
  "Does `effects` to the directory at `conn`, as `value` takes it: all are
  checked against what it holds first; then its files are written, one after
  the other, and last what it shows. Should that be cut short, the files
  written are edits of the view."
  [conn effects]
  (let [lock (lock-of (:directory conn))]
   (locking lock
    (let [before (value conn)
          d (io/file (:directory before))
          r (checkout/applied before effects)]
      (checkout/check-unread r (project/read-files d (checkout/unread r)))
      (run! (partial do! d (:folder conn)) (checkout/steps r))
      r))))
