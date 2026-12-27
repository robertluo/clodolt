(ns robertluo.clodolt
  "CloDolt: Clojure code kept as a graph in Datahike, worked on as in jj.

  Every function takes a repository handle (`repo`). A revision (`rev`) is a
  branch, a change id or a commit hash, or a prefix of one. Every function
  that changes something is one operation of the operation log: all or
  nothing, undone by `undo!`. See docs/data-model.md."
  (:require [clojure.java.io :as io]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.remote :as remote]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.view :as view]))

(defn repo
  "A handle on the repository in database `:db` (the configured one by
  default), made when missing. `:immutable` names the protected branches, #{\"main\"} by default:
  the commits they reach cannot be rewritten, and they only move forward."
  ([] (repo {}))
  ([{:keys [db immutable] :or {immutable #{"main"}}}]
   (let [db (or db (db/database-name))]
     {:db db :conn (ops/open db) :immutable (set immutable)})))

(defn- dag [repo] (history/commits (:conn repo)))

;; ---------------------------------------------------------------------------
;; Reading

(defn log
  "The changes some branch reaches, newest first: [{:change :commit :parents
  :description :author :date :branches :immutable?}]."
  [repo]
  (history/log repo))

(defn graph
  "The graph of the change at `rev`."
  [repo rev]
  (history/graph-at repo (history/resolve-rev repo (dag repo) rev)))

(defn database
  "The code of the change at `rev` as a Datahike database value, to be
  queried with Datalog, joined with another's if need be. Its attributes are
  `robertluo.clodolt.store/schema`."
  [repo rev]
  (store/snapshot-db (:conn repo) (history/snapshot-of repo (history/resolve-rev repo (dag repo) rev))))

(defn conflicts
  "The conflicts open in the change at `rev`: [{:id :kind :subject}]."
  [repo rev]
  (let [g (graph repo rev)]
    (vec (for [c (sort-by (comp str :id) (vals (:conflicts g)))]
           {:id (:id c) :kind (:kind c)
            :subject (case (:kind c)
                       :unit (let [u (get-in g [:units (:unit c)])]
                               (str (get-in g [:files (:file u) :path]) " "
                                    (or (get-in g [:vars (:var u) :name]) (name (:kind u)))))
                       (:rename :name-clash) (get-in g [:vars (:var c) :name])
                       :asset (:path c))}))))

;; ---------------------------------------------------------------------------
;; Changes

(defn new!
  "A new change on top of `revs`: one parent, or two for a merge, whose
  conflicts are recorded in it. Answers {:change :commit :conflicts :repairs}."
  ([repo revs] (new! repo revs {}))
  ([repo revs opts] (history/new! repo revs opts)))

(defn amend!
  "Makes `(f graph)` the content of the change at `rev`; its descendants are
  rebased. `f` must answer a consistent graph (see docs/data-model.md, The
  graph): one with an edge to nothing is refused."
  [repo rev f]
  (history/amend! repo rev f))

(defn describe! [repo rev description] (history/describe! repo rev description))
(defn abandon! [repo rev] (history/abandon! repo rev))
(defn squash! [repo rev] (history/squash! repo rev))
(defn rebase! [repo rev dest] (history/rebase! repo rev dest))
(defn set-branch! [repo branch rev] (history/set-branch! repo branch rev))
(defn delete-branch! [repo branch] (history/delete-branch! repo branch))

(defn merge!
  "Merges `from` into branch `into`: a new change with both as parents, and
  `into` pointed at it. Answers new!'s answer."
  [repo into from]
  (ops/op! (:conn repo)
           (fn [_] {:kind :merge :description (str "Merge " from " into " into)})
           #(let [r (history/new! repo [into from] {:description (str "Merge " from " into " into)})]
              (history/set-branch! repo into (:change r))
              r)))

(defn transact
  "Calls `(f repo)` as one operation: what it does is undone together."
  [repo description f]
  (ops/op! (:conn repo) (constantly {:kind :transact :description description}) #(f repo)))

;; ---------------------------------------------------------------------------
;; Operation log

(defn op-log
  "The operations, newest first, at most `limit`."
  ([repo] (op-log repo 20))
  ([repo limit] (ops/log (:conn repo) limit)))

(defn undo! [repo] (ops/undo! (:conn repo)))
(defn restore! [repo op] (ops/restore! (:conn repo) op))

;; ---------------------------------------------------------------------------
;; Other machines (see `robertluo.clodolt.remote`)

(defn clone!
  "A repo in new database `db`, a clone of project `:project` at `:url`, where
  another CloDolt serves its API. `opts` may hold `:headers`, the credentials
  it takes. Answers {:repo :commits :branches}."
  [db opts]
  (let [r (remote/clone-to-database! #(repo {:db %}) db opts)]
    (assoc r :repo (repo {:db db}))))

(defn remotes [repo] (remote/remotes repo))
(defn set-remote! [repo name opts] (remote/set-remote! repo name opts))

(defn fetch!
  "Gets what is new in a remote; `main` moves along when nothing was added
  to it here, and is `main@origin` as the remote has it."
  ([repo] (remote/fetch! repo))
  ([repo opts] (remote/fetch! repo opts)))

(defn push!
  "Sends a remote what `:branches` ([\"main\"]) hold, and moves its branches
  forward to it."
  ([repo] (remote/push! repo))
  ([repo opts] (remote/push! repo opts)))

;; ---------------------------------------------------------------------------
;; Projects and views

(defn import!
  "Reads the project at directory `root` onto `:branch` (main by default),
  which must hold no graph yet, as one change. A directory with no Clojure
  in it, an empty one say, starts a project with nothing in it yet. With `:expand? true`, unknown
  macros are expanded, running the project's code. Records `root` as the
  project's directory (`ops/settings`). Answers {:change :commit :files
  :assets :units :nodes :expansion-errors}."
  ([repo root] (import! repo root {}))
  ([repo root {:keys [branch expand?] :or {branch "main"}}]
   (let [title (str "Import " (.getName (.getCanonicalFile (io/file root))))
         r (ops/op! (:conn repo) (constantly {:kind :import :description title})
                     (fn []
                       (let [tip (get (ops/heads (:conn repo)) branch)
                             _ (when (seq (:files (history/graph-at repo (or tip (throw (ex-info (str "No branch " branch) {}))))))
                                 (throw (ex-info "The branch already holds a graph; import needs an empty one" {})))
                             {srcs :sources :keys [assets]} (project/read-project root)
                             cp (project/classpath root)
                             ex (when expand? (project/expansion root cp srcs))
                             g (assoc (graph/build srcs {:externals (project/externals root cp) :expansion ex}) :assets assets)
                             {:keys [change commit]} (history/commit-on! repo branch g title)]
                         {:change change
                          :commit commit
                          :files (count (:files g))
                          :assets (count assets)
                          :units (count (:units g))
                          :nodes (reduce + (map #(count (mapcat (partial tree-seq :children :children) (:items %)))
                                                (vals (:units g))))
                          :expansion-errors (vec (for [[path {:keys [errors]}] ex, e errors] (str path ": " e)))})))]
     ;; where its tests run beside (robertluo.clodolt.test-run)
     (ops/set-setting! (:conn repo) :directory (.getCanonicalPath (io/file root)))
     r)))

(defn export!
  "Writes the file view of the change at `rev` (a branch, a change id or a
  commit hash, or a prefix of one) to directory `dir`, which must be empty
  or not exist yet: a working copy of the change, through the API in this
  process (see `robertluo.clodolt.working-copy`). `sync!` writes it back.
  Answers the paths written."
  ([repo rev dir] (export! repo rev dir view/default-options))
  ([repo rev dir options]
   (let [d (dag repo)
         c (history/resolve-rev repo d rev)
         branch? (and (contains? (ops/heads (:conn repo)) rev) (not (history/hidden? rev)))]
     (working-copy/checkout! (api/local repo (:author repo))
                             (cond-> {:project (:db repo) :change (:change (d c)) :dir dir :options options}
                               branch? (assoc :branch rev))))))

(defn sync!
  "Writes the edits of the view in `dir` into its change, as one operation:
  the change is amended (its descendants rebased); when immutable, a new
  change on top of it holds them, which the view then belongs to; when the
  change was rewritten since the view was taken, the edits are merged into
  it, conflicts recorded. Conflicts whose markers are gone are resolved;
  what the edits changed without it being edited is rewritten in the view.
  Refuses when an edit deletes a var still used. Answers a report with
  :change and :commit, :commit nil when nothing changed (see
  `working-copy/sync!`)."
  ([repo dir] (sync! repo dir {}))
  ([repo dir opts]
   (working-copy/sync! (api/local repo (:author repo)) dir opts)))
