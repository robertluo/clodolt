(ns robertluo.clodolt.working-copy
  "A directory view of a change, as a client of the API: files to edit with
  any editor, written back into the change as one operation.

  `pull` is how the API is reached: a function from a pattern to its
  bindings, or {:errors [...]}: `api/local` in this process, or
  lasagna-remote's `client/connect` over HTTP. Text becomes a graph here,
  never on the server: the view is read, its ids matched with those of the
  entities it was taken from (renames inferred), macros expanded on this
  project's own classpath when it uses them, and only entities go over the
  wire. The server merges the view into the change when the change moved
  since (conflicts recorded in it), as `views/sync-view!` says.

  A view keeps, under .clodolt/: what it is a view of (`working-copy.edn`:
  project, change, commit, branch) and the entities it was taken from
  (`base.transit`).

  A view is exported (`checkout!`) or linked (`link!`): a directory the
  project already lives in, a Git clone say, made a view of a change whose
  files it holds. A linked view keeps its own layout: what is written into
  it is only what a change makes differ (`update!`, and `sync!`'s refresh)."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.api.views :as views]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.view :as view]
            [sg.flybot.pullable.remote.format :as format]))

(def ^:private state-path ".clodolt/working-copy.edn")
(def ^:private base-path ".clodolt/base.transit")

(def ^:private colls [:namespaces :vars :definitions :methods :extensions :files :assets :conflicts])

(def ^:private transit (format/transit-json {:strict? false}))

;; ---------------------------------------------------------------------------
;; The API

(defn remote
  "A pull function over HTTP: lasagna-remote's protocol to the API at `url`
  (e.g. http://127.0.0.1:8080/api), each request carrying `headers` (the
  credentials the server's authentication takes). Errors are answered as
  data, {:errors [...]}, as `api/local` answers them."
  ([url] (remote url {}))
  ([url {:keys [headers]}]
   (let [client (java.net.http.HttpClient/newHttpClient)
         media (format/media-type transit)]
     (fn [pattern]
       (let [req (-> (java.net.http.HttpRequest/newBuilder (java.net.URI/create url))
                     (.header "Content-Type" media)
                     (.header "Accept" media)
                     (as-> b (reduce-kv (fn [b k v] (.header ^java.net.http.HttpRequest$Builder b (str k) (str v))) b headers))
                     (.POST (java.net.http.HttpRequest$BodyPublishers/ofString (format/encode transit {:pattern pattern})))
                     (.build))
             res (.send client req (java.net.http.HttpResponse$BodyHandlers/ofString))]
         (try (format/decode transit (.body res))
              (catch Exception _
                {:errors [{:code :http :reason (str "HTTP " (.statusCode res) " from " url)}]})))))))

(defn ask
  "The bindings of `pattern`; an ex-info for its first error."
  [pull pattern]
  (let [r (pull pattern)]
    (when-let [[e] (:errors r)]
      (throw (ex-info (str (:reason e)) {:type (:code e) :errors (:errors r)})))
    r))

(defn in-project
  "`tree` as a pattern inside `project`."
  [project tree]
  {:projects {(keyword project) tree}})

(defn resolve-rev
  "The change `rev` names in `project`: a branch, or a change id or a prefix
  of one. Answers {:change entity :branch name-or-nil}."
  [pull project rev]
  (let [by (fn [q] (try ('c (ask pull (in-project project {:changes {q '?c}}))) (catch clojure.lang.ExceptionInfo _ nil)))]
    (if-let [c (by {:branch/name rev})]
      {:change c :branch rev}
      (if-let [c (by {:change/id rev})]
        {:change c}
        (throw (ex-info (str "No revision " rev) {:rev rev}))))))

(defn- read-change
  "Change `change` of `project` as now: {:change entity :entities {coll [e]}}."
  [pull project change]
  (let [q {:change/id change}
        r (ask pull (in-project project (into {:changes {q '?change}}
                                              (for [k colls] [k {q (symbol (str "?" (name k)))}]))))]
    {:change (r 'change)
     :entities (into {} (for [k colls] [k (mapv #(apply dissoc % views/derived) (r (symbol (name k))))]))}))

;; ---------------------------------------------------------------------------
;; The view's own files

(defn- write-state! [dir st]
  (let [f (io/file dir state-path)]
    (io/make-parents f)
    (spit f (pr-str st))))

(defn read-state
  "What the view in `dir` is a view of: {:project :change :commit :branch
  :server}."
  [dir]
  (let [f (io/file dir state-path)]
    (when-not (.isFile f)
      (throw (ex-info (str "Not a view: no " state-path " (export it again)") {:dir (str dir)})))
    (edn/read-string (slurp f))))

(defn- write-base! [dir es]
  (let [f (io/file dir base-path)]
    (io/make-parents f)
    (spit f (format/encode transit (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs)))))))

(defn- read-base [dir] (format/decode transit (slurp (io/file dir base-path))))

(defn- exclude-from-git!
  "Keeps .clodolt/ out of the Git repository `dir` is the root of, if any."
  [dir]
  (let [f (io/file dir ".git" "info" "exclude")]
    (when (.isDirectory (io/file dir ".git"))
      (let [text (if (.isFile f) (slurp f) "")]
        (when-not (some #{".clodolt/"} (str/split-lines text))
          (io/make-parents f)
          (spit f (str text (when (and (seq text) (not (str/ends-with? text "\n"))) "\n") ".clodolt/\n")))))))

(defn- edits
  "What the files of view `dir` say that the entities `base` (its change's,
  as it was taken) do not, for change `change`: {:entities :removed}, both
  empty when nothing was edited."
  [dir change base]
  (let [{:keys [graph]} (project/rebuild dir (unshape/graph base) {})]
    (views/delta base (shape/entities change graph))))

(defn- edited? [{:keys [entities removed]}]
  (boolean (or (some seq (vals entities)) (some seq (vals removed)))))

(defn- edit-summary [{:keys [entities removed]}]
  (str/join ", " (concat (for [[k es] entities :when (seq es)] (str (count es) " " (name k) " written"))
                         (for [[k ids] removed :when (seq ids)] (str (count ids) " " (name k) " removed")))))

;; ---------------------------------------------------------------------------
;; Checking out and syncing

(defn checkout!
  "Writes change `change` of `project` (full id) to directory `dir`, which
  must be empty or not exist yet, laid out with zprint `options`. The view
  belongs to the change: `sync!` writes it back. `branch` names the branch
  it was taken from, which follows when an immutable change gets a new one
  on top. `server`, the API's URL, is noted for who syncs it. Answers the
  paths written."
  [pull {:keys [project change branch dir options server]}]
  (let [d (io/file dir)]
    (when (and (.exists d) (or (not (.isDirectory d)) (seq (.list d))))
      (throw (ex-info "Export needs an empty or new directory" {:dir (str dir)})))
    (let [{c :change es :entities} (read-change pull project change)]
      (when-not c (throw (ex-info (str "No change " change) {:change change})))
      (write-state! d (cond-> {:project project :change (:change/id c) :commit (:change/commit c)}
                        branch (assoc :branch branch)
                        server (assoc :server server)))
      (write-base! d es)
      (project/write-view! d (unshape/graph es) (or options view/default-options)))))

(defn link!
  "Makes directory `dir`, where the project lives already (the directory it
  was imported from, a Git clone say), a view of change `change` of
  `project` (full id): refused unless its files say what the change says.
  Nothing in it is rewritten; `.clodolt/` is kept out of its Git repository.
  `branch` and `server` as for `checkout!`."
  [pull {:keys [project change branch dir server]}]
  (let [{c :change es :entities} (read-change pull project change)]
    (when-not c (throw (ex-info (str "No change " change) {:change change})))
    (let [base (update-vals es (fn [xs] (mapv #(dissoc % :change/id) xs)))
          d (edits dir change base)]
      (when (edited? d)
        (throw (ex-info (str "The files of " dir " do not say what change " change " says (" (edit-summary d) ")")
                        {:dir (str dir)})))
      (write-state! dir (cond-> {:project project :change (:change/id c) :commit (:change/commit c) :linked? true}
                          branch (assoc :branch branch)
                          server (assoc :server server)))
      (write-base! dir es)
      (exclude-from-git! dir)
      {:change (:change/id c) :commit (:change/commit c)})))

(defn update!
  "Brings linked view `dir` to change `change` (full id) of its project:
  writes what that change makes differ from what the view showed, and
  nothing else. Refused, writing nothing, when the view holds edits not
  written back (`sync!` them first). Answers {:change :commit :written},
  the paths written or removed."
  [pull dir change]
  (let [{:keys [project linked?] :as st} (read-state dir)
        base (read-base dir)]
    (when-not linked? (throw (ex-info (str dir " is an exported view: export the change to a new directory") {})))
    (let [d (edits dir (:change st) base)]
      (when (edited? d)
        (throw (ex-info (str dir " holds edits not in change " (:change st) " (" (edit-summary d) "): sync them first")
                        {:dir (str dir)}))))
    (let [{c :change es :entities} (read-change pull project change)]
      (when-not c (throw (ex-info (str "No change " change) {:change change})))
      (let [written (project/refresh-linked-view! dir (unshape/graph base) (unshape/graph es))]
        (write-state! dir (-> st (assoc :change (:change/id c) :commit (:change/commit c)) (dissoc :branch)))
        (write-base! dir es)
        {:change (:change/id c) :commit (:change/commit c) :written written}))))

(defn sync!
  "Writes the edits of the view in `dir` into its change, as one operation,
  and brings the view up to the change as it is then. `expand?` expands
  unknown macros (the view's own classpath; also done when the view's code
  was expanded). Refuses, writing nothing, when an edit deletes a var still
  used. Answers the report of matching the view with what it was taken
  from (:units :renamed :namespaces-renamed :conflicts ...), with :change
  and :commit (nil when nothing changed), :merged {:conflicts} when the
  change had moved since the view was taken (the conflicts the merge
  made), :rewritten (the paths rewritten in the view) and
  :expansion-errors."
  ([pull dir] (sync! pull dir {}))
  ([pull dir {:keys [expand?]}]
   (let [{:keys [project change commit branch] :as st} (read-state dir)
         base (read-base dir)
         old (unshape/graph base)
         {:keys [graph report expansion-errors]} (project/rebuild dir old {:expand? expand?})
         {:keys [entities removed]} (views/delta base (shape/entities change graph))]
     (if (and (empty? entities) (empty? removed))
       (assoc report :change change :commit nil :rewritten [] :expansion-errors expansion-errors)
       (let [moved? (not= commit (:change/commit ('c (ask pull (in-project project {:changes {{:change/id change} '?c}})))))
             op ('operations (ask pull (in-project project
                                                   {:operations {nil (cond-> {:op/kind :sync :op/change change :op/base commit
                                                                              :op/entities (update-vals entities (fn [es] (mapv #(assoc % :change/id change) es)))
                                                                              :op/removed removed}
                                                                       branch (assoc :op/branch branch))}})))
             {c :change es :entities} (read-change pull project (:op/change op))
             rewritten ((if (:linked? st) project/refresh-linked-view! project/refresh-view!) dir old (unshape/graph es))
             known (set (map :conflict/id (:conflicts base)))]
         (write-state! dir (assoc st :change (:change/id c) :commit (:change/commit c)))
         (write-base! dir es)
         (cond-> (assoc report
                        :change (:change/id c)
                        :commit (:change/commit c)
                        :rewritten rewritten
                        :expansion-errors expansion-errors)
           moved? (assoc :merged {:conflicts (vec (remove #(known (:conflict/id %)) (:conflicts es)))})))))))
