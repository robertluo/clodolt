(ns robertluo.clodolt.foreign
  "A commit that another version control made, as one of this: what a
  directory says, on the commits that are its parents here, with its own
  message, author and date. Pure but for `known` (`robertluo.clodolt.layout`):
  nothing is written. And the other way: the files that are to say what a
  commit here does, for one of theirs."
  (:require [clojure.string :as str]
            [robertluo.clodolt.api :as api]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.checkout :as checkout]
            [robertluo.clodolt.effects :as effects]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.value :as value]
            [robertluo.clodolt.working-copy :as wc]))

(defn- reaching
  "Value `db` with branches of its own at `commits`, which perhaps none
  reaches."
  [{:keys [conn] :as db} commits]
  (let [s (value/state-of conn)
        at (into {} (map-indexed (fn [i c] [(str "clodolt/change/parent-" i) c])) commits)]
    (assoc db :conn (value/->Value @conn (assoc s :heads (into (changes/heads s) at))))))

(defn- reading
  "`(f)`; what goes wrong in it is the directory's: `:unreadable`."
  [f]
  (try (f)
       (catch Exception e
         (throw (ex-info (or (ex-message e) (str (class e))) (assoc (ex-data e) :type :unreadable) e)))))

(defn- stored
  "Commit `its`, here, as one on `parents` that is told otherwise: {:commit
  :code …}."
  [its {:keys [parents change description author date]}]
  (let [c (merge (select-keys its [:code :snapshot :kinds])
                 {:parents (vec parents) :change change :description (str/trimr (str description))
                  :author (:user/name author) :email (:user/email author) :date date})]
    (assoc c :commit (changes/commit-id c))))

(defn- check-parents [db parents]
  (when-not (every? #(ops/commit (:conn db) %) parents)
    (throw (ex-info "The parents of a commit are to be here" {:type :not-found :parents parents}))))

(defn alike
  "A commit told as `commit` takes it, which says what commit `like` of `db`
  does: {:tx-data :commit :differing}. Nothing is read, and all keeps its id."
  [db like {:keys [parents] :as told}]
  (check-parents db (cons like parents))
  (let [c (stored (ops/commit (:conn db) like) told)]
    {:tx-data [[:commits nil (history/packed db c)]] :commit (:commit c) :differing []}))

(defn- graph-shown "Commit `c` of `db` as its files have it." [db formats c]
  (formats/as-shown formats (history/graph-at db c)))

(defn laid-out
  "What is to be written into directory `d`, which says what the first parent
  of commit `c` of `db` does, for it to say what `c` does: {:write {path
  file}}, nil for one that goes. What it says already stays as it is laid out
  there. A file that one of `others`, {path file} of `c`'s other parents, has
  as `c` says it is theirs."
  [known db {:keys [files formats]} c {:keys [others was]}]
  (let [libraries (known (:sources (layout/sources-and-assets files)) false was)
        opts {:keep-layout? true :says #(:graph (layout/read-in (constantly libraries) % {}))}
        g (graph-shown db formats c)
        before (graph-shown db formats (first (:parents (ops/commit (:conn db) c))))
        write (layout/untouched files before g (layout/view-writes files before g opts))
        theirs (fn [other]
                 (let [there (select-keys other (keys (filter val write)))
                       of-these (update g :files (partial into {} (filter #(there (:path (val %))))))]
                   (apply dissoc there (keys (layout/view-writes there {} of-these opts)))))]
    {:write (into write (map theirs) others) :known libraries}))

(defn differing
  "The paths of the files of directory `d` that do not say what commit `c` of
  `db` does, and of those only one of the two has: {:differing [path]}."
  [known db {:keys [files formats]} c {:keys [was]}]
  (let [libraries (known (:sources (layout/sources-and-assets files)) false was)
        read-in #(:graph (layout/read-in (constantly libraries) % {}))]
    {:differing (layout/differing files (read-in files) (graph-shown db formats c) read-in) :known libraries}))

(defn commit
  "What directory `d` says as a commit on `parents`, commits of value `db`:
  `robertluo.clodolt/commit-of`."
  [known db {:keys [files formats] :as d} {:keys [parents was] :as told}]
  (check-parents db parents)
  (let [;; asked once, and not of what is read: that it cannot be told is no fault of the code's
        libraries (known (:sources (layout/sources-and-assets files)) false was)
        known (constantly libraries)
        {made :db-after {id :made} :tempids} (effects/with (reaching db parents) :admin
                                               [[:changes nil {:change/id :made :change/parents (vec parents)}]])
        base (into {} (for [k wc/colls] [k (mapv #(dissoc % :change/id) (api/code-entities made id k))]))
        at (fn [db] (ops/commit (:conn db) (history/resolve-rev db (history/commits (:conn db)) id)))
        {:keys [tx-data report read]} (reading #(checkout/synced known (assoc d :view {:change id :commit (:commit (at made))} :base base) {}))
        after (if (seq tx-data) (:db-after (reading #(effects/with made :admin tx-data))) made)
        {:keys [code] :as its} (at after)
        c (stored its told)]
    {:tx-data [[:commits nil (history/packed after c)]]
     :commit (:commit c)
     :known libraries
     :same? (= code (:code (ops/commit (:conn db) (first parents))))
     :differing (layout/differing files read (graph-shown after formats (:commit its))
                                  #(:graph (layout/read-in known % {})))
     :report report}))
