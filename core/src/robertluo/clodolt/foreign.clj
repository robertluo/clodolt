(ns robertluo.clodolt.foreign
  "A commit that another version control made, as one of this: what a
  directory says, on the commits that are its parents here, with its own
  message, author and date. Pure but for `known` (`robertluo.clodolt.layout`):
  nothing is written."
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

(defn commit
  "What directory `d` says as a commit on `parents`, commits of value `db`:
  `robertluo.clodolt/commit-of`."
  [known db {:keys [files formats] :as d} {:keys [parents change description author date was]}]
  (when-not (every? #(ops/commit (:conn db) %) parents)
    (throw (ex-info "The parents of a commit are to be here" {:type :not-found :parents parents})))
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
        c (merge (select-keys its [:code :snapshot :kinds])
                 {:parents (vec parents) :change change :description (str/trimr (str description))
                  :author (:user/name author) :email (:user/email author) :date date})
        c (assoc c :commit (changes/commit-id c))]
    {:tx-data [[:commits nil (history/packed after c)]]
     :commit (:commit c)
     :known libraries
     :same? (= code (:code (ops/commit (:conn db) (first parents))))
     :differing (layout/differing files read (formats/as-shown formats (history/graph-at after (:commit its)))
                                  #(:graph (layout/read-in known % {})))
     :report report}))
