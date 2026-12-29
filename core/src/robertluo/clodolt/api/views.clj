(ns robertluo.clodolt.api.views
  "Syncing a directory view through the API (docs/api.md, Operations): the
  view, as entities, written back into its change as one operation. A view
  sends what it changed since it was taken from commit `base`; the change is
  amended with it, merged with what the change became since (conflicts
  recorded in it), or, when immutable, given a new change on top."
  (:require [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.kinds :as kinds]))

(def id-keys
  "The collections a view is made of, and the id key of each."
  {:namespaces :ns/id :vars :var/id :definitions :definition/id :methods :method/id
   :extensions :extension/id :files :file/path :assets :asset/path :decisions :decision/id
   :platforms :platform/name :kinds :kind/name :entities kinds/entity-link :conflicts :conflict/id})

(defn keyed
  "Entities by collection, as {collection {id entity}}."
  [es]
  (into {} (for [[k xs] es :when (id-keys k)] [k (into {} (map (juxt (id-keys k) identity)) xs)])))

(defn- unit-key [g u]
  (case (:kind u)
    :ns [:namespaces (:ns u)]
    :head [:files (get-in g [:files (:file u) :path])]
    :def [:definitions (:id u)]
    :method [:methods (:id u)]
    :extend [:extensions (:id u)]))

(defn patched
  "Graph `old`, the content of `change`, with `entities` (by collection) put
  in and the ids of `removed` (by collection) taken out. What is not touched
  is kept as `old` has it, internals included (how macros resolved), so the
  graph stores as only what changed."
  [old change entities removed]
  (let [put (keyed entities)
        touched? (fn [[k id]] (contains? (get put k) id))
        after (reduce-kv (fn [m k ids] (update m k #(apply dissoc % ids)))
                         (merge-with merge (keyed (shape/entities change old)) put)
                         removed)
        g (unshape/graph (update-vals after vals))
        old-files (into {} (for [f (vals (:files old))] [(:path f) f]))
        file-id (into {} (for [f (vals (:files g))] [(:id f) (or (:id (old-files (:path f))) (:id f))]))
        old-unit (fn [u] (case (:kind u)
                           :ns (some #(when (and (= :ns (:kind %)) (= (:ns u) (:ns %))) %) (vals (:units old)))
                           :head (let [f (old-files (get-in g [:files (:file u) :path]))]
                                   (some #(when (= :head (get-in old [:units % :kind])) (get-in old [:units %])) (:units f)))
                           (get-in old [:units (:id u)])))
        unit-id (into {} (for [u (vals (:units g))] [(:id u) (or (:id (old-unit u)) (:id u))]))
        kept (fn [k id x] (if (touched? [k id]) x (get-in old [k id] x)))]
    (kinds/pruned
     (cond-> {:namespaces (into {} (for [[id n] (:namespaces g)] [id (kept :namespaces id n)]))
              :vars (into {} (for [[id v] (:vars g)] [id (kept :vars id v)]))
              :requires (into {} (for [id (keys (:namespaces g))
                                       :let [r (if (touched? [:namespaces id]) (get-in g [:requires id]) (get-in old [:requires id]))]
                                       :when (seq r)]
                                   [id r]))
              :units (into {} (for [u (vals (:units g))
                                    :let [o (old-unit u)]]
                                (if (and o (not (touched? (unit-key g u))))
                                  [(:id o) o]
                                  [(unit-id (:id u)) (assoc u :id (unit-id (:id u)) :file (file-id (:file u)))])))
              :files (into {} (for [f (vals (:files g))
                                    :let [fid (file-id (:id f))]]
                                [fid (if (or (touched? [:files (:path f)]) (not (get-in old [:files fid])))
                                       (assoc f :id fid :units (mapv unit-id (:units f)))
                                       (get-in old [:files fid]))]))
              :assets (:assets g)}
       (seq (:decisions g)) (assoc :decisions (:decisions g))
       (seq (:platforms g)) (assoc :platforms (:platforms g))
       true (kinds/with-kinds
             (into {} (for [[n k] (:kinds g)] [n (kept :kinds n k)]))
             (into {} (for [[n es] (:entities g)]
                        [n (into {} (for [[id e] es] [id (if (touched? [:entities (kinds/entity-link e)]) e (get-in old [:entities n id] e))]))])))
       (seq (:conflicts g)) (assoc :conflicts (into {} (for [[id c] (:conflicts g)]
                                                         [id (if (touched? [:conflicts id])
                                                               (update c :sides #(some-> % (update-vals unit-id)))
                                                               (get-in old [:conflicts id]))]))))
     old)))

(defn- current
  "The commit of change `change` now."
  [dag change]
  (let [cs (filter #(= change (:change %)) (vals dag))]
    (case (count cs)
      0 (throw (ex-info "The change of the view is gone (abandoned or undone); export it again"
                        {:type :invalid-mutation :change change}))
      1 (:commit (first cs))
      (throw (ex-info (str "Change " change " is divergent") {:type :invalid-mutation :change change})))))

(defn synced
  "The operation of `changes` that writes a view into its change: `entities` (by
  collection) are what the view holds that commit `base` of change `change` (its
  commit now, when nil) did not, `removed` the ids of what it no longer
  holds. When the change has moved since `base`, the view is merged into it,
  conflicts recorded; when it is immutable, a new change on top holds it, and
  `branch`, when it pointed at it, moves along."
  [{:keys [graph-at merge] :as env} s {:keys [change base branch entities removed]}]
  (let [now (current (changes/commits s) change)
        base (or base now)
        old (graph-at s base)
        view (patched old change entities removed)
        graph (if (= now base)
                view
                (:graph (merge old (graph-at s now) view
                               {:labels {:ours (str "change " (subs change 0 (min 8 (count change)))) :theirs "view"}})))
        [s {:keys [change] :as result}] (changes/put env s now graph branch)]
    {:state s :result result
     :entry {:kind :sync :change change :description (str "Sync view into change " (changes/short-id change))}}))

(def derived
  "Attributes the API derives from others, which a view neither writes nor
  compares: code as text (docs/ai.md)."
  [:definition/code :method/code :extension/code])

(defn- strip [es] (update-vals es (fn [xs] (mapv #(apply dissoc % :change/id derived) xs))))

(defn- left-over
  "The ids of `before`, both keyed, that `after` lacks and that are not removed
  for that: the libraries' namespaces and vars. Code that uses one no longer
  does not say it is there, and a change keeps it, as what is undone may name it
  by its id. Not where `after` has another by that name, nor a var whose
  namespace is gone."
  [before after]
  (let [names (fn [k f] (into #{} (map f) (vals (k after))))
        ns-names (names :namespaces :ns/name)
        var-names (names :vars (juxt :var/ns :var/name))
        spaces (into #{} (for [[id e] (:namespaces before) :when (and (:ns/external? e) (not (ns-names (:ns/name e))))] id))
        there? #(or (spaces %) (contains? (:namespaces after) %))]
    (into spaces
          (for [[id {:var/keys [external? ns name]}] (:vars before) :when (and external? (there? ns) (not (var-names [ns name])))] id))))

(defn delta
  "What entities `after` (by collection) hold that `before` do not:
  {:entities {collection [entity]} :removed {collection [id]}}, either
  empty when nothing changed. Bytes compare by value."
  [before after]
  (let [b (keyed (strip before))
        a (keyed (strip after))
        left (left-over b a)
        same? (fn [x y] (or (= x y)
                            (and (bytes? (:asset/content x)) (bytes? (:asset/content y))
                                 (java.util.Arrays/equals ^bytes (:asset/content x) ^bytes (:asset/content y))
                                 (= (dissoc x :asset/content) (dissoc y :asset/content)))))]
    {:entities (into {} (for [k (keys id-keys)
                              :let [es (vec (for [[id e] (get a k) :when (not (same? e (get-in b [k id])))] e))]
                              :when (seq es)]
                          [k es]))
     :removed (into {} (for [k (keys id-keys)
                             :let [ids (vec (remove #(or (contains? (get a k) %) (left %)) (keys (get b k))))]
                             :when (seq ids)]
                         [k ids]))}))
