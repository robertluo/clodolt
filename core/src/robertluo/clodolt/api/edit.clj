(ns robertluo.clodolt.api.edit
  "Writes on what a change has that is no code of its own: other files, and the
  conflicts of a merge. Pure functions from a graph and a write to the new graph, as
  `robertluo.clodolt.clojure.edit` has those on code."
  (:require [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]))

(defn refuse "Refuses a write, saying `msg`." [msg] (throw (ex-info msg {:type :invalid-mutation})))

(defn- not-found [msg] (throw (ex-info msg {:type :not-found})))

;; ---------------------------------------------------------------------------
;; Assets

(declare put-asset)

(defn create-asset [g path v]
  (when (get-in g [:assets path]) (refuse (str "Asset " path " exists")))
  (when (some #(= path (:path %)) (vals (:files g))) (refuse (str path " is a Clojure file")))
  (put-asset g path v))

(defn put-asset [g path v]
  (let [old (get-in g [:assets path])]
    (when (and (nil? old) (nil? (:asset/content v))) (refuse ":asset/content is needed"))
    (assoc-in g [:assets path] {:path path
                                :content (or (:asset/content v) (:content old))
                                :executable? (boolean (get v :asset/executable? (:executable? old)))})))

(defn delete-asset [g path]
  (when-not (get-in g [:assets path]) (not-found (str "No asset " path)))
  (update g :assets dissoc path))

;; ---------------------------------------------------------------------------
;; Conflicts

(defn- the-conflict [g id] (or (get-in g [:conflicts id]) (not-found (str "No conflict " id))))

(defn- drop-conflict [g {:keys [id sides]}]
  (-> g
      (update :conflicts dissoc id)
      (update :units #(apply dissoc % (remove nil? (vals sides))))
      (cond-> (empty? (dissoc (:conflicts g) id)) (dissoc :conflicts))))

(defn- put-order
  "Units `run`, of one file, put one after another after unit `after`, or first, which is
  after the file's ns form."
  [g run after]
  (let [file (get-in g [:units (first run) :file])
        order (remove (set run) (get-in g [:files file :units]))
        head (count (take-while #(#{:ns :head} (get-in g [:units % :kind])) order))
        i (cond (nil? after) head
                (some #{after} order) (inc (count (take-while #(not= after %) order)))
                :else (refuse "What it stood after is not in its file any more: place it, and delete the conflict"))
        [before after] (split-at i order)
        run (filter #(= file (get-in g [:units % :file])) run)]
    (assoc-in g [:files file :units] (vec (concat before run after)))))

(defn take-side
  "Resolves conflict `id` with `side` (:base, :ours or :theirs). What names what is
  gone by it stays: that is for `api.edits`."
  [g id side]
  (let [{:keys [kind unit var detail sides] :as c} (the-conflict g id)]
    (case kind
      :unit (let [main (get-in g [:units unit])
                  chosen (get-in g [:units (get sides side)])]
              (if chosen
                (-> g
                    (assoc-in [:units unit] (assoc (select-keys chosen [:anchor :items :kind :var :ns :macros])
                                                   :id unit :file (:file main)))
                    (drop-conflict c)
                    (->> (edit/finish g)))
                ;; the side deleted it
                (-> g
                    (drop-conflict c)
                    (as-> g2 (edit/delete-unit g2 (:kind main) unit)))))
      :decision (-> g (decisions/take-side c side) (drop-conflict c))
      (:entity :kind) (-> g (kinds/take-side c side) (drop-conflict c))
      :order (-> g (put-order (:units c) (get detail side)) (drop-conflict c))
      :rename (-> g (assoc-in [:vars var :name] (or (get detail side) (refuse (str "No " (name side) " side"))))
                  (drop-conflict c))
      (refuse (str "A " (name kind) " conflict is resolved by deleting it, once its subject is as wanted")))))

(defn resolve-as-is
  "Resolves conflict `id` with its subject as it is now."
  [g id]
  (let [{:keys [kind unit] :as c} (the-conflict g id)]
    (when (and (= :unit kind) (nil? (get-in g [:units unit :anchor])))
      (refuse "Take a side, or write the definition first"))
    (drop-conflict g c)))
