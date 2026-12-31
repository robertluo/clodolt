(ns robertluo.clodolt.api.edits
  "What a write on a collection of a change's code does to its graph."
  (:require [robertluo.clodolt.api.code :as code]
            [robertluo.clodolt.api.edit :as edit]
            [robertluo.clodolt.api.move :as move]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms]))

(def ^:private unit-prefix {:definitions "definition" :methods "method" :extensions "extension"})

(defn- moved
  "Definition `id` in the file `v` names, and what else `v` says written there."
  [g id {:definition/keys [file follows] :as v}]
  (let [here? (= file (get-in g [:files (get-in g [:units id :file]) :path]))
        g (if here? g (move/definition g id file follows))
        v (cond-> (dissoc v :definition/file) (not here?) (dissoc :definition/follows))]
    (if (seq (dissoc v ::edit/id)) (edit/put-unit g "definition" id v) g)))

(defn edited
  "Graph `g` with the write `q` `v` to collection `k` done; `id` names the
  entity (made up for a new one)."
  [k g q v id]
  (let [create? (nil? q), delete? (nil? v)
        v (when v (assoc v ::edit/id id))]
    (case k
      :vars (edit/rename-var g id (:var/name v))
      :namespaces (cond create? (edit/put-namespace g nil v)
                        delete? (edit/delete-namespace g id)
                        :else (edit/put-namespace g id v))
      (:definitions :methods :extensions) (let [p (unit-prefix k)]
                                            (cond create? (edit/put-unit g p nil v)
                                                  delete? (edit/delete-unit g p id)
                                                  (:definition/file v) (moved g id v)
                                                  :else (edit/put-unit g p id v)))
      :files (cond create? (edit/put-file g nil v)
                   delete? (edit/delete-file g id)
                   :else (edit/put-file g id v))
      :assets (cond create? (edit/create-asset g id v)
                    delete? (edit/delete-asset g id)
                    :else (edit/put-asset g id v))
      :decisions (if delete? (decisions/delete g id) (decisions/put g id v))
      :platforms (cond create? (platforms/create g id v)
                       delete? (platforms/delete g id)
                       :else (platforms/change g id v))
      :kinds (kinds/declared g create? id v)
      :conflicts (if delete? (edit/resolve-as-is g id) (edit/take-side g id (:conflict/take v)))
      ;; of a kind the project declares
      (kinds/edited g k q (dissoc v ::edit/id) id))))

(defn left-out
  "What write `[k q v id]`, which made graph `g` be `g2`, left out of what
  was attached to the definition it wrote as code, as texts; nil when
  nothing. Code is the whole of a definition: what it does not hold goes."
  [g g2 [k q v id]]
  (when (and q (some-> (unit-prefix k) (keyword "code") v))
    (code/left-out g g2 id)))
