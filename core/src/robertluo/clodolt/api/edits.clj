(ns robertluo.clodolt.api.edits
  "What a write on a collection of a change's code does to its graph."
  (:require [robertluo.clodolt.api.edit :as beside]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.clojure.move :as move]
            [robertluo.clodolt.clojure.text :as text]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms]))

(def ^:private unit-prefix {:definitions "definition" :methods "method" :extensions "extension"})

(def ^:private unit-kinds {"definition" :def "method" :method "extension" :extend})

(defn- said
  "What `v` says under the keys of `as`, {key [plain-key f]}, under the plain ones, each
  `(f value)`."
  {:examples {[{:a 1 :b nil :c 3} {:a [:x inc] :b [:y some?] :d [:z inc]}] {:x 2 :y false}}}
  [v as]
  (into {} (for [[k [plain f]] as :when (contains? v k)] [plain (f (get v k))])))

(defn- opened "API node `n` open, nil for none." [n] (some-> n shape/open-node))

(defn- put-unit
  "Graph `g` with `v`, a definition's, method's or extension's as `prefix` says,
  written: unit `id`, or with none a new one, `new-id`."
  [g prefix id v new-id]
  (let [k #(keyword prefix %)]
    (when (and (nil? id) (nil? (get v (k "file")))) (beside/refuse (str (k "file") " is needed")))
    (when (and (get v (k "code")) (some #(contains? v (k %)) ["form" "before" "after"]))
      (beside/refuse (str (k "code") " is the whole " prefix ": write it, or its form, before and after")))
    (edit/put-unit g (unit-kinds prefix) id
                   (assoc (said v {(k "file") [:file identity] (k "follows") [:follows identity] (k "code") [:text identity]
                                   (k "before") [:before shape/open-nodes] (k "form") [:form opened] (k "after") [:after shape/open-nodes]})
                          :id new-id))))

(defn- put-namespace [g id v new-id]
  (when (and (nil? id) (nil? (:ns/file v))) (beside/refuse ":ns/file is needed"))
  (edit/put-namespace g id (assoc (said v {:ns/name [:name identity] :ns/file [:path identity] :ns/requires-at [:requires-at identity]
                                           :ns/requires [:requires (partial mapv shape/open-require)]
                                           :ns/meta [:meta opened] :ns/more-meta [:more-meta shape/open-nodes] :ns/doc [:doc opened]
                                           :ns/clauses [:clauses shape/open-nodes] :ns/before [:before shape/open-nodes] :ns/after [:after shape/open-nodes]})
                                  :id new-id)))

(defn- not-beside! [path]
  (when-let [k ({decisions/path :decisions platforms/path :platforms} path)]
    (beside/refuse (str path " is where a directory has the " (name k) ": write " k))))

(defn- put-file [g path v]
  (when (not= path (:file/path v)) (not-beside! (:file/path v)))
  (edit/put-file g path (said v {:file/path [:path identity] :file/dialect [:dialect identity] :file/order [:order identity]
                                 :file/head [:head shape/open-nodes]})))

(defn- moved
  "Definition `id` in the file `v` names, and what else `v` says written there."
  [g id {:definition/keys [file follows] :as v}]
  (let [here? (= file (get-in g [:files (get-in g [:units id :file]) :path]))
        g (if here? g (move/definition g id file follows))
        v (cond-> (dissoc v :definition/file) (not here?) (dissoc :definition/follows))]
    (if (seq v) (put-unit g "definition" id v nil) g)))

(def ^:private advice
  "What a write is to say instead, in the API's words, by why one of code is refused."
  {:unnamed "a :name node"
   :renamed "rename a var with {:vars {[{:change/id c :var/id id} {:var/name new-name}] ?v}}, which every use follows"})

(defn- advised
  "Refusal `e` of a write of code, with the advice there is for it."
  [e]
  (let [{:keys [because] :as data} (ex-data e)]
    (if-let [more (advice because)]
      (ex-info (str (ex-message e) ": " more) (dissoc data :because) e)
      e)))

(defn- pruned
  "Graph `after` of a write of code on `before`, with nothing kept beside the code, a
  decision or an entity of the project's own kinds, referring to what is gone."
  [after before]
  (kinds/pruned (decisions/pruned after) before))

(defn- written
  "Graph `g` with the write `q` `v` to collection `k` done, `id` being the entity's."
  [k g q v id]
  (let [create? (nil? q), delete? (nil? v)
        was (when-not create? id)]
    (case k
      :vars (edit/rename-var g id (:var/name v))
      :namespaces (if (and delete? (not create?)) (edit/delete-namespace g id) (put-namespace g was v id))
      (:definitions :methods :extensions) (let [p (unit-prefix k)]
                                            (cond create? (put-unit g p nil v id)
                                                  delete? (edit/delete-unit g (unit-kinds p) id)
                                                  (:definition/file v) (moved g id v)
                                                  :else (put-unit g p id v nil)))
      :files (if (and delete? (not create?)) (edit/delete-file g id) (put-file g was v))
      :assets (cond create? (do (not-beside! id) (beside/create-asset g id v))
                    delete? (beside/delete-asset g id)
                    :else (beside/put-asset g id v))
      :decisions (if delete? (decisions/delete g id) (decisions/put g id v))
      :platforms (cond create? (platforms/create g id v)
                       delete? (platforms/delete g id)
                       :else (platforms/change g id v))
      :kinds (kinds/declared g create? id v)
      :conflicts (if delete? (beside/resolve-as-is g id) (beside/take-side g id (:conflict/take v)))
      ;; of a kind the project declares
      (kinds/edited g k q v id))))

(def ^:private of-code #{:namespaces :definitions :methods :extensions :files :conflicts})

(defn edited
  "Graph `g` with the write `q` `v` to collection `k` done; `id` names the
  entity (made up for a new one)."
  [k g q v id]
  (let [after (try (written k g q v id)
                   (catch clojure.lang.ExceptionInfo e (throw (advised e))))]
    (cond-> after (of-code k) (pruned g))))

(defn left-out
  "What write `[k q v id]`, which made graph `g` be `g2`, left out of what
  was attached to the definition it wrote as code, as texts; nil when
  nothing. Code is the whole of a definition: what it does not hold goes."
  [g g2 [k q v id]]
  (when (and q (some-> (unit-prefix k) (keyword "code") v))
    (text/left-out g g2 id)))
