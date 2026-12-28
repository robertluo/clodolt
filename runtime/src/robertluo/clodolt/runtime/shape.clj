(ns robertluo.clodolt.runtime.shape
  "What is asked of the collections a server offers (`robertluo.clodolt.runtime`),
  and what they answer: pure.")

(defn- closed [& entries] (into [:map {:closed true}] entries))
(defn- opt [k schema] [k {:optional true} schema])

(def evaluation
  "What `:evals` answers."
  (closed [:eval/change :string]
           [:eval/commit :string]
           (opt :eval/value :string)
           (opt :eval/failed [:vector (closed [:eval/name :string]
                                              (opt :eval/unit :uuid)
                                              (opt :eval/line :int)
                                              [:eval/message :string]
                                              (opt :eval/type :string))])
           (opt :eval/refused :string)
           (opt :eval/thrown (closed [:eval/message :string]
                                     [:eval/type :string]
                                     (opt :eval/data :string)
                                     [:eval/at [:vector (closed [:eval/name :string] [:eval/unit :uuid] [:eval/line :int])]]))
           (opt :eval/out :string)
           (opt :eval/loaded [:vector :string])
           (opt :eval/again [:vector :string])
           (opt :eval/restarted :string)))

(def tests-run
  "What `:test-runs` answers."
  (closed [:test/change :string]
          [:test/commit :string]
          [:test/namespaces [:vector :string]]
          [:test/state [:enum :running :done]]
          [:test/started inst?]
          (opt :test/finished inst?)
          (opt :test/passed? :boolean)
          (opt :test/exit :int)
          (opt :test/counts (closed [:tests :int] [:assertions :int] [:failures :int] [:errors :int]))
          (opt :test/failures [:vector (closed [:test/var :string]
                                               [:test/kind [:enum :fail :error]]
                                               [:test/file :string]
                                               [:test/line [:maybe :int]]
                                               (opt :test/message :string)
                                               (opt :test/expected :string)
                                               (opt :test/actual :string))])
          (opt :test/output :string)
          (opt :test/error :string)))

(def evaluation-asked
  (closed [:change/id :string]
          (opt :eval/ns [:string {:min 1}])
          (opt :eval/code [:string {:min 1}])
          (opt :eval/fresh? :boolean)
          (opt :eval/timeout-ms [:int {:min 1 :max 600000}])))

(def tests-asked
  (closed [:change/id :string]
          (opt :test/namespaces [:vector [:string {:min 1}]])
          (opt :test/run? :boolean)
          (opt :test/wait-ms [:int {:min 0 :max 600000}])))

(defn options
  "The options of `robertluo.clodolt.runtime/eval` that query `q` of `:evals` gives."
  [{:eval/keys [ns code fresh? timeout-ms]}]
  (cond-> {:ns ns :code code :fresh fresh?} timeout-ms (assoc :timeout-ms timeout-ms)))

(defn- named [m] (update-keys m #(if (= :id %) :eval/unit (keyword "eval" (name %)))))

(defn evaluated
  "Answer `r` of `eval` on `change` as `:evals` answers it."
  [{:change/keys [id commit]} r]
  (cond-> (assoc (named r) :eval/change id :eval/commit commit)
    (:failed r) (assoc :eval/failed (mapv #(select-keys (named %) [:eval/name :eval/unit :eval/line :eval/message :eval/type])
                                          (:failed r)))
    (:thrown r) (assoc :eval/thrown (named (update (:thrown r) :at (partial mapv named))))))
