(ns robertluo.clodolt.runtime
  "Running a project's code, on this machine: `eval` in a change, and what a
  server is given to offer that and the runs of tests (docs/ai.md, sections 6
  and 10). It is a component of its own, and core knows nothing of it: a server
  made without `collections` runs no code."
  (:refer-clojure :exclude [eval])
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.test-run :as test-run]))

(defn eval
  "Runs the code of the change at `rev` of project value `db`: evaluates `:code`,
  text, in namespace `:ns` of it, in a process that loads what that takes from
  the graph.

    (eval db change {:ns \"a.util\" :code \"(helper 3)\"})
    => {:value \"4\" :out \"\" :loaded [\"a.util\"] :again []}

  Nothing is defined by it: code that would is `:refused`, for what is
  defined is defined in the graph. In place of `:value` it may also answer
  `:failed`, the definitions that do not load, or `:thrown`, what was thrown
  and the definitions it came through. Without `:code` it only loads: `:ns`,
  or without that all namespaces, so whether the change compiles. It gives up
  after `:timeout-ms`.

  The process is kept for the next call, and brought to the code of that by
  evaluating `:again` what differs. It answers as a new one would: what an
  evaluation did to vars and the atoms in them is put back, and where nothing
  less is safe a new one is started, `:restarted` saying why. With `:fresh`
  true it is a new one. What evaluated code does elsewhere, to files or to the
  state of libraries, is not undone in one that is kept.

  A project elsewhere is not run, nor a directory; and a reader may not."
  [db rev opts]
  (when (or (:directory db) (= :reader (clodolt/role db)))
    (throw (ex-info "Running code is for members and admins of a project" {:type :forbidden})))
  (process/evaluate db rev opts))

;; ---------------------------------------------------------------------------
;; What a server offers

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

(defn- evaluated [db {:eval/keys [ns code fresh? timeout-ms] :as q}]
  (when-let [{:change/keys [id commit]} ('c (clodolt/pull db {:changes {(select-keys q [:change/id]) '?c}}))]
    (let [named (fn [m] (update-keys m #(if (= :id %) :eval/unit (keyword "eval" (name %)))))
          r (eval db id (cond-> {:ns ns :code code :fresh fresh?} timeout-ms (assoc :timeout-ms timeout-ms)))]
      (cond-> (assoc (named r) :eval/change id :eval/commit commit)
        (:failed r) (assoc :eval/failed (mapv #(select-keys (named %) [:eval/name :eval/unit :eval/line :eval/message :eval/type])
                                              (:failed r)))
        (:thrown r) (assoc :eval/thrown (named (update (:thrown r) :at (partial mapv named))))))))

(def collections
  "`:evals` and `:test-runs`, for `robertluo.clodolt/connect` to a server."
  {:evals {:schema [:map-of (closed [:change/id :string]
                                    (opt :eval/ns [:string {:min 1}])
                                    (opt :eval/code [:string {:min 1}])
                                    (opt :eval/fresh? :boolean)
                                    (opt :eval/timeout-ms [:int {:min 1 :max 600000}]))
                    [:maybe evaluation]]
           :read evaluated}
   :test-runs {:schema [:map-of (closed [:change/id :string]
                                        (opt :test/namespaces [:vector [:string {:min 1}]])
                                        (opt :test/run? :boolean)
                                        (opt :test/wait-ms [:int {:min 0 :max 600000}]))
                        [:maybe tests-run]]
               :read test-run/lookup
               :follows-code? true}})
