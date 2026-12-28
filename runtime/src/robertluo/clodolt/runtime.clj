(ns robertluo.clodolt.runtime
  "Running a project's code, on this machine: `eval` in a change, and what a
  server is given to offer that and the runs of tests (docs/ai.md, sections 6
  and 10). It is a component of its own, and core knows nothing of it: a server
  made without `collections` runs no code."
  (:refer-clojure :exclude [eval])
  (:require [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.runtime.process :as process]
            [robertluo.clodolt.runtime.shape :as shape]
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

(def evaluation "What `:evals` answers." shape/evaluation)
(def tests-run "What `:test-runs` answers." shape/tests-run)

(defn- evaluated [db q]
  (when-let [{:change/keys [id] :as change} ('c (clodolt/pull db {:changes {(select-keys q [:change/id]) '?c}}))]
    (shape/evaluated change (eval db id (shape/options q)))))

(def collections
  "`:evals` and `:test-runs`, for `robertluo.clodolt/connect` to a server."
  {:evals {:schema [:map-of shape/evaluation-asked [:maybe evaluation]]
           :read evaluated}
   :test-runs {:schema [:map-of shape/tests-asked [:maybe tests-run]]
               :read test-run/lookup
               :follows-code? true}})
