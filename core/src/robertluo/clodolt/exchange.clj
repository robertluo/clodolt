(ns robertluo.clodolt.exchange
  "Commits between databases, as a server gives and takes them (docs/api.md,
  Commits). A commit is the same on every machine, its id a hash of what it
  says; what goes over the wire is that and a pack, what its code changes
  from its first parent. Whoever receives one checks it against its id.
  `robertluo.clodolt.remote` is the other end: clone, fetch and push."
  (:require [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]))

(defn commit-entity
  "Commit `c` (as `ops/commit` answers it) as the API shows it."
  [{:keys [commit code parents change description author email date]}]
  {:commit/id commit :commit/code code :commit/parents parents :commit/change change
   :commit/description description :commit/author {:author/name author :author/email email} :commit/date date})

(defn packed
  "`commit-entity` with what another machine needs to make it: `:commit/pack`."
  [repo {:keys [parents snapshot] :as c}]
  (cond-> (commit-entity c)
    (seq parents) (assoc :commit/pack (store/pack (:conn repo) (history/snapshot-of repo (first parents)) snapshot))))

(defn missing
  "The commits that commit `tip` descends from, itself included, and none of
  `since` do: parents first. Those of `since` that are not here are ignored."
  [repo tip since]
  (let [commit #(ops/commit (:conn repo) %)
        theirs (changes/ancestors-of commit (filter commit since))
        ours (remove theirs (changes/ancestors-of commit [tip]))]
    (mapv commit (changes/topo commit ours))))

(defn remotes
  "The remotes of `repo`: {name {:url :project}}."
  [repo]
  (or (:remotes (ops/settings (:conn repo))) {}))
