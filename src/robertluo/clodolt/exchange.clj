(ns robertluo.clodolt.exchange
  "Commits between databases, as a server gives and takes them (docs/api.md,
  Commits). A commit is the same on every machine, its id a hash of what it
  says; what goes over the wire is that and a pack, what its code changes
  from its first parent. Whoever receives one checks it against its id.
  `robertluo.clodolt.remote` is the other end: clone, fetch and push."
  (:require [clojure.string :as str]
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
        theirs (history/ancestors-of commit (filter commit since))
        ours (remove theirs (history/ancestors-of commit [tip]))]
    (mapv commit (history/topo commit ours))))

(defn receive!
  "Stores a commit made elsewhere, as `packed` answers it, its parents being
  here. It is on no branch yet. Refused unless it is what it says it is.
  Answers whether it was new."
  [repo {:commit/keys [id code parents change description author date pack]}]
  (when-not (re-matches #"[k-z]{32}" (str change))
    (throw (ex-info (str "Not a change id: " change) {:type :invalid-mutation})))
  (ops/keep-commit! (:conn repo)
                    {:commit id :code code :parents (vec parents) :change change :description description
                     :author (:author/name author) :email (:author/email author) :date date}
                    (fn []
                      (when-not pack (throw (ex-info (str "Commit " id " comes without its code") {:type :invalid-mutation})))
                      (store/unpack! (:conn repo) (history/snapshot-of repo (first parents)) pack code))))

(defn move!
  "Moves branches to commits received, as one operation: `moves` is {branch
  {:from :to}}, `:from` where the sender saw it (nil: it was not there).
  Refused whole when a branch is elsewhere by now, or would not move
  forward; and when it is protected, unless `protected?`."
  [repo moves protected?]
  (let [conn (:conn repo)
        refuse (fn [type msg] (throw (ex-info msg {:type type})))]
    (ops/op! conn
             (fn [_] {:kind :push :description (str "Push of " (str/join ", " (sort (keys moves))))})
             (fn []
               (doseq [[b {:keys [from to]}] moves
                       :let [now ((ops/heads conn) b)]]
                 (history/check-branch-name! b)
                 (when (and (contains? (:immutable repo) b) (not protected?))
                   (refuse :forbidden (str "Branch " b " is protected")))
                 (when (not= now from) (refuse :invalid-mutation (str "Branch " b " has moved: fetch first")))
                 (when-not (ops/commit conn to) (refuse :invalid-mutation (str "No commit " to)))
                 (when (and now (not ((history/ancestors-of #(ops/commit conn %) [to]) now)))
                   (refuse :invalid-mutation (str "Branch " b " only moves forward by a push")))
                 (ops/move-branch! conn b to))
               (history/normalize-hidden! conn)
               moves)
             (get-in repo [:author :user/name]))))
