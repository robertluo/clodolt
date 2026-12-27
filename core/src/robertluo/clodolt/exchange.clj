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

(defn remotes
  "The remotes of `repo`: {name {:url :project}}."
  [repo]
  (or (:remotes (ops/settings (:conn repo))) {}))

(defn api-url
  "`url`, with the API's path when it names a server alone. Refused when it
  holds credentials."
  [url]
  (let [refuse #(throw (ex-info % {:type :invalid-mutation}))
        uri (try (java.net.URI. url) (catch java.net.URISyntaxException _ nil))]
    (when-not (and uri (#{"http" "https"} (.getScheme uri)) (.getHost uri)) (refuse (str "Not a server's URL: " url)))
    (when (.getUserInfo uri) (refuse "Credentials do not belong in a remote's URL: it is stored"))
    (if (contains? #{"" "/"} (or (.getPath uri) "")) (str (str/replace url #"/$" "") "/api") url)))

(defn checked-remotes
  "Remotes `rs` ({name {:url :project}}) as they are kept."
  [rs]
  (not-empty
   (into (sorted-map)
         (for [[remote {:keys [url project]}] rs]
           (do (when-not (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]*" (str remote))
                 (throw (ex-info (str "Not a remote's name: " (pr-str remote)) {:type :invalid-mutation})))
               [remote {:url (api-url url) :project project}])))))

(defn named
  "The branch here that says where `branch` of `remote` was when last seen."
  [branch remote]
  (str branch "@" remote))

(defn seen
  "Where the branches of `remote` were when last seen: {branch commit}."
  [repo remote]
  (into {} (for [[b h] (ops/heads (:conn repo)) :when (str/ends-with? b (str "@" remote))]
             [(subs b 0 (- (count b) (count remote) 1)) h])))

(defn note!
  "Records, as one operation, that the branches of `remote` are where `there`
  says, {branch commit}, all of them, their commits being here; and moves
  local branches along: `moves` is as `move!` has it. A local branch only
  moves forward, unless it was where the remote's was and is not protected:
  then it was rewritten there."
  [repo remote there moves]
  (let [conn (:conn repo)
        refuse (fn [type msg] (throw (ex-info msg {:type type})))]
    (checked-remotes {remote {:url "http://localhost" :project ""}}) ; its name
    (ops/op! conn
             (fn [_] {:kind :fetch :description (str "Fetch from " remote)})
             (fn []
               (let [was (seen repo remote)
                     here (ops/heads conn)]
                 (doseq [[b c] there]
                   (history/check-branch-name! b)
                   (when-not (ops/commit conn c) (refuse :invalid-mutation (str "No commit " c))))
                 (doseq [[b {:keys [from to]}] moves
                         :let [now (here b)]
                         :when (not= now to)]
                   (history/check-branch-name! b)
                   (when (not= to (there b)) (refuse :invalid-mutation (str "Branch " b " of " remote " is not at " to)))
                   (when (or (nil? now) (not= now from)) (refuse :conflict (str "Branch " b " has moved meanwhile")))
                   (when-not (or ((history/ancestors-of #(ops/commit conn %) [to]) now)
                                 (and (= now (was b)) (not (contains? (:immutable repo) b))))
                     (refuse :invalid-mutation (str "Branch " b " holds what " (named b remote) " does not: merge it"))))
                 (doseq [b (keys was) :when (not (there b))] (ops/move-branch! conn (named b remote) nil))
                 (doseq [[b c] there] (ops/move-branch! conn (named b remote) c))
                 (doseq [[b {:keys [to]}] moves] (ops/move-branch! conn b to))
                 (history/normalize-hidden! conn)))
             (get-in repo [:author :user/name]))))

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
                 (when (contains? (:immutable repo) b) (history/keep-decisions! repo b now to))
                 (ops/move-branch! conn b to))
               (history/normalize-hidden! conn)
               moves)
             (get-in repo [:author :user/name]))))
