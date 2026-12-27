(ns robertluo.clodolt.exchange
  "Commits between databases, as a server gives and takes them (docs/api.md,
  Commits). A commit is the same on every machine, its id a hash of what it
  says; what goes over the wire is that and a pack, what its code changes
  from its first parent. Whoever receives one checks it against its id.
  `robertluo.clodolt.remote` is the other end: clone, fetch and push."
  (:require [clojure.string :as str]
            [robertluo.clodolt.changes :as changes]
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
                    (fn [v]
                      (when-not pack (throw (ex-info (str "Commit " id " comes without its code") {:type :invalid-mutation})))
                      (store/unpacked v (history/snapshot-of (assoc repo :conn v) (first parents)) pack code))))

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
