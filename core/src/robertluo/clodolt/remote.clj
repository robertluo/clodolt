(ns robertluo.clodolt.remote
  "Projects on other machines: clone, fetch and push, against the API
  another CloDolt serves (`robertluo.clodolt.exchange` is that end).

  A remote has a name, `origin` by convention, and is a project at a URL.
  Where its branches were when last seen is kept as branches here, named
  `main@origin`, which only `fetch!` and `push!` move. What they reach
  others have, so it is immutable. A push only moves a remote's branches
  forward: when both sides went on, fetch and merge first.

  Each function takes `opts`: `:remote`, its name (origin); `:headers`, the
  credentials its server takes, which are never stored; or `:pull`, how its
  API is reached (as `working-copy` takes it), in place of its URL."
  (:require [clojure.string :as str]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.history :as history]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.working-copy :as working-copy]))

(defn- refuse [msg] (throw (ex-info msg {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; Remotes

(defn remotes
  "The remotes of `repo`: {name {:url :project}}."
  [repo]
  (or (:remotes (ops/settings (:conn repo))) {}))

(defn- api-url
  "`url`, with the API's path when it names a server alone."
  [url]
  (let [uri (try (java.net.URI. url) (catch java.net.URISyntaxException _ nil))]
    (when-not (and uri (#{"http" "https"} (.getScheme uri)) (.getHost uri)) (refuse (str "Not a server's URL: " url)))
    (when (.getUserInfo uri) (refuse "Credentials do not belong in a remote's URL: it is stored"))
    (if (contains? #{"" "/"} (or (.getPath uri) "")) (str (str/replace url #"/$" "") "/api") url)))

(defn set-remote!
  "Names project `:project` at `:url` (a server, or its API) `remote`."
  [repo remote {:keys [url project]}]
  (when-not (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]*" (str remote)) (refuse (str "Not a remote's name: " (pr-str remote))))
  (let [r {:url (api-url url) :project project}]
    (ops/set-setting! (:conn repo) :remotes (assoc (remotes repo) remote r))
    r))

(defn- named [branch remote] (str branch "@" remote))

(defn- seen
  "Where the branches of `remote` were when last seen: {branch commit}."
  [repo remote]
  (into {} (for [[b h] (ops/heads (:conn repo)) :when (str/ends-with? b (str "@" remote))]
             [(subs b 0 (- (count b) (count remote) 1)) h])))

(defn- connection
  "[ask remote-name]: `ask` answers a pattern inside the remote's project."
  [repo {:keys [remote pull headers] :or {remote "origin"}}]
  (let [{:keys [url project]} (get (remotes repo) remote)]
    (when-not project (refuse (str "No remote " remote)))
    (let [pull (or pull (working-copy/remote url {:headers headers}))]
      [(fn [tree] (working-copy/ask pull (working-copy/in-project project tree))) remote])))

(defn- branches-of
  "The remote's own branches now: {branch commit}."
  [ask]
  (into {} (for [{:branch/keys [name commit]} ('bs (ask '{:branches ?bs})) :when (not (history/remote-branch? name))]
             [name commit])))

;; ---------------------------------------------------------------------------
;; Fetching

(def ^:private at-once "How many commits one request asks for." 16)

(defn- get-commits!
  "Stores what commit `tip` of the remote, on its `branch`, needs and is not
  here. Answers how many commits that was."
  [repo ask branch tip]
  (let [conn (:conn repo)
        have (distinct (for [[b h] (ops/heads conn) :when (not (history/hidden? b))] h))]
    (if (ops/commit conn tip)
      0
      (let [ids (->> ('cs (ask {:commits {{:branch/name branch :commit/since (vec have)} '?cs}}))
                     (map :commit/id) (remove #(ops/commit conn %)))]
        (doseq [part (partition-all at-once ids)
                :let [vars (into {} (map-indexed (fn [i id] [id (str "c" i)])) part)
                      got (ask {:commits (into {} (for [[id v] vars] [{:commit/id id} (symbol (str "?" v))]))})]
                id part]
          (exchange/receive! repo (or (got (symbol (vars id))) (refuse (str "The remote no longer has commit " id ": fetch again")))))
        (when-not (ops/commit conn tip) (refuse (str "The remote's " branch " moved meanwhile: fetch again")))
        (count ids)))))

(defn- followed
  "What a fetch does to local branch `b`, at `here`, when the remote's went
  from `was` to `there`: :same, :moved (to be), :ahead, :diverged, or
  :untracked when there is none."
  [repo b here was there]
  (let [above? (fn [x y] ((history/ancestors-of #(ops/commit (:conn repo) %) [y]) x))]
    (cond (nil? here) :untracked
          (= here there) :same
          (above? here there) :moved
          (above? there here) :ahead
          ;; rewritten there, and nothing of ours on it
          (and (= here was) (not (contains? (:immutable repo) b))) :moved
          :else :diverged)))

(defn fetch!
  "Gets what the remote's branches hold that is not here, and notes where
  they are, as one operation. A local branch of the same name moves along
  when nothing was added to it here. Answers {:commits n :branches
  [{:branch :commit :local}]}, `:local` what became of the local branch:
  :same, :moved, :ahead (of the remote), :diverged (merge `b@origin` into
  it), or :untracked (there is none)."
  ([repo] (fetch! repo {}))
  ([repo opts]
   (let [conn (:conn repo)
         [ask remote] (connection repo opts)
         there (branches-of ask)
         ;; stored as they come: a fetch cut short goes on where it was
         n (reduce + (for [[b h] (sort there)] (get-commits! repo ask b h)))]
     (ops/op! conn
              (fn [_] {:kind :fetch :description (str "Fetch from " remote)})
              (fn []
                (let [was (seen repo remote)
                      done (vec (for [[b h] (sort there)
                                      :let [x (followed repo b ((ops/heads conn) b) (was b) h)]]
                                  {:branch b :commit h :local x}))]
                  (doseq [b (keys was) :when (not (there b))] (ops/move-branch! conn (named b remote) nil))
                  (doseq [{:keys [branch commit local]} done]
                    (ops/move-branch! conn (named branch remote) commit)
                    (when (= :moved local) (ops/move-branch! conn branch commit)))
                  (history/normalize-hidden! conn)
                  {:commits n :branches done}))
              (get-in repo [:author :user/name])))))

;; ---------------------------------------------------------------------------
;; Pushing

(defn push!
  "Sends the remote what local `branches` ([\"main\"] by default) hold that
  it does not, then moves its branches of these names there, all or none. A
  branch it does not have is made. Refused when the remote's went on
  meanwhile (fetch, and merge, first), and for changes with open conflicts.
  Answers {:commits n :branches [{:branch :from :to}]}, those that moved."
  ([repo] (push! repo {}))
  ([repo {:keys [branches] :or {branches ["main"]} :as opts}]
   (let [conn (:conn repo)
         [ask remote] (connection repo opts)
         there (branches-of ask)
         commit #(ops/commit conn %)
         moves (into {} (for [b (distinct branches)
                              :let [_ (history/check-branch-name! b)
                                    to (or ((ops/heads conn) b) (refuse (str "No branch " b)))
                                    from (there b)]
                              :when (not= from to)]
                          (do (when (and from (not (commit from)))
                                (refuse (str "Branch " b " of " remote " has moved: fetch first")))
                              (when (and from (not ((history/ancestors-of commit [to]) from)))
                                (refuse (str "Branch " b " of " remote " holds what " b " here does not: fetch, and merge "
                                             (named b remote) " into it")))
                              [b {:from from :to to}])))
         cs (distinct (mapcat (fn [[_ {:keys [to]}]] (exchange/missing repo to (vals there))) moves))]
     (when-let [bad (first (filter #(store/conflicts? conn (:snapshot %)) cs))]
       (refuse (str "Change " (history/short-id (:change bad)) " holds open conflicts: resolve them before a push")))
     (when (seq moves)
       (doseq [c cs] (ask {:commits {nil (exchange/packed repo c)}}))
       (ask {:operations {nil {:op/kind :push :op/moves moves}}})
       (ops/op! conn
                (fn [_] {:kind :push :description (str "Push " (str/join ", " (sort (keys moves))) " to " remote)})
                (fn []
                  (doseq [[b {:keys [to]}] moves] (ops/move-branch! conn (named b remote) to))
                  (history/normalize-hidden! conn))
                (get-in repo [:author :user/name])))
     {:commits (count cs)
      :branches (vec (for [[b m] (sort moves)] (assoc m :branch b)))})))

;; ---------------------------------------------------------------------------
;; Cloning

(defn clone!
  "Makes `repo`, which must hold no change yet, a clone of project
  `:project` at `:url`: its remote `origin`, fetched. Answers `fetch!`'s
  answer."
  [repo {:keys [url project] :as opts}]
  (when (or (seq (remotes repo)) (some #(seq (:parents %)) (vals (history/commits (:conn repo)))))
    (refuse (str "Database " (:db repo) " is in use: a clone needs a new one")))
  (set-remote! repo "origin" {:url url :project project})
  (try (fetch! repo (assoc opts :remote "origin"))
       (catch Throwable t
         ;; as it was: it can be cloned into again
         (ops/set-setting! (:conn repo) :remotes nil)
         (throw t))))

(defn clone-to-database!
  "`clone!` into new database `dbname`, dropped again if it fails."
  [open dbname opts]
  (let [new? (not (db/exists? dbname))
        repo (open dbname)]
    (try (clone! repo opts)
         (catch Throwable t (when new? (db/drop! dbname)) (throw t)))))
