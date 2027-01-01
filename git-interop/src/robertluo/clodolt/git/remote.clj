(ns robertluo.clodolt.git.remote
  "A project's remote that is a Git repository (docs/git.md): `start` says
  which of its commits is which change here, `fetch` brings those after it,
  and `send-out` takes there what the branches named for that have here. What
  becomes what is `robertluo.clodolt.git.commits`'; here git is run, and the
  project written to.

  The repository is fetched into a bare one beside the databases, which is a
  cache: it may be thrown away."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.git.commits :as commits])
  (:import (java.io BufferedInputStream ByteArrayInputStream File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)
           (java.util.concurrent Executors ThreadFactory TimeUnit)))

(defn- refuse [& s] (throw (ex-info (apply str s) {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; Git

(def ^:private env
  "Git as it runs here: it never asks, and goes nowhere but by these."
  {"GIT_TERMINAL_PROMPT" "0" "GIT_SSH_COMMAND" "ssh -oBatchMode=yes -oConnectTimeout=20 -oServerAliveInterval=15" "GIT_ALLOW_PROTOCOL" "https:ssh:file"})

(defn- git-in
  "What git answers to `args` in repository `dir`, `opts` being those of
  `shell/sh`, but :env, which is added to what is there."
  [dir args opts]
  (let [{more :env :as opts} (apply hash-map opts)
        {:keys [exit out err]} (apply shell/sh (concat ["git" "--git-dir" (str dir) "-c" "http.lowSpeedLimit=1000" "-c" "http.lowSpeedTime=30"] args
                                                       [:env (merge (into {} (System/getenv)) env more)] (mapcat identity (dissoc opts :env))))]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (first args) ": " (str/trim err)) {:type :git})))
    out))

(defn- git [dir & args] (git-in dir args []))

(defn- repository "Where the repository kept of remote `remote` of project `db` is." [db remote]
  (io/file (clodolt/data-directory) ".git-remotes" (:db db) (str remote ".git")))

(defn- standings-of [db remote]
  (:remote/branches (some #(when (= remote (:remote/name %)) %) ('rs (clodolt/pull db '{:remotes ?rs})))))

(defn- there-seen "Where the branches of `remote` were when last seen: {branch commit}." [db remote]
  (into {} (for [{:branch/keys [name there]} (standings-of db remote) :when there] [name there])))

(defn- mirror
  "The repository kept of remote `remote` of project `db`, with the branches
  that `url` has now."
  [db remote {:keys [url]}]
  (let [dir (repository db remote)]
    (when-not (.isDirectory dir)
      (io/make-parents dir)
      (git dir "init" "-q" "--bare"))
    (git dir "fetch" "-q" "--no-tags" "--prune" "--no-write-fetch-head" "--" url "+refs/heads/*:refs/heads/*")
    dir))

(defn- there-of
  "`commits/followed` of remote `told`, whose repository is kept at `repo`."
  [repo {:keys [branches out]}]
  (commits/followed branches out (commits/heads (git repo "for-each-ref" "--format=%(objectname) %(refname)" "refs/heads"))))

(defn- sha-of [repo rev] (str/trim (git repo "rev-parse" "--verify" "--quiet" "--end-of-options" (str rev "^{commit}"))))

(defn- blobs
  "The contents of `shas` in `repo`, in their order."
  [repo shas]
  (let [out (git-in repo ["cat-file" "--batch"] [:in (str (str/join "\n" shas) "\n") :out-enc :bytes])
        in (BufferedInputStream. (ByteArrayInputStream. out))
        line #(loop [s (StringBuilder.)] (let [c (.read in)] (if (#{-1 10} c) (str s) (recur (.append s (char c))))))]
    (mapv (fn [_] (let [size (parse-long (peek (str/split (line) #" "))), content (.readNBytes in (int size))] (.read in) content)) shas)))

;; ---------------------------------------------------------------------------
;; A folder of its own, showing one commit after the other

(defn- remove-file! [^File root path]
  (loop [f (io/file root path)]
    (when (and (not= f root) (.delete f)) (recur (.getParentFile f)))))

(defn- show!
  "Makes folder `root`, which shows `was`, show tree `now` of `repo`. Answers
  `now`."
  [repo root was now]
  (let [{:keys [remove write]} (commits/steps was now)]
    (run! (partial remove-file! root) remove)
    (run! (fn [[[path {:keys [executable?]}] content]]
            (let [f (io/file root path)]
              (io/make-parents f)
              (io/copy ^bytes content f)
              (.setExecutable f executable?)))
          (map vector write (when (seq write) (blobs repo (map (comp :blob val) write)))))
    now))

(defn- delete-all! [^File f]
  (when (.isDirectory f) (run! delete-all! (.listFiles f)))
  (.delete f))

(defn- lines "`xs` as what git reads, one a line." [xs] [:in (str (str/join "\n" xs) "\n")])

(defn- known-in
  "What of the branches `there`, {branch sha}, is here: {:at {sha commit}
  :above {sha [parent]}}, `told` noting where it starts and what was sent, and
  `made` as `clodolt/first-commits`. A commit noted that the repository has no
  more is no hindrance."
  [repo {:keys [starts sent]} made there]
  (let [listed (if (seq there)
                 (commits/lineage (git-in repo ["rev-list" "--ignore-missing" "--parents" "--stdin"] (lines (concat (vals there) (map #(str "^" %) (keys starts))))))
                 [])]
    {:above (into {} listed)
     :at (into (merge starts sent) (for [[sha] listed, :let [c (made (commits/change-id sha))] :when c] [sha c]))}))

(defn- trees-of "The trees of `shas` in `repo`: {tree sha}." [repo shas]
  (if (seq shas)
    (commits/trees shas (git-in repo ["cat-file" "--batch-check=%(objectname)"] (lines (map #(str % "^{tree}") shas))))
    {}))

(defn- with-folder
  "`(f show)`, `show` answering the value of a folder that holds what commit
  `sha` of `repo` does, gone afterwards."
  [{:keys [formats]} repo f]
  (let [root (.toFile (Files/createTempDirectory "clodolt-git" (make-array FileAttribute 0)))
        shown (atom {})]
    (try
      (f (fn [sha]
           (let [tree (commits/tree (git repo "ls-tree" "-r" "-z" "--full-tree" sha))]
             (swap! shown #(show! repo root % tree))
             (clodolt/db (clodolt/connect {:directory (str root) :formats (vals formats) :folder {:files (constantly (keys tree))}})))))
      (finally (delete-all! root)))))

;; ---------------------------------------------------------------------------
;; Ours

(defn- bring
  "Commit `c`, as `commits/brought` gives it, stored in the project at `conn`.
  `known` holds what is known of its libraries, from one commit to the next."
  [conn show known {:keys [sha like] :as c}]
  (try
    (let [{:keys [tx-data commit differing report] :as made} (clodolt/commit-of (clodolt/db conn) (when-not like (show sha)) (assoc c :was @known))]
      (swap! known #(:known made %))
      (if (seq differing)
        {:stop (str "What would be here does not say what Git's files do: " (str/join ", " (take 5 differing)))}
        (do (clodolt/transact conn tx-data) {:commit commit :unread (:libraries-unread report)})))
    (catch clojure.lang.ExceptionInfo e
      (if (= :unreadable (:type (ex-data e))) {:unreadable (ex-message e)} {:stop (ex-message e)}))))

(defn- remote-now
  "The remotes of project `db`, when `remote` is still as it `was`: nil, one
  that was not there."
  [db remote was]
  (let [known (clodolt/remotes db)]
    (when (not= was (known remote)) (refuse "Remote " remote " was changed meanwhile"))
    known))

(defn- as-told
  "The effects that have `remote`, among those `known`, as `told`: none when
  it is."
  [conn known remote told]
  (when (not= told (known remote))
    [[:project {:project/name (:name conn)} {:project/remotes (assoc known remote told)}]]))

(defn- ^:impure noted
  "Notes in the project at `conn` that remote `remote`, which `was` so, has
  its branches at `tips`, and is as `(told report)` says, of
  `clodolt/incoming`'s report, the answer."
  [conn remote was told tips]
  (let [db (clodolt/db conn)
        known (remote-now db remote was)
        {:keys [tx-data report]} (clodolt/incoming db {:tips tips} {:remote remote})]
    (clodolt/transact conn (into (vec (as-told conn known remote (told report))) tx-data))
    report))

(defn- ^:impure answering
  "`mirror` of remote `remote`, `told`: {:repo :told}. That it does not answer
  is noted, and that it does again."
  [conn db remote told]
  (let [note (fn [now] (clodolt/transact conn (vec (as-told conn (remote-now (clodolt/db conn) remote told) remote now))) now)]
    (try
      {:repo (mirror db remote told) :told (note (dissoc told :away))}
      (catch clojure.lang.ExceptionInfo e
        (when (= :git (:type (ex-data e))) (note (commits/away told (ex-message e) (java.util.Date.))))
        (throw e)))))

(defn start
  "Makes the Git repository at `url` remote `remote` of the project at `conn`:
  its commit `git-commit` is the change at `rev` (\"main\"), and what comes
  after it is for `fetch` to bring, of every branch there, or of those in the
  set `branches`. Refused when the two do not say the same. Where branch `rev`
  holds no code yet, the commit is brought as what it starts with. Answers
  `clodolt/incoming`'s report."
  [conn remote {:keys [url git-commit rev branches] :or {rev "main"}}]
  (let [db (clodolt/db conn)
        _ (when (get (clodolt/remotes db) remote) (refuse "There is a remote " remote " already"))
        told (cond-> {:kind :git :url url :project (commits/project-of url)} branches (assoc :branches (set branches)))
        ;; refused here when it is no URL to run git on
        _ (clodolt/with db [[:project {:project/name (:name conn)} {:project/remotes {remote told}}]])
        repo (mirror db remote told)
        sha (sha-of repo git-commit)
        {:change/keys [id commit]} (clodolt/change db rev)
        [about] (commits/told (git repo "log" "-z" "-1" commits/log-format sha "--"))
        made (with-folder db repo
               (fn [show] (clodolt/commit-of db (show sha) (assoc about :change (commits/change-id sha) :parents [commit]))))
        bare? (empty? (clodolt/files db rev))]
    (when (seq (:differing made))
      (refuse "What Git's " (commits/short-sha sha) " says cannot be held here: " (str/join ", " (take 5 (:differing made)))))
    (when-not (or bare? (:same? made))
      (refuse "Git's " (commits/short-sha sha) " does not say what change " (subs id 0 12) " says: " (pr-str (:units (:report made)))))
    (when bare?
      (clodolt/transact conn (:tx-data made))
      ;; it moves as one that follows does; where that branch is there is told next
      (clodolt/transact conn (clodolt/incoming (clodolt/db conn) {:tips {rev (:commit made)}} {:remote remote})))
    (let [here (if bare? (:commit made) commit)]
      (noted conn remote nil (constantly (assoc told :starts {sha here}))
             (if (contains? (:there (there-of repo told)) rev) {rev here} {})))))

(defn fetch
  "Brings the project at `conn` what its remote `remote`, a Git repository,
  has and it has not, of the branches it is for: each commit as one change, and
  where the branches are, `main@github` say. A local branch moves along when
  nothing was added to it here; one that is not here is not made. Answers
  `clodolt/incoming`'s report, `:commits` being how many were brought, with

  - `:passed`, {sha why}, those that do not read and that a later one stands for;
  - `:failing`, by branch, what could not be brought: {:commit :why :since}, and
    `:stopped?`, whether any was for no fault of the commit's own;
  - `:left`, {branch why}, the branches that cannot be followed;
  - `:withdrawn`, those deleted there that went out from here: they do no more;
  - `:unread`, the libraries that could not be told.

  `due?` is asked first, of the remote and where its branches are there,
  {branch sha}: when it says no, nothing is done, and the answer is nil."
  [conn remote & {:keys [due?] :or {due? (constantly true)}}]
  (let [db (clodolt/db conn)
        was (get (clodolt/remotes db) remote)
        _ (when-not (= :git (:kind was)) (refuse "No remote " remote " that is a Git repository"))
        {:keys [repo told]} (answering conn db remote was)
        {:keys [there left]} (there-of repo told)]
    (when (due? told there)
      (let [{:keys [at above]} (known-in repo told (clodolt/first-commits db) there)
            new (if (seq there)
                  (commits/told (git-in repo ["log" "-z" "--ignore-missing" "--topo-order" "--reverse" commits/log-format "--stdin"]
                                        (lines (concat (vals there) (map #(str "^" %) (keys at))))))
                  [])
            {:keys [passed stopped unread] :as r} (with-folder db repo (fn [show] (commits/brought (partial bring conn show (atom nil)) at above
                                                                                                            (if (seq new) (update-vals (trees-of repo (keys at)) at) {}) new)))
            failing (commits/failing r there (:failing told {}) (java.util.Date.))
            tips (commits/tips r above there)
            left (merge left (commits/older tips there failing))
            gone (commits/withdrawn (:out told) (there-seen db remote) there)
            report (noted conn remote told
                          #(commits/without-out (commits/seen told failing left (:branches %) (set (keys there)) (java.util.Date.)) gone) tips)]
        (assoc report :commits (- (count (:at r)) (count at)) :passed passed :failing failing :stopped? (boolean (seq stopped))
               :left left :withdrawn gone :unread unread)))))

;; ---------------------------------------------------------------------------
;; Out

(defn- made-git!
  "Commit `c`, as `clodolt/unsent` has it, made one of `repo`, on those its
  parents are in `at`, {commit sha}: {:sha}, or {:why} it cannot be. Its tree
  is that of its first parent with what it changes, and is read again to see
  that it says what the commit does. `known` is as `bring` has it."
  [db repo show known at {:keys [commit parents] :as c}]
  (let [[base & more :as shas] (mapv at parents)
        ;; the first is shown last, and is what the folder holds then
        others (mapv (comp :files show) more)
        d (show base)
        {:keys [write] :as laid} (clodolt/laid-out db d commit {:others others :was @known})
        index (str (io/file repo (str "clodolt-index-" (random-uuid))))
        in-index (fn [args & opts] (git-in repo args (into [:env {"GIT_INDEX_FILE" index}] opts)))
        blob (fn [{:keys [text content]}] (str/trim (git-in repo ["hash-object" "-w" "--stdin"] [:in (or text content)])))
        was (commits/tree (git repo "ls-tree" "-r" "-z" "--full-tree" base))
        tree (try
               (in-index ["read-tree" base])
               (in-index ["update-index" "-z" "--index-info"] :in
                         (commits/index-info was (update-vals write #(some-> % blob)) (into {} (for [[p f] write :when (:content f)] [p (:executable? f)]))))
               (str/trim (in-index ["write-tree"]))
               (finally (io/delete-file index true)))
        sha (str/trim (git-in repo ["hash-object" "-t" "commit" "-w" "--stdin"] [:in (commits/commit-text c tree shas)]))
        {:keys [differing] :as read} (clodolt/differing db (show sha) commit {:was (:known laid)})]
    (reset! known (:known read))
    (if (seq differing)
      {:why (str "Git's files would not say what it does: " (str/join ", " (take 5 differing)))}
      {:sha sha})))

(defn- sent-to
  "Where `repo`'s branches are, and what of it is here, for what is to go
  out."
  [db repo told]
  (let [{:keys [there]} (there-of repo told)
        {:keys [at]} (known-in repo told (clodolt/first-commits db) there)]
    (into {} (map (fn [[sha c]] [c sha])) at)))

(defn- ^:impure send-branch!
  "Takes what `branch` has here to remote `remote` of the project at `conn`,
  told as `told`: {:told :sent :held}, how it is told then. That a commit
  there is one here is noted before it goes: cut short after, it would come
  back as another's."
  [conn repo remote told branch]
  (let [db (clodolt/db conn)
        at (sent-to db repo told)
        cs (clodolt/unsent db branch (keys at))
        {made :at whys :whys} (with-folder db repo
                                (fn [show] (commits/made (partial made-git! db repo show (atom nil)) at (:send (commits/sendable at cs)))))
        {:keys [send held]} (commits/sendable at (map #(merge % (whys (:commit %))) cs))]
    (if-let [{:keys [commit change]} (peek send)]
      (let [sha (made commit)
            note (fn [was now] (clodolt/transact conn (vec (as-told conn (remote-now (clodolt/db conn) remote was) remote now))) now)
            noted-first (note told (update told :sent (fnil into {}) (map (juxt (comp made :commit) :commit)) send))
            why (try (git repo "push" "-q" "--no-verify" "--" (:url told) (str sha ":refs/heads/" branch)) nil
                     (catch clojure.lang.ExceptionInfo e (ex-message e)))]
        (if why
          {:told (note noted-first told) :held {:change change :why why}}
          (do (noted conn remote noted-first (constantly noted-first) (assoc (there-seen (clodolt/db conn) remote) branch commit))
              {:told noted-first :held held :sent {:branch branch :commits (count send) :to sha}})))
      {:told told :held held})))

(defn send-out
  "Takes to remote `remote` of the project at `conn`, a Git repository, what
  its branches that go out (`:out`) have here and not there, as it was when
  last fetched from: each change one commit, its tree that of its parent with
  what the change edits, and its author's name and email. Forward only: what
  Git refuses is told. Answers {:sent [{:branch :commits :to}] :unsent {branch
  {:change :why :since}}}, or nil when there is nothing to send, or
  `sending?`, asked of what there is, says no."
  [conn remote & {:keys [sending?] :or {sending? seq}}]
  (let [db (clodolt/db conn)
        {:keys [kind] :as was} (get (clodolt/remotes db) remote)
        _ (when-not (= :git kind) (refuse "No remote " remote " that is a Git repository"))
        standings (standings-of db remote)
        branches (commits/to-send was standings)
        what (filterv (comp (set branches) :branch/name) standings)]
    (when (or (sending? what) (and (empty? what) (:unsent was)))
      (let [repo (when (seq branches) (repository db remote))
            {:keys [told sent held]} (reduce (fn [r b]
                                               (let [{:keys [told sent held]} (send-branch! conn repo remote (:told r) b)]
                                                 (cond-> (assoc r :told told) sent (update :sent conj sent) held (assoc-in [:held b] held))))
                                             {:told was :sent [] :held {}} branches)
            unsent (commits/unsent held (:unsent was) (java.util.Date.))]
        (clodolt/transact conn (vec (as-told conn (remote-now (clodolt/db conn) remote told) remote
                                             (cond-> (dissoc told :unsent) (seq unsent) (assoc :unsent unsent)))))
        {:sent sent :unsent unsent}))))

(defn would-go
  "What would go out first if `branches` of the project at `conn` were named
  for it, of its remote `remote`, a Git repository: {branch {:commits n
  :people [[name email n]] :held}}, `:held` being the change that stays, and
  why. A branch that is not here has nil."
  [conn remote branches]
  (let [db (clodolt/db conn)
        told (get (clodolt/remotes db) remote)
        _ (when-not (= :git (:kind told)) (refuse "No remote " remote " that is a Git repository"))
        at (sent-to db (mirror db remote told) (dissoc told :branches))]
    (into {} (for [b branches, :let [cs (clodolt/unsent db b (keys at)), {:keys [send held]} (commits/sendable at cs)]]
               [b (when cs {:commits (count send) :people (commits/who-goes send) :held held})]))))

;; ---------------------------------------------------------------------------
;; In the background

(defn- ^:impure look!
  "One look at remote `remote` of the project at `conn`. Answers what is so
  after it, `was` being what was before: `commits/due?`'s, with the last
  :answer."
  [conn remote tell again-ms was]
  (let [asked (atom nil), now (System/currentTimeMillis)
        answer (fetch conn remote :due? (fn [told there]
                                          (reset! asked {:told told :there there :at now})
                                          (commits/due? was told there now again-ms)))]
    (when (and answer (commits/news? (:answer was) answer)) (tell answer))
    (merge was (when answer (assoc @asked :stopped? (:stopped? answer) :answer answer)))))

(defn- ^:impure send!
  "Sends what is to go to remote `remote`, after a look at it. As `look!`,
  what was last sent being :sending."
  [conn remote tell again-ms {was :sending :as looked}]
  (let [asked (atom nil), now (System/currentTimeMillis)
        answer (send-out conn remote :sending? (fn [what] (reset! asked what) (commits/sending? was what now again-ms)))]
    (when (and answer (commits/sent-news? (:answer was) answer)) (tell answer))
    (cond-> looked answer (assoc :sending {:what @asked :held? (boolean (seq (:unsent answer))) :at now :answer answer}))))

(defn- ^:impure attempt!
  "Calls `f`. What it fails by is told, once, not each time it is tried:
  `failed`, an atom, has it by `k`, what `f` is about."
  [failed k tell f]
  (try
    (f)
    (swap! failed dissoc k)
    (catch Exception e
      (let [message (or (ex-message e) (str (class e)))]
        (when (not= message (@failed k)) (tell {:failed message}))
        (swap! failed assoc k message)))))

(defn- ^:impure look-at-all!
  "One look at each remote that is a Git repository of the projects of
  `server`. One that fails is no hindrance to the others."
  [server tell again-ms looks failed]
  (attempt! failed :server tell
            (fn []
              (doseq [project (clodolt/project-names server) :let [say #(tell (assoc % :project project))]]
                (attempt! failed project say
                          (fn []
                            (let [conn (clodolt/connect {:registry server :project project :user (:author server)})]
                              (doseq [[remote {:keys [kind]}] (clodolt/remotes (clodolt/db conn)) :when (= :git kind)
                                      :let [k [project remote], say #(say (assoc % :remote remote))]]
                                (attempt! failed k say #(swap! looks assoc k (send! conn remote say again-ms (look! conn remote say again-ms (@looks k)))))))))))))

(defn keep-up
  "Fetches for the projects of `server`, a connection to one here, from their
  remotes that are Git repositories, from now on, each `:every-ms` (a minute),
  one after the other. What stopped for no fault of a commit's own is tried
  again after `:again-ms` (an hour), or when there is something new. Then what
  the branches that go out have is sent. `:tell` is called with what is new:
  `fetch`'s answer, `send-out`'s, or {:failed message}, with the
  :project and :remote it is about. Answers a function that ends it."
  [server {:keys [every-ms again-ms tell] :or {every-ms 60000 again-ms 3600000 tell (constantly nil)}}]
  (let [looks (atom {}), failed (atom {})
        timer (Executors/newSingleThreadScheduledExecutor
               (reify ThreadFactory (newThread [_ r] (doto (Thread. r "clodolt-git") (.setDaemon true)))))
        look #(look-at-all! server tell again-ms looks failed)]
    (.scheduleWithFixedDelay timer look (long every-ms) (long every-ms) TimeUnit/MILLISECONDS)
    (fn [] (.shutdown timer) (.awaitTermination timer 60 TimeUnit/SECONDS) nil)))
