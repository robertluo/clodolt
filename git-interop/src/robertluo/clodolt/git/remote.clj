(ns robertluo.clodolt.git.remote
  "A project's remote that is a Git repository (docs/git.md): `start` says
  which of its commits is which change here, `fetch` brings those after it.
  What becomes what is `robertluo.clodolt.git.commits`'; here git is run, and
  the project written to.

  The repository is fetched into a bare one beside the databases, which is a
  cache: it may be thrown away."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.git.commits :as commits])
  (:import (java.io BufferedInputStream ByteArrayInputStream File)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- refuse [& s] (throw (ex-info (apply str s) {:type :invalid-mutation})))

;; ---------------------------------------------------------------------------
;; Git

(def ^:private env
  "Git as it runs here: it never asks, and goes nowhere but by these."
  {"GIT_TERMINAL_PROMPT" "0" "GIT_SSH_COMMAND" "ssh -oBatchMode=yes" "GIT_ALLOW_PROTOCOL" "https:ssh:file"})

(defn- git-in
  "What git answers to `args` in repository `dir`, `opts` being those of
  `shell/sh`."
  [dir args opts]
  (let [{:keys [exit out err]} (apply shell/sh (concat ["git" "--git-dir" (str dir) "-c" "http.lowSpeedLimit=1000" "-c" "http.lowSpeedTime=30"] args
                                                       [:env (merge (into {} (System/getenv)) env)] opts))]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (first args) ": " (str/trim err)) {:type :git})))
    out))

(defn- git [dir & args] (git-in dir args []))

(defn- mirror
  "The repository kept of remote `remote` of project `db`, with what the
  branches `in` of `url` have now."
  [db remote {:keys [url in]}]
  (let [dir (io/file (clodolt/data-directory) ".git-remotes" (:db db) (str remote ".git"))]
    (when-not (.isDirectory dir)
      (io/make-parents dir)
      (git dir "init" "-q" "--bare"))
    (apply git dir "fetch" "-q" "--no-tags" "--no-write-fetch-head" "--" url (for [b in] (str "+refs/heads/" b ":refs/heads/" b)))
    dir))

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
  [conn show known {:keys [sha] :as c}]
  (try
    (let [{:keys [tx-data commit differing] :as made} (clodolt/commit-of (clodolt/db conn) (show sha) (assoc c :was @known))]
      (reset! known (:known made))
      (if (seq differing)
        {:stop (str "What would be here does not say what Git's files do: " (str/join ", " (take 5 differing)))}
        (do (clodolt/transact conn tx-data) {:commit commit})))
    (catch clojure.lang.ExceptionInfo e
      (if (= :unreadable (:type (ex-data e))) {:unreadable (ex-message e)} {:stop (ex-message e)}))))

(defn- noted
  "Notes in the project at `conn` that remote `remote`, `told`, has its
  branches at `tips`. Answers `clodolt/incoming`'s report."
  [conn remote told tips]
  (let [db (clodolt/db conn)
        known (clodolt/remotes db)
        {:keys [tx-data report]} (clodolt/incoming db {:tips tips} {:remote remote})]
    (clodolt/transact conn (cond->> tx-data
                             (not= told (known remote)) (into [[:project {:project/name (:name conn)} {:project/remotes (assoc known remote told)}]])))
    report))

(defn start
  "Makes the Git repository at `url` remote `remote` of the project at `conn`:
  its commit `git-commit` is the change at `rev` (\"main\"), and what comes
  after it on `branch` (\"main\") is for `fetch` to bring. Refused when the
  two do not say the same. Where `rev` holds no code yet, the commit is
  brought as what the project starts with. Answers `clodolt/incoming`'s
  report."
  [conn remote {:keys [url git-commit rev branch] :or {rev "main" branch "main"}}]
  (let [db (clodolt/db conn)
        _ (when (get (clodolt/remotes db) remote) (refuse "There is a remote " remote " already"))
        told {:kind :git :url url :project (commits/project-of url) :in [branch]}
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
    (when bare? (clodolt/transact conn (:tx-data made)))
    (let [here (if bare? (:commit made) commit)]
      (noted conn remote (assoc told :starts {sha here}) {branch here}))))

(defn fetch
  "Brings the project at `conn` what its remote `remote`, a Git repository,
  has and it has not: each commit as one change, and where the branches are,
  `main@github` say. A local branch moves along when nothing was added to it
  here. Answers `clodolt/incoming`'s report, `:commits` being how many were
  brought, with `:passed`, {sha why}, those that do not read and that a later
  one stands for, and `:failing`, by branch, what could not be brought:
  {:commit :why :since}."
  [conn remote]
  (let [db (clodolt/db conn)
        {:keys [in starts] :as told} (get (clodolt/remotes db) remote)
        _ (when-not (= :git (:kind told)) (refuse "No remote " remote " that is a Git repository"))
        repo (mirror db remote told)
        there (into {} (for [b in] [b (sha-of repo (str "refs/heads/" b))]))
        listed (commits/lineage (apply git repo "rev-list" "--parents" (concat (vals there) ["--not"] (keys starts) ["--"])))
        above (into {} listed)
        made (clodolt/first-commits db)
        at (into starts (for [[sha] listed, :let [c (made (commits/change-id sha))] :when c] [sha c]))
        new (commits/told (git-in repo ["log" "-z" "--topo-order" "--reverse" commits/log-format "--stdin"]
                                  [:in (str (str/join "\n" (concat (vals there) (map #(str "^" %) (keys at)))) "\n")]))
        {:keys [passed] :as r} (with-folder db repo (fn [show] (commits/brought (partial bring conn show (atom nil)) at above new)))
        failing (commits/failing r there (:failing told {}) (java.util.Date.))
        seen (commits/tips r above there)
        report (noted conn remote (cond-> (dissoc told :failing) (seq failing) (assoc :failing failing)) seen)]
    (assoc report :commits (- (count (:at r)) (count at)) :passed passed :failing failing)))
