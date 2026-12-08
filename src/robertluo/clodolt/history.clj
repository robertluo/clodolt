(ns robertluo.clodolt.history
  "Changes and their commits, as in jj (see docs/data-model.md, Changes and
  rewriting). A change keeps its id, a `Change-Id:` line in its commit
  message, while its commit is rewritten; rewriting a commit rebases every
  commit some branch reaches that descends from it, and moves the branches
  along. A change no named branch reaches is kept by a hidden branch,
  `clodolt/change/<id>`. Commits a protected branch (`main` by default) or a
  remote branch reaches cannot be rewritten."
  (:require [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [robertluo.clodolt.db :as db]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.store :as store]))

(defn- q [ds sql-params]
  (jdbc/execute! ds sql-params {:builder-fn rs/as-unqualified-lower-maps}))

;; ---------------------------------------------------------------------------
;; Change ids

(def ^:private digits
  "As jj: hex digits written z..k, so a change id never reads as a commit hash."
  "zyxwvutsrqponmlk")

(defn new-change-id []
  (let [bs (byte-array 16)]
    (.nextBytes (java.security.SecureRandom.) bs)
    (apply str (mapcat (fn [b] [(nth digits (bit-and (bit-shift-right b 4) 15)) (nth digits (bit-and b 15))]) bs))))

(defn- derived-change-id
  "The change id of a commit made without one (outside CloDolt)."
  [commit]
  (apply str (map #(nth digits (mod (Character/digit (char %) 32) 16)) commit)))

(def ^:private trailer #"(?:\A|\n+)Change-Id: ([k-z]+)\s*\z")

(defn parse-message
  "A commit message as {:description :change}, :change nil when it has none."
  [msg]
  (let [m (re-matcher trailer (str msg))]
    (if (.find m)
      {:description (str/trimr (subs msg 0 (.start m))) :change (.group m 1)}
      {:description (str/trimr (str msg)) :change nil})))

(defn message [description change]
  (if (str/blank? description)
    (str "Change-Id: " change)
    (str (str/trimr description) "\n\nChange-Id: " change)))

(defn short-id [id] (subs (str id) 0 (min 12 (count (str id)))))

;; ---------------------------------------------------------------------------
;; Branches and commits

(def ^:private hidden-prefix "clodolt/change/")
(defn hidden? [branch] (str/starts-with? branch hidden-prefix))
(defn- hidden-name [change] (str hidden-prefix change))

(defn commits
  "Every commit some branch reaches: {hash {:commit :parents :change
  :description :author :email :date}}."
  [root]
  (let [bs (keys (ops/heads root))]
    (if (empty? bs)
      {}
      (into {} (for [r (q root (into [(str "SELECT commit_hash, committer, email, date, message, parents FROM dolt_log("
                                           (str/join ", " (repeat (count bs) "?")) ", '--parents')")]
                                     bs))
                     :let [h (:commit_hash r)
                           {:keys [description change]} (parse-message (:message r))]]
                 [h {:commit h
                     :parents (if (str/blank? (:parents r)) [] (mapv str/trim (str/split (:parents r) #",")))
                     :change (or change (derived-change-id h))
                     :description description
                     :author (:committer r) :email (:email r) :date (:date r)}])))))

(defn- ancestors-of
  "The commits of `dag` reachable from `hs`, `hs` included."
  [dag hs]
  (loop [todo (vec hs), seen #{}]
    (if-let [[c & more] (seq todo)]
      (if (seen c)
        (recur (vec more) seen)
        (recur (into (vec more) (:parents (dag c))) (conj seen c)))
      seen)))

(defn- children [dag]
  (reduce (fn [m {:keys [commit parents]}] (reduce #(update %1 %2 (fnil conj #{}) commit) m parents))
          {} (vals dag)))

(defn- descendants-of
  "The commits of `dag` descending from `c`, `c` included."
  [kids c]
  (loop [todo [c], seen #{}]
    (if-let [[x & more] (seq todo)]
      (recur (into (vec more) (remove seen (kids x))) (conj seen x))
      seen)))

(defn- topo
  "Commits `cs` of `dag`, parents before children."
  [dag cs]
  (let [cs (set cs), out (volatile! []), seen (volatile! #{})]
    (letfn [(visit [c]
              (when (and (cs c) (not (@seen c)))
                (vswap! seen conj c)
                (run! visit (:parents (dag c)))
                (vswap! out conj c)))]
      (run! visit (sort cs)))
    @out))

(defn immutable
  "The commits that cannot be rewritten: those a protected or a remote branch
  reaches, and root commits."
  [repo dag]
  (let [root (:ds repo)
        hs (ops/heads root)
        tips (concat (keep hs (:immutable repo))
                     (map :hash (q root ["SELECT hash FROM dolt_remote_branches"])))]
    (into (set (keep (fn [[h c]] (when (empty? (:parents c)) h)) dag))
          (when (seq tips)
            (map :commit_hash (q root (into [(str "SELECT commit_hash FROM dolt_log("
                                                  (str/join ", " (repeat (count tips) "?")) ")")]
                                            tips)))))))

(defn resolve-rev
  "The commit `rev` names: a branch, a change id (or a prefix of one) or a
  commit hash (or a prefix of one)."
  [repo dag rev]
  (let [hs (ops/heads (:ds repo))
        by-change (when (re-matches #"[k-z]+" rev)
                    (group-by :change (filter #(str/starts-with? (:change %) rev) (vals dag))))
        by-hash (filter #(str/starts-with? % rev) (keys dag))]
    (cond
      (hs rev) (hs rev)
      (= 1 (count by-change)) (let [[[change cs]] (seq by-change)]
                                (if (= 1 (count cs))
                                  (:commit (first cs))
                                  (throw (ex-info (str "Change " change " is divergent: " (count cs) " commits")
                                                  {:commits (mapv :commit cs)}))))
      (> (count by-change) 1) (throw (ex-info (str "Change id " rev " is ambiguous") {}))
      (= 1 (count by-hash)) (first by-hash)
      (> (count by-hash) 1) (throw (ex-info (str "Commit " rev " is ambiguous") {}))
      :else (throw (ex-info (str "No branch, change or commit " rev) {:rev rev})))))

;; ---------------------------------------------------------------------------
;; Content

(def ^:private cache (atom {}))

(defn graph-at
  "The graph at commit `c` of `repo` (none for a commit before the schema)."
  [repo c]
  (let [k [(:db repo) c]]
    (or (@cache k)
        (let [g (try (store/load-graph (db/datasource (str (:db repo) "/" c)))
                     (catch java.sql.SQLException e
                       (if (re-find #"(?i)table not found" (str (ex-message e))) {} (throw e))))]
          (swap! cache #(assoc (if (> (count %) 8) {} %) k g))
          g))))

(defn- seeded-ids
  "A source of ids that is the same for the same `seed`: merging the same
  commits twice makes the same conflict ids."
  [seed]
  (let [r (java.util.Random. (hash seed))]
    #(java.util.UUID. (.nextLong r) (.nextLong r))))

(defn merge-graphs
  "Three-way merge of graphs, with units re-resolved where the merge needs it:
  merge3's answer."
  [base ours theirs opts]
  (let [{:keys [graph report] :as r} (merge/merge3 base ours theirs opts)]
    (if (seq (:re-resolve report))
      (assoc r :graph (project/re-resolve graph (:re-resolve report)))
      r)))

(defn- merge-base [repo a b]
  (some-> (:h (jdbc/execute-one! (:ds repo) ["SELECT dolt_merge_base(?, ?) AS h" a b])) str))

(defn- label [dag c]
  (if-let [x (dag c)] (str "change " (subs (:change x) 0 8)) (str "commit " (subs c 0 8))))

(defn merged
  "The content of a change with parents `ps` (one or two commits): merge3's
  answer, conflicts included."
  [repo dag ps]
  (case (count ps)
    1 {:graph (graph-at repo (first ps)) :report {:conflicts [] :repairs []}}
    2 (let [[a b] ps
            base (merge-base repo a b)]
        (merge-graphs (if base (graph-at repo base) {}) (graph-at repo a) (graph-at repo b)
                      {:labels {:ours (label dag a) :theirs (label dag b)}
                       :id-fn (seeded-ids [base a b])}))
    (throw (ex-info "A change has one or two parents" {:parents ps}))))

;; ---------------------------------------------------------------------------
;; Making commits

(defn- clear-merge-records!
  "Dolt's own conflicts and violations of a merge: the content is ours."
  [tx]
  (doseq [t (map :table (q tx ["SELECT * FROM dolt_conflicts"]))]
    (jdbc/execute! tx [(str "DELETE FROM dolt_conflicts_" t)]))
  (doseq [t (map :table (q tx ["SELECT * FROM dolt_constraint_violations"]))]
    (jdbc/execute! tx [(str "DELETE FROM dolt_constraint_violations_" t)])))

(defn- write-commit!
  "Makes a commit with `parents` (one or two) holding graph `graph`, or the
  content of commit `same-as`, with `message`, and the author and date given
  (kept when a commit is rewritten); without, the repo's `:author`
  ({:user/name :user/email}), or the connection's user, now. Answers its
  hash."
  [repo {:keys [parents graph same-as message author email date]}]
  (let [root (:ds repo)
        [p1 p2] parents
        soft? (and same-as (not p2))
        tmp (str "clodolt-tmp-" (random-uuid))]
    (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" tmp (if soft? same-as p1)])
    (try
      (with-open [c (jdbc/get-connection (db/datasource (str (:db repo) "/" tmp)))]
        (jdbc/with-transaction [tx c]
          (if soft?
            ;; the content as it is, on another parent
            (jdbc/execute! tx ["CALL DOLT_RESET('--soft', ?)" p1])
            (do (when p2 (jdbc/execute! tx ["CALL DOLT_MERGE(?, '--no-ff', '--no-commit')" p2]))
                (store/write! tx (or graph (graph-at repo same-as)))
                (when p2 (clear-merge-records! tx))))
          (-> (jdbc/execute-one! tx (let [{who :user/name who-email :user/email} (:author repo)]
                                      (cond
                                        author ["CALL DOLT_COMMIT('-A', '--allow-empty', '-m', ?, '--author', ?, '--date', ?)"
                                                message (str author " <" email ">") (str date "Z")]
                                        who ["CALL DOLT_COMMIT('-A', '--allow-empty', '-m', ?, '--author', ?)"
                                             message (str who " <" who-email ">")]
                                        :else ["CALL DOLT_COMMIT('-A', '--allow-empty', '-m', ?)" message])))
              vals first str)))
      (finally
        (jdbc/execute! root ["CALL DOLT_BRANCH('-D', ?)" tmp])))))

;; ---------------------------------------------------------------------------
;; Hidden branches

(defn normalize-hidden!
  "Keeps a hidden branch on each commit that no other branch reaches and that
  a hidden branch reached, named after its change; drops the others."
  [root]
  (let [hs (ops/heads root)
        dag (commits root)
        named (keep (fn [[b h]] (when-not (hidden? b) h)) hs)
        hidden (into {} (filter (comp hidden? key)) hs)
        tips (set (vals hidden))
        covered (into (ancestors-of dag named)
                      (ancestors-of dag (mapcat (comp :parents dag) tips)))
        keep-tips (remove covered tips)
        names (frequencies (map #(:change (dag %)) keep-tips))
        want (into {} (for [h keep-tips
                            :let [change (:change (dag h))]]
                        [(hidden-name (if (> (names change) 1) (str change "-" (subs h 0 8)) change)) h]))]
    (doseq [[b h] hidden :when (not= h (want b))]
      (jdbc/execute! root ["CALL DOLT_BRANCH('-D', ?)" b]))
    (doseq [[b h] want :when (not= h (hidden b))]
      (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" b h]))))

;; ---------------------------------------------------------------------------
;; Rewriting

(defn- rewrite!
  "Rewrites commits by `edits` and rebases every commit some branch reaches
  that descends from them, moving branches along. `edits` is {commit edit};
  an edit is :abandon or {:parents :graph :same-as :description}: new
  parents, new content (a graph, or another commit's content), a new
  description. Answers {old-commit new-commit}."
  [repo edits]
  (let [root (:ds repo)
        dag (commits root)
        frozen (immutable repo dag)
        _ (doseq [c (keys edits) :when (frozen c)]
            (throw (ex-info (str "Change " (short-id (:change (dag c))) " is immutable") {:commit c})))
        kids (children dag)
        todo (topo dag (mapcat #(descendants-of kids %) (keys edits)))
        new-of (volatile! {})
        ;; which commit's content each new commit has, when it is not new
        content-of (volatile! {})
        token #(get @content-of % %)
        subst (fn subst [p]
                (cond (= :abandon (edits p)) (mapcat subst (:parents (dag p)))
                      (@new-of p) [(@new-of p)]
                      :else [p]))]
    (doseq [c todo
            :let [old (dag c)
                  e (edits c)]
            :when (not= :abandon e)]
      (let [parents (vec (distinct (mapcat subst (or (:parents e) (:parents old)))))
            same-base? (= (mapv token parents) (:parents old))
            content (cond
                      (:graph e) {:graph (:graph e)}
                      (:same-as e) {:same-as (:same-as e)}
                      same-base? {:same-as c}
                      :else
                      ;; rebase: what changed from the old parents to the new ones,
                      ;; merged into the commit
                      (let [base (:graph (merged repo dag (:parents old)))
                            ours (:graph (merged repo (commits root) parents))]
                        {:graph (:graph (merge-graphs base ours (graph-at repo c)
                                                      {:labels {:ours "rebased onto" :theirs (label dag c)}
                                                       :id-fn (seeded-ids [c parents])}))}))
            new (write-commit! repo (merge content
                                           {:parents parents
                                            :message (message (or (:description e) (:description old)) (:change old))
                                            :author (:author old) :email (:email old) :date (:date old)}))]
        (vswap! new-of assoc c new)
        (when-let [same (:same-as content)]
          (vswap! content-of assoc new (token same)))))
    (doseq [[b h] (ops/heads root)
            :let [to (or (@new-of h) (when (= :abandon (edits h)) (first (subst h))))]
            :when to]
      (jdbc/execute! root ["CALL DOLT_BRANCH('-f', ?, ?)" b to]))
    (normalize-hidden! root)
    @new-of))

(defn put!
  "Within an operation: makes graph `g` the content of the change whose commit
  is `c`; when `c` is immutable, of a new change on top of it instead, and
  then moves `branch` along if it pointed at `c` and is not protected.
  Answers {:change :commit}."
  [repo c g branch]
  (let [root (:ds repo)
        dag (commits root)]
    (if ((immutable repo dag) c)
      (let [change (new-change-id)
            nc (write-commit! repo {:parents [c] :graph g :message (message "" change)})]
        (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" (hidden-name change) nc])
        (when (and branch (= c ((ops/heads root) branch)) (not (contains? (:immutable repo) branch)))
          (jdbc/execute! root ["CALL DOLT_BRANCH('-f', ?, ?)" branch nc]))
        (normalize-hidden! root)
        {:change change :commit nc})
      {:change (:change (dag c)) :commit ((rewrite! repo {c {:graph g}}) c)})))

;; ---------------------------------------------------------------------------
;; Operations on changes

(defn- op [repo kind describe f]
  (ops/op! (:ds repo) (fn [r] {:kind kind :description (describe r) :change (:change r)}) f
           (get-in repo [:author :user/name])))

(defn- the [repo rev]
  (let [dag (commits (:ds repo))
        c (resolve-rev repo dag rev)]
    [dag c (dag c)]))

(defn new!
  "A new change on top of `revs` (one, or two for a merge), with
  `description`. Answers {:change :commit :conflicts :repairs}."
  [repo revs {:keys [description]}]
  (op repo :new #(str "New change " (short-id (:change %)))
      (fn []
        (let [root (:ds repo)
              dag (commits root)
              ps (mapv #(resolve-rev repo dag %) revs)
              change (new-change-id)
              {:keys [graph report]} (when (= 2 (count ps)) (merged repo dag ps))
              c (write-commit! repo (merge {:parents ps :message (message description change)}
                                           (if graph {:graph graph} {:same-as (first ps)})))]
          (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" (hidden-name change) c])
          (normalize-hidden! root)
          {:change change :commit c
           :conflicts (vec (:conflicts report)) :repairs (vec (:repairs report))
           :re-resolved (count (:re-resolve report))}))))

(defn amend!
  "Changes the content of the change at `rev` to `(f graph)`, rebasing its
  descendants. Answers {:change :commit :rebased}. `:description` describes
  the operation in the log."
  ([repo rev f] (amend! repo rev f {}))
  ([repo rev f {:keys [description]}]
  (op repo :amend #(str (or description "Amend") " in change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              g (graph-at repo c)
              g2 (f g)]
          (if (= g g2)
            {:change change :commit c :rebased 0}
            (let [m (rewrite! repo {c {:graph g2}})]
              {:change change :commit (m c) :rebased (dec (count m))})))))))

(defn describe!
  "Sets the description of the change at `rev`."
  [repo rev description]
  (op repo :describe #(str "Describe change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              m (rewrite! repo {c {:description description}})]
          {:change change :commit (m c) :rebased (dec (count m))}))))

(defn abandon!
  "Drops the change at `rev`: its children are rebased onto its parents, its
  branches move to its first parent."
  [repo rev]
  (op repo :abandon #(str "Abandon change " (short-id (:change %)))
      (fn []
        (let [[_ c {:keys [change]}] (the repo rev)
              m (rewrite! repo {c :abandon})]
          {:change change :rebased (count m)}))))

(defn squash!
  "Folds the change at `rev` into its parent, which takes both descriptions."
  [repo rev]
  (op repo :squash #(str "Squash change " (short-id (:change %)) " into " (short-id (:into %)))
      (fn []
        (let [[dag c {:keys [change parents description]}] (the repo rev)
              _ (when-not (= 1 (count parents))
                  (throw (ex-info "Only a change with one parent can be squashed" {})))
              p (dag (first parents))
              m (rewrite! repo {c :abandon
                                (:commit p) {:same-as c
                                             :description (str/join "\n\n" (remove str/blank? [(:description p) description]))}})]
          {:change change :into (:change p) :commit (m (:commit p)) :rebased (dec (count m))}))))

(defn rebase!
  "Moves the change at `rev`, and its descendants, onto `dest`."
  [repo rev dest]
  (op repo :rebase #(str "Rebase change " (short-id (:change %)))
      (fn []
        (let [[dag c {:keys [change]}] (the repo rev)
              d (resolve-rev repo dag dest)]
          (when ((descendants-of (children dag) c) d)
            (throw (ex-info "Cannot rebase a change onto its own descendant" {})))
          (let [m (rewrite! repo {c {:parents [d]}})]
            {:change change :commit (m c) :rebased (dec (count m))})))))

(defn set-branch!
  "Points branch `branch` at `rev`, making it when missing. A protected branch
  only moves forward."
  [repo branch rev]
  (op repo :branch #(str "Point " (:branch %) " at change " (short-id (:change %)))
      (fn []
        (let [root (:ds repo)
              [dag c {:keys [change]}] (the repo rev)
              now ((ops/heads root) branch)]
          (when (hidden? branch) (throw (ex-info "Hidden branches are CloDolt's own" {})))
          (when (and now (contains? (:immutable repo) branch)
                     (not ((ancestors-of dag [c]) now)))
            (throw (ex-info (str "Branch " branch " is protected: it only moves forward") {})))
          (jdbc/execute! root (if now ["CALL DOLT_BRANCH('-f', ?, ?)" branch c] ["CALL DOLT_BRANCH(?, ?)" branch c]))
          (normalize-hidden! root)
          {:branch branch :change change :commit c}))))

(defn delete-branch!
  "Deletes branch `branch`; its changes stay (on a hidden branch if need be)."
  [repo branch]
  (op repo :branch #(str "Delete branch " (:branch %))
      (fn []
        (let [root (:ds repo)
              dag (commits root)
              h (or ((ops/heads root) branch) (throw (ex-info (str "No branch " branch) {})))]
          (when (contains? (:immutable repo) branch)
            (throw (ex-info (str "Branch " branch " is protected") {})))
          (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" (hidden-name (:change (dag h))) h])
          (jdbc/execute! root ["CALL DOLT_BRANCH('-D', ?)" branch])
          (normalize-hidden! root)
          {:branch branch}))))

(defn log
  "The changes some branch reaches, newest first: [{:change :commit :parents
  :description :author :date :branches :immutable?}]."
  [repo]
  (let [root (:ds repo)
        dag (commits root)
        frozen (immutable repo dag)
        branches (reduce (fn [m [b h]] (if (hidden? b) m (update m h (fnil conj []) b))) {} (ops/heads root))]
    (vec (for [c (reverse (topo dag (keys dag)))
               :let [x (dag c)]]
           (assoc (select-keys x [:change :commit :parents :description :author :date])
                  :branches (vec (sort (branches c)))
                  :immutable? (boolean (frozen c)))))))
