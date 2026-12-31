(ns robertluo.clodolt.history
  "The operations of `robertluo.clodolt.changes`, where their logic is, done to a
  project `repo` ({:conn :immutable :author}); and what is told of its
  changes: stale uses, and what is against its decisions."
  (:require [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.findings :as findings]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.ops :as ops]
            [robertluo.clodolt.project :as project]
            [robertluo.clodolt.rules :as rules]
            [robertluo.clodolt.store :as store]
            [robertluo.clodolt.things :as things]
            [robertluo.clodolt.value :as value]))

;; ---------------------------------------------------------------------------
;; Change ids

(def ^:private digits
  "As jj: hex digits written z..k, so a change id never reads as a commit hash."
  "zyxwvutsrqponmlk")

(defn new-change-id []
  (let [bs (byte-array 16)]
    (.nextBytes (java.security.SecureRandom.) bs)
    (apply str (mapcat (fn [b] [(nth digits (bit-and (bit-shift-right b 4) 15)) (nth digits (bit-and b 15))]) bs))))

;; ---------------------------------------------------------------------------
;; Branches and commits

(defn commits
  "Every commit some branch of the database at `conn` reaches: {id commit}."
  [conn]
  (changes/commits (ops/state conn)))

(defn immutable
  "The commits of `repo` that cannot be rewritten."
  [repo dag]
  (changes/immutable (ops/heads (:conn repo)) dag (:immutable repo)))

(defn resolve-rev
  "The commit `rev` names in `repo` (`changes/resolve-rev`)."
  [repo dag rev]
  (changes/resolve-rev (ops/heads (:conn repo)) dag rev))

(defn stack
  "The changes of `repo` after `from` up to `to` (`changes/stack`)."
  [repo from to]
  (changes/stack (ops/state (:conn repo)) from to))

;; ---------------------------------------------------------------------------
;; Content

(defn snapshot-of
  "The snapshot holding the code of commit `c` of `repo`."
  [repo c]
  (:snapshot (or (ops/commit (:conn repo) c) (throw (ex-info (str "No commit " c) {:commit c})))))

(defn graph-at
  "The graph at commit `c` of `repo`."
  [repo c]
  (store/graph-of (:conn repo) (snapshot-of repo c)))

(defn may-touch?
  "Whether commit `c` may have what lookup `q` of its history names other than commit `p`,
  its parent; `remembered` as `robertluo.clodolt.api.reads` has it."
  [{:keys [conn] :as repo} remembered p c q]
  (let [[a b] (map (partial snapshot-of repo) [p c]), own (:entity/id q)]
    (things/may-touch? (remembered :touched [p c] #(store/touched conn a b))
                       (or own (:var/id q) (:ns/id q) (:asset/path q))
                       (when own (mapcat #(store/says conn % own) [a b])))))

(def ^:private found-in
  "The names of what rule `where` finds in `example` of it, `(found-in where
  example)`: always the same, so asked once."
  (let [known (atom {})]
    (fn [where example]
      (or (@known [where example])
          (let [g (graph/build (decisions/sources example))
                names (mapv :name (findings/told-of g (rules/found (store/asking (store/memory-db g)) g where)))]
            (swap! known #(assoc (if (> (count %) 512) {} %) [where example] names))
            names)))))

(defn- world
  "What `findings` needs of the world, for `repo`, whose database is `db`."
  [repo db]
  (let [user (System/getProperty "user.name")
        {:user/keys [name email]} (:author repo)
        at (fn [s] (assoc repo :conn (value/->Value db s)))]
    {:graph-at (fn [s c] (graph-at (at s) c))
     :hold (fn [s c g]
             (let [[s id] (store/hold (value/->Value db s) (snapshot-of (at s) c) g)]
               [s (store/told (value/->Value db s) id)]))
     :merge (formats/merging (:formats repo) (partial layout/merged project/known-of))
     :reread (partial layout/reread project/known-of)
     :units-at (fn [s c ids] (store/units-of (value/->Value db s) (snapshot-of (at s) c) ids))
     :found (fn [s c where] (rules/found (store/asking (store/snapshot-db (value/->Value db s) (snapshot-of (at s) c))) (graph-at (at s) c) where))
     :found-in found-in
     :no-code things/no-code
     :new-change-id new-change-id
     :author {:name (or name user) :email (or email (str user "@localhost"))}
     :now (java.util.Date.)
     :immutable (set (:immutable repo))}))

(defn env
  "What `changes` needs of the world, for `repo`, whose database is `db`."
  [repo db]
  (let [world (world repo db)]
    (assoc world :violations (partial findings/violations world))))

(defn- told
  "`f` of `findings`, `(f env state …)`, of `repo` as it is."
  [{:keys [conn] :as repo} f & args]
  (apply f (world repo @conn) (ops/state conn) args))

(defn- remembering
  "`f`, `(f repo commit)`, asked once for a commit: it never changes, nor do the
  versions before it."
  [f]
  (let [known (atom {})]
    (fn [repo c]
      (let [k [(:db repo) c]]
        (or (@known k)
            (let [r (f repo c)]
              (swap! known #(assoc (if (> (count %) 512) {} %) k r))
              r))))))

;; ---------------------------------------------------------------------------
;; What is told of changes

(defn stale-uses
  "`findings/stale-uses` of merging commits `a` and `b`."
  [repo a b]
  (told repo findings/stale-uses a b nil))

(def ^{:arglists '([repo c])} stale-uses-in
  "`findings/stale-uses-in` the change at commit `c`."
  (remembering (fn [repo c] (told repo findings/stale-uses-in c))))

(defn open-stale-uses
  "The stale uses in every change that can be rewritten, `:change` being the one
  they are in."
  [repo]
  (vec (for [c (told repo findings/open-changes), s (stale-uses-in repo c)]
         (assoc s :change (:change (ops/commit (:conn repo) c))))))

(defn violations
  "`findings/violations` of commit `c` that are in none of `bases`."
  [repo bases c]
  (told repo findings/violations bases c))

(def ^{:arglists '([repo c])} violations-in
  "The `violations` the change at commit `c` adds to what it sits on."
  (remembering (fn [repo c] (violations repo (:parents (ops/commit (:conn repo) c)) c))))

(defn graph-violations
  "All that is in graph `g`, which need be in no project, that its decisions are
  against."
  [g]
  (let [ask (delay (store/asking (store/memory-db g)))]
    (findings/against-decisions g #(rules/found @ask g %) (fn [d] (decisions/disagreement (partial found-in (:where d)) d)))))

(defn packed
  "`exchange/commit-entity` of `c` with what another machine needs to make it:
  `:commit/pack`."
  [repo {:keys [parents snapshot] :as c}]
  (cond-> (exchange/commit-entity c)
    (seq parents) (assoc :commit/pack (store/pack (:conn repo) (snapshot-of repo (first parents)) snapshot))))

;; ---------------------------------------------------------------------------
;; Operations

(defn op!
  "Does operation `f` of `changes`, `(f env state)`, to `repo`, on behalf of its
  author. Answers its result."
  [{:keys [conn author] :as repo} f]
  (ops/op! conn (:user/name author) (fn [db s] (f (env repo db) s))))

(defn new! [repo revs {:keys [description]}] (op! repo #(changes/new-change %1 %2 revs description)))
(defn amend!
  ([repo rev f] (amend! repo rev f {}))
  ([repo rev f {:keys [description]}] (op! repo #(changes/amend %1 %2 rev f description))))
(defn describe! [repo rev description] (op! repo #(changes/describe %1 %2 rev description)))
(defn rebase! [repo rev dest] (op! repo #(changes/rebase %1 %2 rev dest)))
(defn edit! [repo change description dest] (op! repo #(changes/edit %1 %2 change description dest)))
(defn abandon! [repo rev] (op! repo #(changes/abandon %1 %2 rev)))
(defn squash! [repo rev] (op! repo #(changes/squash %1 %2 rev)))
(defn set-branch! [repo branch rev] (op! repo #(changes/set-branch %1 %2 branch rev)))
(defn delete-branch! [repo branch] (op! repo #(changes/delete-branch %1 %2 branch)))
(defn push! [repo moves protected?] (op! repo #(changes/push %1 %2 moves protected?)))
(defn fetch! [repo remote there moves] (op! repo #(changes/fetch %1 %2 remote there moves)))

(defn log
  "The changes some branch reaches, newest first (`changes/log`)."
  [repo]
  (changes/log (ops/state (:conn repo)) (:immutable repo)))
