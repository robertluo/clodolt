(ns robertluo.clodolt.ops
  "The operation log, as in jj (see docs/data-model.md, Operation log): every
  command that moves branches is one operation, recorded in database
  `<db>_ops` with where every branch of `<db>` is after it. Operations are
  atomic: one that fails, or dies half way, leaves every branch as it was."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [robertluo.clodolt.db :as db]))

(def ^:dynamic *op*
  "The operation running in this thread: {:id :ops :root}, or nil."
  nil)

(defn ops-name [dbname] (str dbname "_ops"))

(def ^:private schema
  ["CREATE TABLE IF NOT EXISTS operations (
      seq BIGINT AUTO_INCREMENT PRIMARY KEY,
      op_id CHAR(36) NOT NULL UNIQUE,
      kind VARCHAR(16) NOT NULL,     -- init import sync merge undo restore external
      description TEXT NOT NULL,
      user VARCHAR(255),
      started_at DATETIME(6) NOT NULL,
      finished_at DATETIME(6),
      state VARCHAR(16) NOT NULL,    -- running done
      undoes CHAR(36),               -- undo: the operation undone
      restores CHAR(36),             -- restore: the operation whose state it restores
      change_id VARCHAR(64)          -- the change an operation is about, when one
    )"
   "CREATE TABLE IF NOT EXISTS op_heads (
      op_id CHAR(36) NOT NULL,
      branch VARCHAR(255) NOT NULL,
      commit_hash CHAR(32) NOT NULL,
      PRIMARY KEY (op_id, branch))"
   ;; the project's own, outside its history: its directory, its test command
   "CREATE TABLE IF NOT EXISTS settings (
      name VARCHAR(64) PRIMARY KEY,
      value TEXT NOT NULL)"])

(defn- q [ds sql-params]
  (jdbc/execute! ds sql-params {:builder-fn rs/as-unqualified-lower-maps}))

(defn- commit! [ops message]
  (when (seq (q ops ["SELECT 1 FROM dolt_status LIMIT 1"]))
    (jdbc/execute! ops ["CALL DOLT_COMMIT('-Am', ?)" message])))

(defn- ensure!
  "The datasource of the operation log of `dbname`, created when missing."
  [dbname]
  (jdbc/execute! (db/datasource nil) [(str "CREATE DATABASE IF NOT EXISTS `" (ops-name dbname) "`")])
  (let [ops (db/datasource (ops-name dbname))]
    (doseq [s schema] (jdbc/execute! ops [s]))
    ;; columns added since the log was first made
    (doseq [[col ddl] [["restores" "CHAR(36)"] ["change_id" "VARCHAR(64)"]]
            :when (empty? (q ops ["SELECT 1 FROM information_schema.columns
                                   WHERE table_schema = DATABASE() AND table_name = 'operations' AND column_name = ?" col]))]
      (jdbc/execute! ops [(str "ALTER TABLE operations ADD COLUMN " col " " ddl)]))
    (commit! ops "Create the operation log")
    ops))

;; ---------------------------------------------------------------------------
;; Settings

(defn settings
  "The settings of the database of `root`, which no operation records and
  undo does not touch: {name value}, keywords to EDN values."
  [root]
  (let [ops (db/datasource (ops-name (db/root-name root)))]
    (try
      (into {} (for [{:keys [name value]} (q ops ["SELECT name, value FROM settings"])]
                 [(keyword name) (edn/read-string value)]))
      ;; no log yet, or one made before settings
      (catch java.sql.SQLException _ {}))))

(defn set-setting!
  "Sets setting `k` (a keyword) of the database of `root` to `v`, an EDN
  value; nil removes it."
  [root k v]
  (let [ops (ensure! (db/root-name root))]
    (if (nil? v)
      (jdbc/execute! ops ["DELETE FROM settings WHERE name = ?" (name k)])
      (jdbc/execute! ops ["REPLACE INTO settings (name, value) VALUES (?, ?)" (name k) (pr-str v)]))
    (commit! ops (str "Set " (name k)))))

;; ---------------------------------------------------------------------------
;; Branch states

(defn heads
  "Where every branch of the database of `root` is: {branch commit}."
  [root]
  (into (sorted-map) (map (juxt :name :hash)) (q root ["SELECT name, hash FROM dolt_branches"])))

(defn- changes
  "How branches go from state `a` to state `b`: [[branch from to]], nil for
  a branch missing on that side."
  [a b]
  (for [br (sort (distinct (concat (keys a) (keys b))))
        :when (not= (get a br) (get b br))]
    [br (get a br) (get b br)]))

(defn- short-hash [h] (if h (subs h 0 8) "(none)"))

(defn- describe-changes [cs]
  (str/join ", " (for [[br from to] cs]
                   (cond (nil? from) (str br " created")
                         (nil? to) (str br " deleted")
                         :else (str br " moved")))))

(defn- set-heads!
  "Moves, creates and deletes branches of `root` so that they are as in
  `target`. Refuses to move or delete a branch with uncommitted changes."
  [root target]
  (let [dbname (db/root-name root)
        cs (changes (heads root) target)]
    (doseq [[br from] cs
            :when from
            :when (seq (q (db/datasource (str dbname "/" br)) ["SELECT 1 FROM dolt_status LIMIT 1"]))]
      (throw (ex-info (str "Branch " br " has uncommitted changes; commit or discard them first") {:branch br})))
    (doseq [[br from to] cs]
      (cond (nil? from) (jdbc/execute! root ["CALL DOLT_BRANCH(?, ?)" br to])
            (nil? to) (jdbc/execute! root ["CALL DOLT_BRANCH('-D', ?)" br])
            :else (jdbc/execute! root ["CALL DOLT_BRANCH('-f', ?, ?)" br to])))
    cs))

;; ---------------------------------------------------------------------------
;; The log

(defn- user [] (System/getProperty "user.name"))

(defn- done
  "The operations done, newest first."
  [ops]
  (q ops ["SELECT * FROM operations WHERE state = 'done' ORDER BY seq DESC"]))

(defn- heads-of [ops id]
  (into (sorted-map) (map (juxt :branch :commit_hash))
        (q ops ["SELECT branch, commit_hash FROM op_heads WHERE op_id = ?" id])))

(defn- record!
  "Records a finished operation with the branches as in `hs`."
  [ops {:keys [id kind description undoes restores change]} hs]
  (let [id (or id (str (random-uuid)))]
    (jdbc/execute! ops ["INSERT INTO operations (op_id, kind, description, user, started_at, finished_at, state,
                                                 undoes, restores, change_id)
                         VALUES (?, ?, ?, ?, UTC_TIMESTAMP(6), UTC_TIMESTAMP(6), 'done', ?, ?, ?)
                         ON DUPLICATE KEY UPDATE kind = VALUES(kind), description = VALUES(description),
                           finished_at = UTC_TIMESTAMP(6), state = 'done', undoes = VALUES(undoes),
                           restores = VALUES(restores), change_id = VALUES(change_id)"
                        id (name kind) description (user) undoes restores change])
    (doseq [[br h] hs]
      (jdbc/execute! ops ["INSERT INTO op_heads (op_id, branch, commit_hash) VALUES (?, ?, ?)" id br h]))
    (commit! ops description)
    id))

(defn- recover!
  "Rolls back an operation that died half way: the branches go back to where
  the last operation done left them. Answers the changes undone."
  [ops root]
  (when-let [running (seq (q ops ["SELECT op_id FROM operations WHERE state = 'running'"]))]
    (let [cs (when-let [last-done (first (done ops))]
               (set-heads! root (heads-of ops (:op_id last-done))))]
      (doseq [{:keys [op_id]} running]
        (jdbc/execute! ops ["DELETE FROM operations WHERE op_id = ?" op_id]))
      cs)))

(defn- catch-up!
  "Records the branches as they are when the log is new, or when they were
  moved outside CloDolt since the last operation."
  [ops root]
  (let [now (heads root)]
    (if-let [last-done (first (done ops))]
      (let [cs (changes (heads-of ops (:op_id last-done)) now)]
        (when (seq cs)
          (record! ops {:kind :external :description (str "Outside CloDolt: " (describe-changes cs))} now)))
      (record! ops {:kind :init :description "Start the operation log"} now))))

(defn- locked
  "Calls `f` with the operation log of database `dbname` and a datasource on
  the database, under a server-wide lock, once an operation that died half
  way is rolled back and branches moved outside CloDolt are recorded."
  [dbname f]
  (let [lock (str "clodolt:" dbname)
        root (db/datasource dbname)]
    (with-open [conn (jdbc/get-connection (db/datasource nil))]
      (when-not (= 1 (-> (jdbc/execute-one! conn ["SELECT GET_LOCK(?, 30) AS l" lock]) :l))
        (throw (ex-info (str "Another CloDolt operation is running on " dbname) {})))
      (try
        (let [ops (ensure! dbname)]
          (recover! ops root)
          (catch-up! ops root)
          (f ops root))
        (finally
          (jdbc/execute! conn ["SELECT RELEASE_LOCK(?)" lock]))))))

(defn op!
  "Runs `f` as an operation on the database of datasource `root-or-branch`,
  under a server-wide lock, on behalf of user `who` (a name; the process's
  user by default). `entry` takes what `f` answers and answers {:kind
  :description :undoes}. An operation that moves no branch is not
  recorded. When `f` throws, every branch goes back to where it was. Within
  an operation, `f` is just called."
  ([root-or-branch entry f] (op! root-or-branch entry f nil))
  ([root-or-branch entry f who]
  (if *op*
    (f)
    (locked
     (db/root-name root-or-branch)
     (fn [ops root]
       (let [before (heads root)
             id (str (random-uuid))
             _ (jdbc/execute! ops ["INSERT INTO operations (op_id, kind, description, user, started_at, state)
                                    VALUES (?, 'running', '', ?, UTC_TIMESTAMP(6), 'running')" id (or who (user))])
             result (try
                      (binding [*op* {:id id :ops ops :root root}] (f))
                      (catch Throwable t
                        (try (set-heads! root before)
                             (catch Throwable t2 (.addSuppressed t t2)))
                        (jdbc/execute! ops ["DELETE FROM operations WHERE op_id = ?" id])
                        (throw t)))
             after (heads root)]
         (if (seq (changes before after))
           (record! ops (assoc (entry result) :id id) after)
           (jdbc/execute! ops ["DELETE FROM operations WHERE op_id = ?" id]))
         result))))))

;; ---------------------------------------------------------------------------
;; Commands

(defn- entries
  "Log entries of `pairs`, each [operation the-one-before-it]."
  [ops pairs]
  (vec (for [[op prev] pairs]
         {:id (:op_id op)
          :kind (keyword (:kind op))
          :description (:description op)
          :user (:user op)
          :time (some-> ^java.time.LocalDateTime (:finished_at op) (.toInstant java.time.ZoneOffset/UTC))
          :heads (heads-of ops (:op_id op))
          :changes (vec (changes (if prev (heads-of ops (:op_id prev)) {})
                                 (heads-of ops (:op_id op))))
          :undoes (:undoes op)
          :restores (:restores op)
          :change (:change_id op)})))

(defn log
  "The operations on the database of `ds`, newest first, at most `limit`:
  [{:id :kind :description :user :time :heads :changes :undoes :restores
  :change}]: :time an Instant, :heads where every branch is after it,
  :changes how branches moved, [[branch from to]]."
  [ds limit]
  (locked
   (db/root-name ds)
   (fn [ops _]
     (let [all (done ops)]
       (entries ops (take limit (map vector all (concat (rest all) [nil]))))))))

(defn since
  "The operations on the database of `ds` done after operation `id`, oldest
  first, as `log` answers them; with nil `id`, only the newest. Branches
  moved outside CloDolt are recorded first, so they show here too."
  [ds id]
  (locked
   (db/root-name ds)
   (fn [ops _]
     (let [all (done ops)
           n (if id (count (take-while #(not= id (:op_id %)) all)) (min 1 (count all)))]
       (vec (rseq (entries ops (take n (map vector all (concat (rest all) [nil]))))))))))

(defn- undo-target
  "The operation an undo undoes: the newest not undone yet, so that undoing
  again walks further back, as in jj."
  [ops]
  (loop [[o & more] (done ops), undone #{}]
    (cond (nil? o) nil
          (undone (:op_id o)) (recur more undone)
          (= "undo" (:kind o)) (recur more (conj undone (:undoes o)))
          (= "init" (:kind o)) nil
          :else o)))

(defn- before [ops op]
  (let [prev (first (q ops ["SELECT op_id FROM operations WHERE state = 'done' AND seq < ? ORDER BY seq DESC LIMIT 1"
                            (:seq op)]))]
    (heads-of ops (:op_id prev))))

(defn undo!
  "Puts every branch of the database of `ds` back to where it was before the
  last operation not undone yet, on behalf of `who` (see `op!`). Answers
  {:undone {:id :description} :changes}."
  ([ds] (undo! ds nil))
  ([ds who]
  (op! ds
       (fn [{:keys [undone]}]
         {:kind :undo :undoes (:id undone)
          :description (str "Undo " (short-hash (:id undone)) ": " (:description undone))})
       (fn []
         (let [{:keys [ops root]} *op*
               target (or (undo-target ops) (throw (ex-info "Nothing to undo" {})))]
           {:undone {:id (:op_id target) :description (:description target)}
            :changes (vec (set-heads! root (before ops target)))}))
       who)))

(defn restore!
  "Puts every branch of the database of `ds` where operation `prefix` (its id
  or a prefix of it) left them, on behalf of `who` (see `op!`). Answers
  {:restored {:id :description} :changes}."
  ([ds prefix] (restore! ds prefix nil))
  ([ds prefix who]
  (op! ds
       (fn [{:keys [restored]}]
         {:kind :restore :restores (:id restored)
          :description (str "Restore to " (short-hash (:id restored)) ": " (:description restored))})
       (fn []
         (let [{:keys [ops root]} *op*
               found (q ops ["SELECT * FROM operations WHERE state = 'done' AND op_id LIKE ?" (str prefix "%")])]
           (case (count found)
             0 (throw (ex-info (str "No operation " prefix) {}))
             1 nil
             (throw (ex-info (str "Operation " prefix " is ambiguous") {})))
           (let [op (first found)]
             {:restored {:id (:op_id op) :description (:description op)}
              :changes (vec (set-heads! root (heads-of ops (:op_id op))))})))
       who)))
