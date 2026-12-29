(ns robertluo.clodolt.db
  "Databases: each a Datahike store in a directory of its own under
  `data-dir`, opened in this process, no server needed. More than one
  process may have a database open: a connection reads what the others
  wrote. See docs/data-model.md, Storage."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [datahike.api :as d]
            [hasch.core :as hasch]
            [konserve.core :as k])
  (:import (java.io File RandomAccessFile)
           (java.nio.file CopyOption Files)
           (java.util.concurrent TimeUnit)
           (java.util.concurrent.locks ReentrantLock)))

(defn data-dir
  "Where databases are: the system property clodolt.data, CLODOLT_DATA, or
  ~/.clodolt/data."
  []
  (or (System/getProperty "clodolt.data")
      (System/getenv "CLODOLT_DATA")
      (str (io/file (System/getProperty "user.home") ".clodolt" "data"))))

(defn database-name
  "The configured database: CLODOLT_DATABASE, or clodolt."
  []
  (or (System/getenv "CLODOLT_DATABASE") "clodolt"))

(defn- dir-of ^File [dbname]
  (when-not (re-matches #"[A-Za-z0-9][A-Za-z0-9_-]*" (str dbname))
    (throw (ex-info (str "Not a database name: " (pr-str dbname)) {:type :invalid-mutation :db dbname})))
  (io/file (data-dir) dbname))

;; written last when a database is made: one without it is not there yet
(defn- id-file ^File [dbname] (io/file (dir-of dbname) "clodolt.edn"))

(defn- config [dbname id]
  {:store {:backend :file :path (str (io/file (dir-of dbname) "store")) :id id}
   :schema-flexibility :write
   ;; the history of code is its commits, each a snapshot of its own
   :keep-history? false
   ;; a snapshot's id is a hash of its content
   :crypto-hash? true
   :max-string-length 0
   :max-bytes-length 0})

(defn exists? [dbname] (.exists (id-file dbname)))

(defonce ^:private opened (atom {}))   ; database directory -> connection
(defonce ^:private locks (atom {}))    ; database directory -> ReentrantLock

(defn- path-of [dbname] (.getCanonicalPath (dir-of dbname)))

(defn with-lock
  "Calls `f` holding the lock of database `dbname`, which one thread of one
  process holds at a time; waits 30 s for it at most. Reentrant."
  [dbname f]
  (let [path (path-of dbname)
        ^ReentrantLock lock (get (swap! locks update path #(or % (ReentrantLock.))) path)
        busy #(ex-info (str "Another CloDolt operation is running on " dbname) {:db dbname})]
    (when-not (.tryLock lock 30 TimeUnit/SECONDS) (throw (busy)))
    (try
      (if (> (.getHoldCount lock) 1)
        (f)
        (let [file (io/file (data-dir) ".locks" dbname)]
          (io/make-parents file)
          (with-open [raf (RandomAccessFile. file "rw")]
            (let [channel (.getChannel raf)]
              (loop [tries 600]
                (when-not (.tryLock channel)
                  (when (zero? tries) (throw (busy)))
                  (Thread/sleep 50)
                  (recur (dec tries))))
              ;; closing the file releases its lock
              (f)))))
      (finally (.unlock lock)))))

(defn connect
  "The connection to database `dbname`, shared by this process."
  [dbname]
  (let [path (path-of dbname)]
    (or (@opened path)
        (locking opened
          (or (@opened path)
              (let [conn (if (exists? dbname)
                           (d/connect (config dbname (:id (edn/read-string (slurp (id-file dbname))))))
                           (throw (ex-info (str "No database " dbname) {:type :not-found :db dbname})))]
                (swap! opened assoc path conn)
                conn))))))

(defn- delete-store! [dbname]
  (let [store (io/file (dir-of dbname) "store")]
    (when (.exists store)
      (run! #(.delete ^File %) (reverse (file-seq store))))))

(defn name-of
  "The name of the database `conn` is to."
  [conn]
  (or (some (fn [[path c]] (when (identical? c conn) (.getName (io/file path)))) @opened)
      (throw (ex-info "Not a connection to an open database" {}))))

(defn drop!
  "Deletes database `dbname`, if it exists."
  [dbname]
  (with-lock dbname
    (fn []
      (locking opened
        (when-let [conn (@opened (path-of dbname))]
          (d/release conn)
          (swap! opened dissoc (path-of dbname))))
      (.delete (id-file dbname))
      (delete-store! dbname)
      (.delete (dir-of dbname)))))

(def ^:private roots
  "The files of a store that change: those of the keys which say what is the latest.
  Every other is named by a hash of what is in it, or of its key, which is one."
  (into #{} (map #(str (hasch/uuid %) ".ksv")) [:db :branches :clodolt/snapshot]))

(defn lasting
  "Those of `files`, {name file}, of a store that never change."
  {:examples {[{"a.ksv" 1 "a.ksv.new" 2 "0594e3b6-9635-5c99-8142-412accf3023b.ksv" 3}] {"a.ksv" 1}}}
  [files]
  (into {} (filter (fn [[n]] (and (str/ends-with? n ".ksv") (not (roots n))))) files))

(defn- files-in [^File dir] (into {} (map (juxt File/.getName identity)) (.listFiles dir)))

(defn kept
  "Where database value `db` is kept: {:id :commit :files}, its store's id,
  its own there, and the files that hold it, {name file}, among others. They
  never change."
  [db]
  (let [{:keys [id path]} (:store (:config db))]
    {:id id :commit (get-in db [:meta :datahike/commit-id]) :files (lasting (files-in (io/file path)))}))

(defn rooted
  "The root of a database that is as `record`, a commit of another, says,
  `own` being the root it was made with: how it is stored is its own, its id
  with it."
  {:examples {[{:max-tx 9 :config {:store {:id 1}}} {:max-tx 1 :config {:store {:id 2}}}] {:max-tx 9 :config {:store {:id 2}}}}}
  [record own]
  (assoc record :config (:config own)))

(defn- ^:impure fill!
  "Makes the new database at `conn` that of `commit`, which `files` hold."
  [dbname conn {:keys [commit files]}]
  (let [store (:store @conn), to (.toPath (io/file (dir-of dbname) "store"))]
    (doseq [[n file] (lasting files) :let [path (.resolve to ^String n)] :when (not (.exists (.toFile path)))]
      (Files/copy (.toPath ^File file) path (make-array CopyOption 0)))
    (k/assoc store :db (rooted (or (k/get store commit nil {:sync? true})
                                   (throw (ex-info (str "What is to be restored is not there: " commit) {:type :not-found})))
                               (k/get store :db nil {:sync? true}))
             {:sync? true})))

(declare ensure!)

(defn databases
  "The names of the databases there are, in order."
  []
  (sort (filter exists? (filter #(re-matches #"[A-Za-z0-9][A-Za-z0-9_-]*" %) (keys (files-in (io/file (data-dir))))))))

(defn free
  "Throws when one of databases `names` is among those there are, `taken`."
  {:examples {[["a"] ["b"]] nil}}
  [names taken]
  (when-let [there (seq (filter (set taken) names))]
    (throw (ex-info (str "There " (if (next there) "are databases " "is a database ") (str/join ", " there) " already: nothing is restored over one")
                    {:type :conflict}))))

(defn from!
  "Makes new databases, `parts` being [[name source]], a source what `kept`
  answers of another: all, or none when one is there or cannot be made. Each
  has an id of its own: one process takes two stores of one id for one."
  [parts]
  (free (map first parts) (databases))
  (let [made (atom [])]
    (try
      (doseq [[dbname source] parts]
        (with-lock dbname
          (fn []
            (free [dbname] (databases))
            (swap! made conj dbname)
            (ensure! dbname #(fill! dbname % source)))))
      (catch Throwable e (run! drop! @made) (throw e)))))

(defn ^:impure trying
  "`(f conn)` of a database made of `source` for that, and dropped after."
  [source f]
  (let [dbname (str "check-" (random-uuid))]
    (from! [[dbname source]])
    (try (f (connect dbname)) (finally (drop! dbname)))))

(defn ensure!
  "The connection to database `dbname`, made when missing: `(init conn)`
  gives a new one its schema and first data."
  [dbname init]
  (when-not (exists? dbname)
    (with-lock dbname
      (fn []
        (when-not (exists? dbname)
          (delete-store! dbname) ; what a creation that died left
          (let [id (random-uuid), cfg (config dbname id)]
            (io/make-parents (id-file dbname))
            (d/create-database cfg)
            (let [conn (d/connect cfg)]
              (try (init conn) (finally (d/release conn)))
              (spit (id-file dbname) (pr-str {:id id}))))))))
  (connect dbname))
