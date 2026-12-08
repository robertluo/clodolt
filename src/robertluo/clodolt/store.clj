(ns robertluo.clodolt.store
  "The graph in Dolt: `save!` writes a graph as rows and commits it, `load-graph`
  reads it back. The schema is resources/robertluo/clodolt/schema.sql; see
  docs/data-model.md, Tables.

  A save replaces the branch's graph whole: unchanged rows come out identical
  (ids are the graph's, node ids and pos keys follow tree order), so Dolt sees
  only what changed. Every row is checked against its foreign keys."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [robertluo.clodolt.order :as order])
  (:import (java.util HexFormat)))

;; ---------------------------------------------------------------------------
;; Schema

(defn- schema-statements []
  (->> (str/split (slurp (io/resource "robertluo/clodolt/schema.sql")) #"(?m)^;\s*$")
       (map #(str/trim (str/replace % #"(?m)^\s*--.*$" "")))
       (remove str/blank?)))

(defn- changed? [conn]
  (some? (jdbc/execute-one! conn ["SELECT 1 FROM dolt_status LIMIT 1"])))

(defn migrate!
  "Creates the tables of the schema missing from the database of `ds`, and
  commits them."
  [ds]
  (with-open [conn (jdbc/get-connection ds)]
    (jdbc/execute! conn ["SET FOREIGN_KEY_CHECKS = 0"])
    (try
      (doseq [s (schema-statements)] (jdbc/execute! conn [s]))
      (finally (jdbc/execute! conn ["SET FOREIGN_KEY_CHECKS = 1"])))
    (when (changed? conn)
      (jdbc/execute! conn ["CALL DOLT_COMMIT('-Am', 'CloDolt schema')"]))))

;; ---------------------------------------------------------------------------
;; Graph -> rows

(def ^:private node-keys
  #{:tag :children :value :ns :name :auto-resolved? :trailing?
    :role :target-var :target-ns :spelling :derived :resolved-by})

(def ^:private edge-keys #{:target :alias :alias-kind :refers :refer-all? :extra :origin})

(defn- id-str [id] (some-> id str))
(defn- kw-str [k] (some-> k name))

(defn- check-keys [allowed m what]
  (when-let [extra (seq (remove allowed (keys m)))]
    (throw (ex-info (str "Cannot store " what " with keys " (vec extra)) {:value m}))))

(defn- with-pos
  "Pairs each of `xs` with a fractional key, in order."
  [xs]
  (map vector xs (order/spread (count xs))))

(defn- unit-node-rows
  "The node rows of a unit, parents before children, and its derived-var rows."
  [{unit-id :id :keys [items]}]
  (let [uid (id-str unit-id)
        nodes (volatile! (transient []))
        derived (volatile! (transient []))
        counter (volatile! -1)]
    (letfn [(walk [parent siblings]
              (doseq [[n pos] (with-pos siblings)
                      :let [id (vswap! counter inc)]]
                (check-keys node-keys n "a node")
                (vswap! nodes conj! [uid id parent pos (kw-str (:tag n)) (:value n) (:ns n) (:name n)
                              (boolean (:auto-resolved? n)) (kw-str (:role n))
                              (id-str (:target-var n)) (id-str (:target-ns n)) (kw-str (:spelling n))
                              (cond (:resolved-by n) (kw-str (:resolved-by n))
                                    (:role n) "static")
                              (boolean (:trailing? n))])
                (doseq [[v dpos] (with-pos (:derived n))]
                  (vswap! derived conj! [uid id dpos (id-str v)]))
                (walk id (:children n))))]
      (walk nil items))
    {:nodes (persistent! @nodes) :derived (persistent! @derived)}))

(defn- require-key
  "What identifies a require entry across saves: its target, or its text."
  [{:keys [edge literal]}]
  (if edge (id-str (:target edge)) (pr-str literal)))

(defn- require-rows [existing [ns-id items]]
  (let [nid (id-str ns-id)
        keys (order/keep-or-fill (map #(get existing [nid (require-key %)]) items))]
    (reduce (fn [acc [{:keys [edge literal]} pos]]
              (if edge
                (let [target (id-str (:target edge))]
                  (check-keys edge-keys edge "a require edge")
                  (-> acc
                      (update :requires conj
                              [nid pos target (:alias edge) (kw-str (:alias-kind edge))
                               (boolean (:refer-all? edge)) (some-> (:extra edge) pr-str)
                               (kw-str (:origin edge)) nil])
                      (update :refers into
                              (for [[r rpos] (with-pos (:refers edge))]
                                [nid target rpos (when-not (string? r) (id-str r)) (when (string? r) r)]))))
                (update acc :requires conj [nid pos nil nil nil false nil nil (pr-str literal)])))
            {:requires [] :refers []}
            (map vector items keys))))

(def ^:private tables
  "Tables in insertion order, with their columns."
  [[:namespaces ["ns_id" "name" "external"]]
   [:vars ["var_id" "ns_id" "name" "macro" "external" "unit_id"]]
   [:files ["file_id" "path" "dialect" "ns_id"]]
   [:units ["unit_id" "file_id" "pos" "kind" "var_id" "ns_id" "anchor"]]
   [:nodes ["unit_id" "node_id" "parent_id" "pos" "tag" "value" "ns" "name" "auto_resolved"
            "role" "target_var_id" "target_ns_id" "spelling" "resolved_by" "trailing_comment"]]
   [:derived_vars ["unit_id" "node_id" "pos" "var_id"]]
   [:requires ["ns_id" "pos" "target_ns_id" "alias" "alias_kind" "refer_all" "extra" "origin" "literal"]]
   [:require_refers ["ns_id" "target_ns_id" "pos" "var_id" "name"]]
   [:unit_macros ["unit_id" "var_id"]]
   [:conflicts ["conflict_id" "kind" "unit_id" "var_id" "path" "ours" "theirs" "detail"]]
   [:conflict_sides ["conflict_id" "side" "unit_id"]]
   [:assets ["path" "content" "executable"]]])

(defn graph->rows
  "The rows of graph `g`, by table. `existing` holds the order keys already
  stored, {:units {unit-id pos} :requires {[ns-id key] pos}}: they are kept
  where the order allows, so a change in order touches the rows it moves."
  ([g] (graph->rows g {}))
  ([{:keys [namespaces vars files units requires assets conflicts]} existing]
  (let [unit-rows (map unit-node-rows (vals units))
        req-rows (map (partial require-rows (:requires existing)) requires)]
    {:namespaces (for [{:keys [id name external?]} (vals namespaces)]
                   [(id-str id) name (boolean external?)])
     :vars (for [v (vals vars)]
             [(id-str (:id v)) (id-str (:ns v)) (:name v) (boolean (:macro? v)) (boolean (:external? v))
              (id-str (:unit v))])
     :files (for [f (vals files)]
              [(id-str (:id f)) (:path f) (kw-str (:dialect f)) (id-str (:ns f))])
     :units (for [f (vals files)
                  [uid pos] (map vector (:units f)
                                 (order/keep-or-fill (map #(get-in existing [:units (id-str %)]) (:units f))))
                  :let [u (get units uid)]]
              [(id-str uid) (id-str (:id f)) pos (kw-str (:kind u)) (id-str (:var u)) (id-str (:ns u))
               (:anchor u)])
     ;; the sides of conflicts: in no file's order
     :side-units (let [placed (set (mapcat :units (vals files)))]
                   (for [u (vals units) :when (not (placed (:id u)))]
                     [(id-str (:id u)) (id-str (:file u)) nil (kw-str (:kind u)) (id-str (:var u)) (id-str (:ns u))
                      (:anchor u)]))
     :conflicts (for [c (vals conflicts)]
                  [(id-str (:id c)) (kw-str (:kind c)) (id-str (:unit c)) (id-str (:var c)) (:path c)
                   (get-in c [:labels :ours]) (get-in c [:labels :theirs]) (some-> (:detail c) pr-str)])
     :conflict_sides (for [c (vals conflicts), [side uid] (:sides c)]
                       [(id-str (:id c)) (kw-str side) (id-str uid)])
     :nodes (mapcat :nodes unit-rows)
     :derived_vars (mapcat :derived unit-rows)
     :requires (mapcat :requires req-rows)
     :require_refers (mapcat :refers req-rows)
     :unit_macros (for [u (vals units), m (sort-by str (:macros u))]
                    [(id-str (:id u)) (id-str m)])
     :assets (for [{:keys [path content executable?]} (vals assets)]
               [path (.formatHex (HexFormat/of) ^bytes content) (boolean executable?)])})))

;; ---------------------------------------------------------------------------
;; Writing

(def ^:private batch-size 2000)

(def ^:private value-exprs
  "Columns whose value is sent encoded. Dolt (2.8.0) reports a blob column as
  text, so the driver would read it as a string; 2.5.0 also refused a byte
  array parameter. Bytes go both ways as hex."
  {"content" "UNHEX(?)"})

(defn- insert! [tx table cols rows]
  (let [sql (str "INSERT INTO " (name table) " (" (str/join ", " cols) ") VALUES ("
                 (str/join ", " (map #(get value-exprs % "?") cols)) ")")]
    (doseq [chunk (partition-all batch-size rows)]
      (jdbc/execute-batch! tx sql (vec chunk) {}))))

(defn- clear!
  "Empties every table. Nothing is left to dangle, so foreign keys are not
  checked: a single DELETE cannot remove a self-referencing table otherwise."
  [tx]
  (jdbc/execute! tx ["SET FOREIGN_KEY_CHECKS = 0"])
  (try
    (doseq [t ["conflict_sides" "conflicts" "assets" "unit_macros" "require_refers" "requires" "derived_vars" "nodes" "units" "files" "vars" "namespaces"]]
      (jdbc/execute! tx [(str "DELETE FROM " t)]))
    (finally (jdbc/execute! tx ["SET FOREIGN_KEY_CHECKS = 1"]))))

(defn- existing-keys
  "The order keys stored now, in the shape `graph->rows` takes."
  [tx]
  (let [q #(jdbc/execute! tx [%] {:builder-fn rs/as-unqualified-lower-maps})]
    {:units (into {} (map (juxt :unit_id :pos)) (q "SELECT unit_id, pos FROM units"))
     :requires (into {} (map (fn [r] [[(:ns_id r) (or (:target_ns_id r) (:literal r))] (:pos r)]))
                     (q "SELECT ns_id, pos, target_ns_id, literal FROM requires"))}))

(defn write!
  "Replaces the graph in the working set of `connectable` with `g`, without
  committing: in a transaction of its own for a datasource, in the caller's
  for a connection. Throws, writing nothing, when the rows violate a foreign key.

  Rows are inserted with foreign keys checked, in dependency order: a var's
  unit is set once the units exist (vars and units refer to each other), and
  a node's parent precedes it. Not DOLT_VERIFY_CONSTRAINTS: in Dolt 2.5.0 and
  2.8.0, rolling back after it found a violation leaves the database failing
  later writes with \"dangling ref\"."
  [connectable g]
  (letfn [(run [tx]
              (let [rows (graph->rows g (existing-keys tx))]
              (clear! tx)
              (doseq [[table cols] tables]
                (insert! tx table cols (cond->> (get rows table)
                                         (= :vars table) (map #(assoc % 5 nil))
                                         (= :units table) (#(concat % (:side-units rows))))))
              (jdbc/execute-batch! tx "UPDATE vars SET unit_id = ? WHERE var_id = ?"
                                   (vec (for [r (:vars rows) :when (peek r)] [(peek r) (first r)])) {})))]
    ;; a connection is the caller's transaction: next.jdbc would commit a
    ;; nested one on its own
    (if (instance? java.sql.Connection connectable)
      (run connectable)
      (jdbc/with-transaction [tx connectable] (run tx)))))

(defn same-rows?
  "Whether graphs `a` and `b` would be stored as the same rows, with the order
  keys stored in `ds`."
  [ds a b]
  (let [ex (existing-keys ds)
        rows #(update-vals (graph->rows % ex) set)]
    (= (rows a) (rows b))))

(defn save!
  "Replaces the graph on the current branch of `ds` with `g` and makes a Dolt
  commit with `message`. Answers the commit hash, or nil when nothing changed.
  Throws, writing nothing, when the rows violate a foreign key (see `write!`)."
  [ds g message]
  (write! ds g)
  (with-open [conn (jdbc/get-connection ds)]
    (when (changed? conn)
      (-> (jdbc/execute-one! conn ["CALL DOLT_COMMIT('-Am', ?)" message]) vals first))))

;; ---------------------------------------------------------------------------
;; Reading

(defn- bool [x] (if (number? x) (not (zero? x)) (boolean x)))
(defn- uuid [s] (some-> s parse-uuid))
(defn- kw [s] (some-> s keyword))

(defn- query [ds sql] (jdbc/execute! ds [sql] {:builder-fn rs/as-unqualified-lower-maps}))

(defn- by-pos [rows] (sort-by :pos rows))

(def ^:private may-be-empty
  "Tags of nodes that have children even when there are none."
  #{:list :vector :map :set :fn :doc})

(defn- unit-items
  "The top-level items of a unit, rebuilt from its node rows."
  [rows derived]
  (let [children (group-by :parent_id rows)
        derived (update-vals (group-by :node_id derived) #(mapv (comp uuid :var_id) (by-pos %)))]
    (letfn [(node [r]
              (let [tag (keyword (:tag r))
                    kids (mapv node (by-pos (get children (:node_id r))))
                    ds (get derived (:node_id r))]
                (cond-> {:tag tag}
                  (:value r) (assoc :value (:value r))
                  (:ns r) (assoc :ns (:ns r))
                  (:name r) (assoc :name (:name r))
                  (bool (:auto_resolved r)) (assoc :auto-resolved? true)
                  (bool (:trailing_comment r)) (assoc :trailing? true)
                  (:role r) (assoc :role (kw (:role r)))
                  (:target_var_id r) (assoc :target-var (uuid (:target_var_id r)))
                  (:target_ns_id r) (assoc :target-ns (uuid (:target_ns_id r)))
                  (:spelling r) (assoc :spelling (kw (:spelling r)))
                  (= "expansion" (:resolved_by r)) (assoc :resolved-by :expansion)
                  ds (assoc :derived ds)
                  (or (seq kids) (may-be-empty tag)) (assoc :children kids))))]
      (mapv node (by-pos (get children nil))))))

(defn- require-items [rows refers]
  (let [refers (group-by :target_ns_id refers)]
    (mapv (fn [r]
            (if-let [target (:target_ns_id r)]
              {:edge (cond-> {:target (uuid target) :origin (kw (:origin r))}
                       (:alias r) (assoc :alias (:alias r) :alias-kind (kw (:alias_kind r)))
                       (bool (:refer_all r)) (assoc :refer-all? true)
                       (:extra r) (assoc :extra (edn/read-string (:extra r)))
                       (get refers target) (assoc :refers (mapv #(or (uuid (:var_id %)) (:name %))
                                                                (by-pos (get refers target)))))}
              {:literal (edn/read-string (:literal r))}))
          (by-pos rows))))

(defn load-graph
  "Reads the graph on the current branch of `ds`."
  [ds]
  (let [nodes (group-by :unit_id (query ds "SELECT * FROM nodes"))
        derived (group-by :unit_id (query ds "SELECT * FROM derived_vars"))
        units (query ds "SELECT * FROM units")
        refers (group-by :ns_id (query ds "SELECT * FROM require_refers"))
        macros (update-vals (group-by :unit_id (query ds "SELECT * FROM unit_macros"))
                            #(set (map (comp uuid :var_id) %)))
        sides (group-by :conflict_id (query ds "SELECT * FROM conflict_sides"))
        conflicts (into {} (for [r (query ds "SELECT * FROM conflicts")
                                 :let [id (uuid (:conflict_id r))]]
                             [id (cond-> {:id id :kind (kw (:kind r))
                                          :labels {:ours (:ours r) :theirs (:theirs r)}}
                                   (:unit_id r) (assoc :unit (uuid (:unit_id r)))
                                   (:var_id r) (assoc :var (uuid (:var_id r)))
                                   (:path r) (assoc :path (:path r))
                                   (:detail r) (assoc :detail (edn/read-string (:detail r)))
                                   (get sides (:conflict_id r))
                                   (assoc :sides (into {} (map (fn [s] [(kw (:side s)) (uuid (:unit_id s))]))
                                                       (get sides (:conflict_id r)))))]))]
    (cond->
     {:namespaces (into {} (for [r (query ds "SELECT * FROM namespaces")
                                :let [id (uuid (:ns_id r))]]
                            [id {:id id :name (:name r) :external? (bool (:external r))}]))
     :vars (into {} (for [r (query ds "SELECT * FROM vars")
                          :let [id (uuid (:var_id r))]]
                      [id (cond-> {:id id :ns (uuid (:ns_id r)) :name (:name r)
                                   :macro? (bool (:macro r)) :external? (bool (:external r))}
                            (:unit_id r) (assoc :unit (uuid (:unit_id r))))]))
     :requires (into {} (for [[nid rows] (group-by :ns_id (query ds "SELECT * FROM requires"))]
                          [(uuid nid) (require-items rows (get refers nid))]))
     :files (let [units-of (group-by :file_id units)]
              (into {} (for [r (query ds "SELECT * FROM files")
                             :let [id (uuid (:file_id r))]]
                         [id {:id id :path (:path r) :dialect (kw (:dialect r)) :ns (uuid (:ns_id r))
                              :units (mapv (comp uuid :unit_id) (by-pos (filter :pos (get units-of (:file_id r)))))}])))
     :assets (into {} (for [r (query ds "SELECT path, HEX(content) AS content_hex, executable FROM assets")]
                        [(:path r) {:path (:path r)
                                    :content (.parseHex (HexFormat/of) ^String (:content_hex r))
                                    :executable? (bool (:executable r))}]))
     :units (into {} (for [r units
                           :let [id (uuid (:unit_id r))]]
                       [id (cond-> {:id id :file (uuid (:file_id r)) :kind (kw (:kind r))
                                    :anchor (:anchor r)
                                    :items (unit-items (get nodes (:unit_id r)) (get derived (:unit_id r)))}
                             (:var_id r) (assoc :var (uuid (:var_id r)))
                             (:ns_id r) (assoc :ns (uuid (:ns_id r)))
                             (get macros (:unit_id r)) (assoc :macros (get macros (:unit_id r))))]))}
      (seq conflicts) (assoc :conflicts conflicts))))
