(ns robertluo.clodolt.clojure.view
  "File view: source text printed from the graph, with layout from zprint.
  Every edge prints its target's current name, spelled as it was written."
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.twins :as twins]
            [zprint.core :as zp]))

(def default-options
  "Viewer preference: zprint options merged over zprint's defaults."
  {:map {:comma? false}})

(def ^:private enforced-options
  "Options that keep the rendered text syntactically identical to the graph;
  they override any viewer preference."
  {:comment {:wrap? false}
   ;; a tab is part of the string, or regex, it is in
   :tab {:expand? false}
   ;; element order is syntax: zprint sorts maps outside code by default
   :map {:sort? false :sort-in-code? false}
   :set {:sort? false :sort-in-code? false}})

(defn- unit->str
  "Code items are separated by a blank line; a standalone comment sits directly
  above the item it documents; a trailing comment stays on its line."
  [hook {:keys [items]}]
  (let [sb (StringBuilder.)]
    (doseq [[prev {:keys [tag trailing?] :as item}] (map vector (cons nil items) items)]
      (when prev
        (.append sb (cond (and (= :comment tag) trailing?) " "
                          (and (= :comment (:tag prev)) (not (:trailing? prev))) "\n"
                          :else "\n\n")))
      (.append sb (syntax/node->str item hook)))
    (str sb)))

(defn render-units
  "Renders units to source text. `hook` prints the nodes whose text is not in
  the tree (see `syntax/node->str`)."
  ([units] (render-units units nil default-options))
  ([units hook options]
   (let [text (str/join "\n\n" (map #(unit->str hook %) units))]
     (zp/zprint-file-str (str text "\n") "clodolt"
                         (merge-with merge options enforced-options)))))

;; ---------------------------------------------------------------------------
;; Printing edges from the graph

(defn- var-of [g id] (get-in g [:vars id]))
(defn- ns-name-of [g id] (get-in g [:namespaces id :name]))

(defn- var-text
  "How var `v` is written in `ns-id`, spelled as `spelling`."
  [g ns-id spelling v]
  (let [{vname :name vns :ns} (var-of g v)
        qualified (str (ns-name-of g vns) "/" vname)]
    (case spelling
      :alias (if-let [a (twins/alias-of g (get-in g [:requires ns-id]) vns)] (str a "/" vname) qualified)
      :qualified qualified
      vname)))

(defn as-read
  "Reference `node` of `ns-id` as its text is read: where it is written otherwise on
  another platform, the conditional of what it is on each, else itself."
  [g ns-id {:keys [target-var targets spelling] :as node}]
  (let [text (partial var-text g ns-id spelling), one (text target-var)]
    (if (every? #(= one (text %)) (vals targets))
      node
      (branches/node (for [[p v] (cons [:clj target-var] (sort-by key targets))
                           :let [full? (= (text v) (var-text g ns-id :qualified v))]]
                       [p [(cond-> (assoc (dissoc node :targets) :target-var v) full? (assoc :spelling :qualified))]])))))

(defn- var-ref-str
  "A reference as it is spelled; where it says something else on another platform, as
  a conditional."
  [g ns-id {:keys [target-var spelling] :as node}]
  (let [read (as-read g ns-id node)]
    (if (:children read)
      (syntax/node->str read #(when (:target-var %) (var-text g ns-id (:spelling %) (:target-var %))))
      (var-text g ns-id spelling target-var))))

(defn- ref-str [g ns-id node]
  (if (:target-var node)
    (var-ref-str g ns-id node)
    (ns-name-of g (:target-ns node))))

(defn- segments-str [g ns-id segments]
  (apply str (map #(if (= :link (:tag %)) (str "[[" (ref-str g ns-id %) "]]") (:value %)) segments)))

(defn- alias-ref-str
  "::alias/k or #::alias{}; fully qualified when the alias is gone."
  [g ns-id {:keys [tag target-ns name]}]
  (let [a (twins/alias-of requires/sure-alias-of g (get-in g [:requires ns-id]) target-ns)
        prefix (if a (str "::" a) (str ":" (ns-name-of g target-ns)))]
    (if (= :keyword tag) (str prefix "/" name) prefix)))

(defn- libspec-str [g {:keys [target alias alias-kind refers refer-all? extra]} hook]
  (let [parts (cond-> [(ns-name-of g target)]
                alias (conj (if (= :as-alias alias-kind) ":as-alias" ":as") alias)
                (seq refers) (conj ":refer"
                                   (str "[" (str/join " " (map #(if (string? %) % (:name (var-of g %))) refers)) "]"))
                refer-all? (conj ":refer" ":all")
                (seq extra) (into (map #(syntax/node->str % hook) extra)))]
    (if (= 1 (count parts)) (first parts) (str "[" (str/join " " parts) "]"))))

(defn- graph-hook [g ns-id]
  (fn hook [node]
    (case (:tag node)
      :requires (str/join " " (map #(syntax/node->str % hook)
                                   (requires/clauses (get-in g [:requires ns-id]) (fn [edge] {:tag :libspec :edge edge}))))
      :libspec (libspec-str g (:edge node) hook)
      :doc (str "\"" (segments-str g ns-id (:children node)) "\"")
      :comment (when (:children node) (segments-str g ns-id (:children node)))
      (case (:role node)
        :definition (if (:target-var node)
                      (:name (var-of g (:target-var node)))
                      (ns-name-of g (:target-ns node)))
        :reference (if (= :symbol (:tag node))
                     (var-ref-str g ns-id node)
                     (alias-ref-str g ns-id node))
        nil))))

(defn node-text
  "Node `node` of graph `g`, in the file of namespace `ns-id`, printed compactly."
  [g ns-id node]
  (syntax/node->str node (graph-hook g ns-id)))

(defn unit-text
  "Unit `unit` of graph `g` printed compactly, layout aside: what its text says,
  names as the graph has them now."
  [g unit]
  (let [hook (graph-hook g (get-in g [:files (:file unit) :ns]))]
    (str/join "\n" (map #(syntax/node->str % hook) (:items unit)))))

(def ^{:private true :impure false} layouts
  "How texts of units are laid out, those of the last few graphs: laying out is
  what takes long."
  (atom {}))

(defn- laid-out
  "Unit `unit` of graph `g` as in its file."
  [g unit]
  (let [hook (graph-hook g (get-in g [:files (:file unit) :ns]))
        text (unit->str hook unit)]
    (or (@layouts text)
        (let [t (try (render-units [unit] hook default-options)
                     (catch Exception _ text))]
          (swap! layouts #(assoc (if (> (count %) 20000) {} %) text t))
          t))))

(defn- unit-name [g {:keys [var ns file]}]
  (let [v (var-of g var)]
    (cond v (str (ns-name-of g (:ns v)) "/" (:name v))
          ns (ns-name-of g ns)
          :else (str (ns-name-of g (get-in g [:files file :ns])) " (top level)"))))

(defn sources
  "The namespaces of graph `g` in the files whose path is `wanted?`, unit by
  unit in order: [{:path :ns :units [{:id :name :kind :text}]}], with
  :conflict? true in place of the text of one in conflict."
  [g wanted?]
  (let [conflicted (into #{} (keep :unit) (vals (:conflicts g)))]
    (->> (vals (:files g))
         (filter #(and (:ns %) (wanted? (:path %))))
         (sort-by :path)
         (pmap (fn [{:keys [path ns units]}]
                 {:path path :ns (ns-name-of g ns)
                  :units (mapv (fn [id]
                                 (let [u (get-in g [:units id])]
                                   (merge {:id id :name (unit-name g u) :kind (:kind u)}
                                          (if (conflicted id) {:conflict? true} {:text (laid-out g u)}))))
                               units)}))
         vec)))

;; ---------------------------------------------------------------------------
;; Conflicts, written with markers in comments so that the file still parses

(defn conflict-tag
  "How the markers of conflict `id` name it."
  [id]
  (str "conflict " (subs (str id) 0 8)))

(defn- marker [text] {:tag :comment :value (str ";; " text)})

(defn- unit-in-conflict
  "A unit in conflict, as its versions between markers."
  [g {:keys [id labels sides]} unit]
  (let [side (fn [k] (if-let [uid (get sides k)] (get-in g [:units uid :items]) [(marker "(none)")]))]
    (assoc unit :items (concat [(marker (str "<<<<<<< " (conflict-tag id) ": " (:ours labels)))] (side :ours)
                               [(marker "||||||| base")] (side :base)
                               [(marker (str "======= " (:theirs labels)))] (side :theirs)
                               [(marker (str ">>>>>>> " (conflict-tag id)))]))))

(defn- var-marker [g {:keys [id kind labels detail var]}]
  (let [{:keys [ours theirs]} labels]
    (marker (str (conflict-tag id) ": "
                 (case kind
                   :rename (str "renamed on both sides, from " (:base detail) " to " (:ours detail)
                                " (" ours ") and " (:theirs detail) " (" theirs ")")
                   :name-clash (str (:name detail) " added on both " ours " and " theirs "; this one, from "
                                    theirs ", is " (get-in g [:vars var :name]) " until resolved"))
                 "; delete this line once resolved"))))

(defn called
  "How unit `id` of `g` is called: what it defines, else its kind."
  [g id]
  (let [{:keys [var kind]} (get-in g [:units id])]
    (or (get-in g [:vars var :name]) (some-> kind name) "what is gone")))

(defn- order-marker [g {:keys [id labels units detail]}]
  (let [at (fn [side] (if-let [u (detail side)] (str "after " (called g u)) "first"))
        more (dec (count units))]
    (marker (str (conflict-tag id) ": moved on both sides" (when (pos? more) (str " with the next " more))
                 ", " (at :ours) " (" (:ours labels) ") and " (at :theirs) " (" (:theirs labels) ")"
                 "; delete this line once resolved"))))

(defn- units-to-print
  "The units of a file as the view prints them, conflicts written out."
  [g unit-ids]
  (let [by-unit (into {} (for [c (vals (:conflicts g)) :when (= :unit (:kind c))] [(:unit c) c]))
        by-var (group-by :var (filter #(#{:rename :name-clash} (:kind %)) (vals (:conflicts g))))
        by-first (group-by (comp first :units) (filter #(= :order (:kind %)) (vals (:conflicts g))))]
    (for [uid unit-ids
          :let [u (get-in g [:units uid])
                u (if-let [c (by-unit uid)] (unit-in-conflict g c u) u)
                defined (keep :target-var (filter #(= :definition (:role %))
                                                  (mapcat (fn [i] (tree-seq :children :children i)) (:items u))))
                marks (for [v defined, c (by-var v)]
                        (var-marker g c))
                orders (map #(order-marker g %) (by-first uid))]]
      (update u :items #(concat orders (distinct marks) %)))))

(defn render
  "Renders the file `file-id` of graph `g` as source text."
  ([g file-id] (render g file-id default-options))
  ([g file-id options]
   (let [{:keys [ns units]} (get-in g [:files file-id])]
     (render-units (units-to-print g units) (graph-hook g ns) options))))

(defn same-unit?
  "Whether unit `b` of graph `g` says what `a` of graph `base` does, by the
  names that `base` has: what it uses being renamed is no edit of it."
  [base g a b]
  (= (unit-text base a)
     (unit-text (-> g (update :vars merge (:vars base)) (update :namespaces merge (:namespaces base))) b)))
