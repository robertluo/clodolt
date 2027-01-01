(ns robertluo.clodolt.clojure.check
  "Whether a graph is one: all it refers to is there, and a name is one thing's."
  (:require [robertluo.clodolt.clojure.requires :as requires]
            [robertluo.clodolt.clojure.twins :as twins]))

(defn edges
  "The edges in a unit's tree: {:defines :uses :uses-ns}, sets of ids."
  [{:keys [items]}]
  (reduce (fn [acc {:keys [role target-var targets target-ns derived]}]
            (cond-> acc
              target-var (update (if (= :definition role) :defines :uses) conj target-var)
              targets (update :uses into (vals targets))
              target-ns (update :uses-ns conj target-ns)
              derived (update :defines into derived)))
          {:defines #{} :uses #{} :uses-ns #{}}
          (mapcat #(tree-seq :children :children %) items)))

(defn- fail [msg data] (throw (ex-info msg (assoc data :type :invalid-mutation))))

(defn- need [m id what from]
  (when (and id (not (contains? m id)))
    (fail (str "Dangling reference: " from " refers to " what " " id ", which is not in the graph")
          {:dangling id :what what})))

(defn- distinct! [what ks]
  (when-let [[k] (first (filter #(> (val %) 1) (frequencies ks)))]
    (fail (str "Two " what " are named " (pr-str k)) {:name k})))

(defn check
  "Throws unless every edge of the code of graph `g`, and of its conflicts,
  leads to something in it and every name is one thing's. `base` is a graph
  known to be consistent: units it has too are read only when something is
  gone."
  [g base]
  (let [{:keys [namespaces vars files units requires conflicts]} g
        gone? (some (fn [k] (some #(not (contains? (k g) %)) (keys (k base)))) [:namespaces :vars])]
    ;; several of one name are told apart by their files
    (let [homes (twins/homes g)]
      (distinct! "namespaces" (for [[nm ns] (group-by :name (vals namespaces)) :when (some (comp nil? homes :id) ns), _ ns] nm)))
    (distinct! "vars of a namespace" (map (juxt :ns :name) (vals vars)))
    (distinct! "files" (map :path (vals files)))
    (doseq [v (vals vars), :let [from (str "var " (:name v))]]
      (when-not (:ns v) (fail (str from " has no namespace") {:var (:id v)}))
      (need namespaces (:ns v) "namespace" from)
      (need units (:unit v) "unit" from))
    (doseq [f (vals files)]
      (need namespaces (:ns f) "namespace" (str "file " (:path f)))
      (distinct! "units of a file" (:units f))
      (doseq [u (:units f)] (need units u "unit" (str "file " (:path f)))))
    (doseq [[id u] units, :let [from (str "unit " id)]]
      (when-not (:file u) (fail (str from " has no file") {:unit id}))
      (need files (:file u) "file" from)
      (need vars (:var u) "var" from)
      (need namespaces (:ns u) "namespace" from)
      (when (or gone? (not (identical? u (get-in base [:units id]))))
        (let [{:keys [defines uses uses-ns]} (edges u)]
          (doseq [v (concat defines uses (:macros u))] (need vars v "var" from))
          (doseq [n uses-ns] (need namespaces n "namespace" from)))))
    (doseq [[ns-id items] requires, :let [from (str "the :require of " (get-in namespaces [ns-id :name] ns-id))]]
      (need namespaces ns-id "namespace" from)
      (distinct! (str "entries of " from) (map requires/edge-key (keep :edge items)))
      (doseq [{:keys [target refers]} (keep :edge items)]
        (need namespaces target "namespace" from)
        (doseq [r refers :when (uuid? r)] (need vars r "var" from))))
    (doseq [c (vals conflicts), :let [from (str "conflict " (:id c))]]
      (need units (:unit c) "unit" from)
      (need vars (:var c) "var" from)
      (doseq [u (vals (:sides c))] (need units u "unit" from)))))
