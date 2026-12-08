(ns robertluo.clodolt.unit
  "Groups top-level syntax nodes into units: a named anchor form plus the
  unnamed forms and comments attached to it. See docs/data-model.md."
  (:require [clojure.string :as str]
            [robertluo.clodolt.syntax :as syntax]))

(defn- code-children [node]
  (remove #(= :comment (:tag %)) (:children node)))

(defn- strip-meta
  "`^:private x` names x."
  [node]
  (if (#{:meta :meta*} (:tag node))
    (recur (last (code-children node)))
    node))

(defn- symbol-text [node]
  (when (= :symbol (:tag node)) (:value node)))

(defn- qualify
  "Qualifies an unqualified symbol node with `ns`."
  [ns {:keys [value] :as node}]
  (if (or (nil? ns) (:ns node)) value (str ns "/" value)))

(defn- keyword-name
  "::k resolves against `ns`; ::alias/k stays as written (aliases resolve later)."
  [ns {:keys [value name auto-resolved?] :as node}]
  (if (and auto-resolved? ns (not (:ns node)))
    (str ":" ns "/" name)
    value))

(defn form-identity
  "Returns {:kind :name} for a named top-level form, nil otherwise. `ns` is the
  current namespace name (string) or nil."
  [ns node]
  (when (= :list (:tag node))
    (let [[head a b] (map strip-meta (code-children node))
          h (symbol-text head)
          lname (:name head)]
      (when h
        (cond
          (= "ns" h)
          (when-let [s (symbol-text a)] {:kind "ns" :name s})

          (= "in-ns" h)
          (when-let [s (and (= :quote (:tag a)) (symbol-text (first (code-children a))))]
            {:kind "ns" :name s})

          (#{"extend-protocol" "extend-type"} h)
          (when-let [s (symbol-text a)] {:kind h :name s})

          (= "defmethod" lname)
          (when (symbol-text a)
            {:kind h :name (str (qualify ns a) " " (some-> b syntax/node->str))})

          (str/starts-with? lname "def")
          (case (:tag a)
            :keyword {:kind h :name (keyword-name ns a)}
            :symbol {:kind h :name (qualify ns a)}
            nil))))))

(defn- new-unit [{:keys [kind name]} items]
  {:kind kind :name name :anchor (dec (count items)) :items items})

(defn- head-unit [items]
  {:kind "head" :name nil :anchor nil :items items})

(defn- assign-ordinals [units]
  (first
   (reduce (fn [[out seen] {:keys [kind name] :as u}]
             (let [k [kind name]]
               [(conj out (assoc u :ordinal (get seen k 0))) (update seen k (fnil inc 0))]))
           [[] {}]
           units)))

(defn group
  "Groups top-level syntax nodes into units.
  Rules: named forms start a unit; unnamed forms attach to the unit above;
  standalone comments attach to the next item; trailing comments stay with the
  previous item; anything before the first named form goes to a `head` unit."
  [top-level-nodes]
  (let [append (fn [units items]
                 (if (seq units)
                   (update-in units [(dec (count units)) :items] into items)
                   [(head-unit (vec items))]))
        {:keys [units pending]}
        (reduce
         (fn [{:keys [units pending ns]} node]
           (cond
             (and (= :comment (:tag node)) (:trailing? node))
             {:units (append units [node]) :pending pending :ns ns}

             (= :comment (:tag node))
             {:units units :pending (conj pending node) :ns ns}

             :else
             (if-let [id (form-identity ns node)]
               {:units (conj units (new-unit id (conj pending node)))
                :pending []
                :ns (if (= "ns" (:kind id)) (:name id) ns)}
               {:units (append units (conj pending node)) :pending [] :ns ns})))
         {:units [] :pending [] :ns nil}
         top-level-nodes)]
    (assign-ordinals (cond-> units (seq pending) (append pending)))))

(defn parse
  "Parses source text into units."
  [source]
  (group (syntax/parse source)))
