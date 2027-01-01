(ns robertluo.clodolt.clojure.unit
  "Groups top-level nodes into units: an anchor form plus the forms and
  comments attached to it. What anchors a unit is decided by the caller (the
  graph knows which forms are definitions). See docs/data-model.md.")

(defn group
  "Groups top-level nodes into units, `{:identity :anchor :items}`.
  `anchor-of` answers the identity of a node that anchors a unit, or nil.

  Rules: an anchor starts a unit; any other form attaches to the unit above;
  a standalone comment attaches to the next item; a trailing comment stays with
  the previous item; anything before the first anchor goes to a head unit,
  whose `:identity` and `:anchor` are nil."
  [nodes anchor-of]
  (let [append (fn [units items]
                 (if (seq units)
                   (update-in units [(dec (count units)) :items] into items)
                   [{:identity nil :anchor nil :items (vec items)}]))
        {:keys [units pending]}
        (reduce
         (fn [{:keys [units pending]} node]
           (cond
             (and (= :comment (:tag node)) (:trailing? node))
             {:units (append units [node]) :pending pending}

             (= :comment (:tag node))
             {:units units :pending (conj pending node)}

             :else
             (if-let [id (anchor-of node)]
               {:units (conj units {:identity id :anchor (count pending) :items (conj pending node)})
                :pending []}
               {:units (append units (conj pending node)) :pending []})))
         {:units [] :pending []}
         nodes)]
    (cond-> units (seq pending) (append pending))))
