(ns robertluo.clodolt.web.views.code
  "Code as Replicant hiccup: what `web.layout` lays out, a span per node
  in a `pre`. References link to their var's page."
  (:require [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.layout :as layout]))

(defn- spaces [n] (apply str (repeat n " ")))

(defn element
  "Element `el` (`web.layout`) as hiccup. `opts`:
    :href-of    node -> a link for a leaf, or nil
    :marks      paths to mark, with :mark-class"
  [{:keys [path node parts]} {:keys [href-of marks mark-class] :as opts}]
  (let [cls (cond-> [(str "k-" (name (:node/kind node)))]
              (and marks (contains? marks path)) (conj mark-class))
        href (when href-of (href-of node))]
    (into [:span {:class cls}]
          (for [p parts]
            (cond
              (string? p) (if href [:a {:href href} p] p)
              (:nl p) (str "\n" (spaces (:nl p)))
              :else (element p opts))))))

(defn form
  "Node `node`, at `path` of what holds it, laid out as hiccup (no `pre`)."
  [node {:keys [ix ns path width] :as opts}]
  (element (layout/layout node {:ix ix :ns ns :path (or path []) :width (or width layout/default-width)}) opts))

(defn unit
  "Unit `u` (an entity of collection `coll`) as a `pre`: the forms before
  it, its form, the forms after it, a line each."
  [coll u {:keys [ix ns] :as opts}]
  (into [:pre.code]
        (interpose "\n"
                   (for [p (code/unit-parts coll u)]
                     (form (get-in u p) (assoc opts :path p :ix ix :ns ns))))))

(defn ns-form
  "Namespace `ns`'s `ns` form as a `pre`, read-only."
  [ns {:keys [ix] :as opts}]
  [:pre.code.ns-form (form (code/ns-form ns) (assoc opts :ix ix :ns ns))])
