(ns robertluo.clodolt.web.views.code
  "Code as Replicant hiccup: what `web.layout` lays out, a span per node
  in a `pre`. References link to their var's page; in the editor, nodes
  carry their path, the selection is marked, and the token input takes
  the selected node's place."
  (:require [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.layout :as layout]))

(defn- spaces [n] (apply str (repeat n " ")))

(defn element
  "Element `el` (`web.layout`) as hiccup. `opts`:
    :href-of    node -> a link for a leaf, or nil
    :editable?  nodes carry their path (`data-path`)
    :sel        the selected path
    :input      hiccup of the token input, with :input-mode :replace,
                :before or :after the selection
    :marks      paths to mark, with :mark-class"
  [{:keys [path node parts]} {:keys [href-of editable? sel input input-mode marks mark-class] :as opts}]
  (let [sel? (= path sel)
        cls (cond-> [(str "k-" (name (:node/kind node)))]
              sel? (conj "sel")
              (and marks (contains? marks path)) (conj mark-class))
        attrs (cond-> {:class cls}
                editable? (assoc :data-path (pr-str path)))
        href (when href-of (href-of node))
        body (for [p parts]
               (cond
                 (string? p) (if href [:a {:href href} p] p)
                 (:nl p) (str "\n" (spaces (:nl p)))
                 :else (element p opts)))
        span (into [:span attrs] body)]
    (if (and sel? input)
      (case input-mode
        :replace input
        :before (list input " " span)
        :after (list span " " input)
        span)
      span)))

(defn form
  "Node `node`, at `path` of what holds it, laid out as hiccup (no `pre`)."
  [node {:keys [ix ns path width] :as opts}]
  (element (layout/layout node {:ix ix :ns ns :path (or path []) :width (or width layout/default-width)}) opts))

(defn unit
  "Unit `u` (an entity of collection `coll`) as a `pre`: the forms before
  it, its form, the forms after it, a line each."
  [coll u {:keys [ix ns] :as opts}]
  (into [:pre.code (cond-> {} (:editable? opts) (assoc :data-unit (pr-str (code/unit-key coll u))))]
        (interpose "\n"
                   (for [p (code/unit-parts coll u)]
                     (form (get-in u p) (assoc opts :path p :ix ix :ns ns))))))

(defn ns-form
  "Namespace `ns`'s `ns` form as a `pre`, read-only."
  [ns {:keys [ix] :as opts}]
  [:pre.code.ns-form (form (code/ns-form ns) (assoc opts :ix ix :ns ns))])
