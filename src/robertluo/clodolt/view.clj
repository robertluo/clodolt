(ns robertluo.clodolt.view
  "File view: renders units as source text, with layout from zprint."
  (:require [robertluo.clodolt.syntax :as syntax]
            [zprint.core :as zp]))

(def default-options
  "Viewer preference: zprint options merged over zprint's defaults."
  {:map {:comma? false}})

(def ^:private enforced-options
  "Options that keep the rendered text syntactically identical to the units;
  they override any viewer preference."
  {:comment {:wrap? false}})

(defn- unit->str
  "Code items are separated by a blank line; a standalone comment sits directly
  above the item it documents; a trailing comment stays on its line."
  [{:keys [items]}]
  (let [sb (StringBuilder.)]
    (doseq [[prev {:keys [tag trailing?] :as item}] (map vector (cons nil items) items)]
      (when prev
        (.append sb (cond (and (= :comment tag) trailing?) " "
                          (and (= :comment (:tag prev)) (not (:trailing? prev))) "\n"
                          :else "\n\n")))
      (.append sb (syntax/node->str item)))
    (str sb)))

(defn render
  "Renders units to source text using zprint `options`."
  ([units] (render units default-options))
  ([units options]
   (let [text (apply str (interpose "\n\n" (map unit->str units)))]
     (zp/zprint-file-str (str text "\n") "clodolt"
                         (merge-with merge options enforced-options)))))
