(ns clodolt.core
  (:require [rewrite-clj.zip :as z]))

(defn top-level-forms
  "Parses Clojure source text and returns the top-level forms as strings."
  [source]
  (->> (z/of-string source)
       (iterate z/right)
       (take-while some?)
       (mapv z/string)))
