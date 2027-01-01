(ns robertluo.clodolt.clojure.platforms
  "Where code runs. A graph may say which platforms its project is for, under
  :platforms, by name; with no such key it is for the JVM alone:

    {:name :clj|:cljs|:bb :in #{\"web\"}}

  `:name` may be one CloDolt knows nothing of, as :cljr: nothing is run for it.
  `:in`, which it may have, are the directories whose code the platform is for;
  without it, it is for all."
  (:require [clojure.string :as str]))

(def names "The platforms code runs on here, in the order they are told." [:clj :cljs :bb])

(defn ordered
  "Platforms `ns` in the order they are told: those not known here last."
  {:examples {[[:jolt :bb :cljr :clj]] [:clj :bb :cljr :jolt]}}
  [ns]
  (concat (filter (set ns) names) (sort (remove (set names) ns))))

(defn listed
  "The platforms declared in graph `g`, in order."
  [g]
  (map (:platforms g) (ordered (keys (:platforms g)))))

(defn- place-in
  "Which of its directories the file at `path` is in, the innermost, as {:directory},
  or {} where the platform is for all code; nil when it is not for that."
  {:examples '{[{:name :clj} "a.clj"] {}
               [{:name :clj :in #{"web" "b"}} "web/a.clj"] {:directory "web"}
               [{:name :clj :in #{"web" "web/in"}} "web/in/a.clj"] {:directory "web/in"}
               [{:name :clj :in #{"web"}} "website/a.clj"] nil
               [{:name :clj :in #{"web"}} "a/web/a.clj"] nil}}
  [{:keys [in]} path]
  (if (empty? in)
    {}
    (when-let [dirs (seq (filter #(str/starts-with? path (str % "/")) in))] {:directory (last (sort-by count dirs))})))

(defn running
  "Where what is in the file at `path` of graph `g` runs, `on` being the platforms
  that read it: those of them that the project is for, [{:name :directory}], with the
  directory it says so of. It is for the JVM when it says nothing;
  one only for platforms not known here runs nowhere."
  [g path on]
  (for [{:keys [name] :as p} (or (seq (listed g)) [{:name :clj}])
        :let [place (place-in p path)]
        :when (and (some #{name} names) (some #{name} on) place)]
    (assoc place :name name)))
