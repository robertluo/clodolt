(ns robertluo.clodolt.web.search
  "What the search box finds: in a change its namespaces, vars and files, in a
  project its branches and changes. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.code :as code]))

(def at-most 12)

(defn asked
  "What `text`, in the search box, asks for, in lower case; nil when that is too
  little to go by."
  {:examples {[" Merge "] "merge", ["m"] nil, [nil] nil}}
  [text]
  (let [q (str/lower-case (str/trim (or text "")))] (when (<= 2 (count q)) q)))

(defn- nearness
  "How near what is called `label`, `own` being the last part of it, is to the
  words asked for, `q`, in lower case: the less the nearer, nil when it is not
  in it."
  {:examples {["merge" "a.merge" "merge"] 0, ["merge" "a.merge-test" "merge-test"] 1, ["merge" "a/do-merge" "do-merge"] 2
              ["merge" "merge/b.clj" "b.clj"] 3, ["b.c" "a/B.clj" "B.clj"] 1, ["x" "a" "a"] nil}}
  [q label own]
  (let [[label own] (map str/lower-case [label own])]
    (cond (= q own) 0
          (str/starts-with? own q) 1
          (str/includes? own q) 2
          (str/includes? label q) 3)))

(defn in-project
  "What `q` finds in a project with `branches`: those called so, then of
  `changes`, which the server found, the others: [{:change id :label or
  :description :hint}]."
  {:examples {[[{:branch/name "main" :branch/change "a"} {:branch/name "b" :branch/change "c"}]
               [{:change/id "k" :change/description "To main"} {:change/id "a"}] "MAI"]
              [{:change "a" :label "main" :hint "branch"} {:change "k" :description "To main" :hint "k"}]
              [[{:branch/name "b" :branch/change "c"}] [] ""] []}}
  [branches changes q]
  (if-let [q (asked q)]
    (let [named (for [{:branch/keys [name change]} branches :when (str/includes? (str/lower-case name) q)] {:change change :label name :hint "branch"})
          there (into #{} (map :change) named)]
      (into [] (take at-most)
            (concat named (for [{:change/keys [id description]} changes :when (not (there id))]
                            {:change id :description description :hint (subs id 0 (min 8 (count id)))}))))
    []))

(defn found
  "What `q` finds in the change of code index `ix` with `files`, as
  `files/listed` has them: [{:label :hint :route}], the nearest first, a file
  not where its namespace is found."
  [ix files q]
  (let [asks? (asked q), q (or asks? "")
        near (fn [order label own hit] (when-let [n (nearness q label own)] (assoc hit :label label :rank [n order (count label) label])))
        nses (keep (fn [{n :ns/name}] (near 0 n (last (str/split n #"\.")) {:hint "namespace" :route {:page :ns :ns n}}))
                   (code/project-namespaces ix))
        there (into #{} (map :label) nses)
        of-files (keep (fn [{:keys [path route ns]}]
                         (when-not (there (:ns/name ns)) (near 1 path (last (str/split path #"/")) {:hint "file" :route route})))
                       files)
        vars (keep (fn [{n :var/name :as v}]
                     (when-not (:var/external? v)
                       (let [in (:ns/name (code/ns-of-var ix v))] (near 2 n n {:hint in :route {:page :var :ns in :name n}}))))
                   (vals (:var-by-id ix)))]
    (when asks?
      (mapv #(dissoc % :rank) (take at-most (sort-by (juxt :rank :hint) (concat nses of-files vars)))))))
