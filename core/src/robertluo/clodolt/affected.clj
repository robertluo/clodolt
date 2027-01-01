(ns robertluo.clodolt.affected
  "What a change affects, with what is no code: the decisions and platforms kept
  with it, and what the things of a project's own kinds tell of it. Of the code,
  and how a thing differs, see `robertluo.clodolt.clojure.affected`."
  (:require [robertluo.clodolt.clojure.affected :as code]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.mentions :as mentions]
            [robertluo.clodolt.platforms :as platforms]))

(defn- decisions-changed [before after]
  (for [id (sort (set (mapcat (comp keys :decisions) [before after])))
        :let [[a b] (map #(get-in % [:decisions id]) [before after])]
        :when (not= a b)]
    {:in {:decision/id id} :name (:name (or b a)) :file decisions/path
     :how (cond (nil? a) #{:added} (nil? b) #{:removed}
                (= (dissoc a :name) (dissoc b :name)) #{:renamed}
                :else #{:body})}))

(defn- platforms-changed [before after]
  (for [n (platforms/of-both before after)
        :let [[a b] (map #(get-in % [:platforms n]) [before after])]
        :when (not= a b)]
    {:in {:platform/name n} :name (str n) :file platforms/path
     :how (cond (nil? a) #{:added} (nil? b) #{:removed} :else #{:body})}))

(defn- to-reread
  "What of `after` is about something `touched`, #{[:var id] [:ns id]}, whose doing
  changed, or that is gone: its `:decisions`, and `:entities` of the project's
  kinds."
  [before after touched]
  {:entities (mentions/to-reread before after (into #{} (map (fn [[k id]] {(if (= :var k) :var/id :ns/id) id})) touched))
   :decisions
   (vec (for [{:keys [id name why about]} (sort-by :name (vals (:decisions after)))
              :let [was (get-in before [:decisions id :about])
                    gone (when was (remove (partial decisions/there? after) was))
                    hit (concat (map (partial decisions/name-of after) (filter touched about))
                                (map (partial decisions/name-of before) gone))]
              ;; one written here was written knowing
              :when (and was (seq hit))]
          {:in {:decision/id id} :name name :why why :about (vec (sort (distinct (map str hit))))}))})

(defn affected
  "What graph `after` has different from graph `before`, and what in `after`
  depends on it: `:changed`, `:direct`, `:reached` and `:tests` as of its code, the
  decisions and platforms changed among the first, and

    :decisions [{:in :name :why :about}], those about something whose doing
              changed, `:about` naming it: whether they still hold is to be
              read again
    :entities [{:in :kind :name :about}], those of the project's own kinds,
              sections of its docs say, that refer to such a thing"
  [before after]
  (let [{:keys [touched] :as of-code} (code/affected before after)]
    (-> (dissoc of-code :touched)
        (update :changed into (concat (decisions-changed before after) (platforms-changed before after)))
        (merge (to-reread before after touched)))))
