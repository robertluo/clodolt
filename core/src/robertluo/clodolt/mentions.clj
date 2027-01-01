(ns robertluo.clodolt.mentions
  "What the things of a project's own kinds, its docs say, tell of its code:
  which are to be read again after a change, and which name what is not
  there. Pure (docs/data-model.md, Kinds)."
  (:require [clojure.string :as str]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.prose :as prose]))

(defn- line
  "The first line of `s` that says something, nil for none."
  {:examples {["\n a\nb"] "a", [" "] nil, [nil] nil}}
  [s]
  (some->> s str/split-lines (remove str/blank?) first str/trim))

(defn caller
  "`(fn [kind entity])`: what to call an entity of graph `g`: its :title or :name,
  else the first text it has, else the start of its id; what is in a file after
  the path of that."
  [g]
  (let [name-of (prose/namer g)
        own (fn [n e]
              (let [attributes (get-in g [:kinds n :attributes])
                    texts (for [[a {:keys [type many?]}] (sort-by (fn [[a]] [(case (name a) "title" 0 "name" 1 2) (str a)]) attributes)
                                :when (and (#{:string :text} type) (not many?) (get e a))]
                            (line (cond->> (get e a) (= :text type) (prose/spelled name-of))))]
                (or (first (remove nil? texts)) (subs (str (get e (kinds/id-in e))) 0 8))))
        in (delay (into {} (for [[n k] (:kinds g) :when (:format k), e (vals (get-in g [:entities n]))
                                 v (vals e) :when (vector? v), link v :when (map? link)]
                             [link (get e (kinds/path-key k))])))]
    (fn [n e]
      (let [path (@in (kinds/entity-link e))]
        (str (when path (str path ": ")) (own n e))))))

(defn called
  "The vars of graph `g` that the project's views call: of their attributes, those
  that are no text."
  [g]
  (for [e (vals (get-in g [:entities :views])), [a v] e :when (not= :text (get-in g [:kinds :views :attributes a :type]))
        l (kinds/links v) :when (map? l) :let [id (:var/id l)] :when id]
    id))

(defn- of-kinds "The entities of graph `g`, in order: [[kind entity]]." [g]
  (for [n (kinds/names g), [_ e] (sort-by key (get-in g [:entities n]))] [n e]))

(defn- in-order [found] (vec (sort-by (juxt (comp str :kind) :name (comp str :in)) found)))

(defn to-reread
  "The entities of graph `after` that refer to a var whose doing changed, one of
  `touched`, links, or in graph `before` to what is gone, told as [{:in :kind
  :name :about [name]}]. A namespace changes with all that is in it: naming
  one in a text says little of that, so there only its going counts."
  [before after touched]
  (let [there? (kinds/there? after), call (caller after), [was now] (map prose/namer [before after])
        code? (fn [l] (or (:var/id l) (:ns/id l)))]
    (in-order
     (for [[n e] (of-kinds after)
           :let [old (get-in before [:entities n (get e (kinds/id-in e))])
                 text? (fn [a] (= :text (get-in after [:kinds n :attributes a :type])))
                 hit (concat (for [[a v] e :when (kinds/refers? after n a), l (kinds/links v) :when (map? l) :let [l (dissoc l :short)] :when (and (touched l) (or (:var/id l) (not (text? a))))] (now l))
                             (for [[a v] old :when (kinds/refers? before n a), l (kinds/links v) :when (map? l) :let [l (dissoc l :short)] :when (and (code? l) (not (there? l)))] (was l)))]
           ;; one written here was written knowing
           :when (and old (seq hit))]
       {:in (kinds/entity-link e) :kind n :name (call n e) :about (vec (sort (distinct hit)))}))))

(defn- lacking
  "`(fn [name])`: whether `name`, between backticks in a text of graph `g`, is said as
  what is there is, and is nothing: `util/gone`, `util` being a namespace of the
  project's, or `a.b.gone`, where there is an `a.b` or what is in it. Not what
  is a path in the project."
  [g]
  (let [find (prose/finder g)
        own (map :name (remove :external? (vals (:namespaces g))))
        parts (fn [s] (str/split s #"\."))
        ends (into #{} (mapcat #(map (partial str/join ".") (take-while seq (iterate rest (parts %))))) own)
        starts (into #{} (mapcat #(map (partial str/join ".") (drop 2 (reductions conj [] (parts %))))) own)
        paths (delay (str/join "\n" (map #(str "/" % "/") (concat (map :path (vals (:files g))) (keys (:assets g)) (kinds/file-paths g)))))]
    (fn [s]
      (and (not (find s))
           (if-let [[_ n] (re-matches #"([\w.*+!?<>=$%&|-]+)/([^\s/.,;:()\[\]{}\"'`]+)" s)]
             (and (ends n) (not (str/ends-with? s "*")) (not (str/includes? @paths (str "/" s "/"))))
             (when (re-matches #"[a-z][\w-]*(\.[\w-]+)+" s)
               (let [up (str/join "." (butlast (parts s)))]
                 (and (starts up) (not (starts s))))))))))

(defn dead-names
  "The names in the texts of graph `g` that are said as those of its code are, and
  are nothing's: [{:in :kind :name :attribute :names}]. What they were, or whether
  they are meant so, is for a person to say. Of a library's names nothing is
  said."
  [g]
  (let [lacks? (lacking g), call (caller g), spelled (partial prose/spelled (prose/namer g))]
    (in-order
     (for [[n e] (of-kinds g)
           [a {:keys [type]}] (sort-by key (get-in g [:kinds n :attributes])) :when (and (= :text type) (get e a))
           :let [names (filterv lacks? (distinct (prose/named (spelled (get e a)))))] :when (seq names)]
       {:in (kinds/entity-link e) :kind n :name (call n e) :attribute a :names names}))))
