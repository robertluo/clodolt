(ns robertluo.clodolt.web.brought
  "Pages that a project brings itself (docs/views.md): what says that something
  is one, what it asks for, and how what it draws becomes a page's. Pure; its
  code is run by `web.interpreter`."
  (:require [clojure.string :as str]))

(def kind
  "The kind by which a project says which of its definitions are a view: to be
  written into a change, `[:kinds nil (assoc kind :change/id c)]`."
  {:kind/name :views
   :kind/attributes {:view/name {:type :string :required? true}
                     :view/draw {:type [:ref :var/id]}
                     :view/pull {:type [:ref :var/id]}
                     :view/shows {:type :keyword}}})

(defn- fits?
  "Whether what a project declares as `:views` is that `kind`: with all of its
  attributes, and what more it likes."
  [declared]
  (every? (fn [[a {:keys [type]}]] (= type (get-in declared [:kind/attributes a :type]))) (:kind/attributes kind)))

(defn views
  "The views among what a project declares, `own/index`, by name."
  [{:keys [kinds by-kind]}]
  (when (some-> (:views kinds) fits?)
    (sort-by (juxt :view/name (comp str :view/id)) (:views by-kind))))

(defn standing-in
  "The view of `views` that stands in for the plain page of kind `k`."
  {:examples {[[{:view/name "a"} {:view/name "b" :view/shows :tickets}] :tickets] {:view/name "b" :view/shows :tickets}
              [[{:view/name "a"}] :tickets] nil}}
  [views k]
  (first (filter #(= k (:view/shows %)) views)))

(defn- brief [x] (let [s (binding [*print-namespace-maps* false] (pr-str x))] (if (< 60 (count s)) (str (subs s 0 60) "…") s)))

;; ---------------------------------------------------------------------------
;; What it asks for, and writes

(def ^:private of-no-change
  "What is not looked up in a change."
  #{:changes :branches :operations :project :grants})

(defn unreadable
  "Why `pattern`, a view's, cannot be asked, or nil."
  {:examples {['{:tickets {{} ?ts} :branches ?bs}] nil
              ['[?ts]] "What it pulls is no map, {:tickets {{} ?tickets}}"
              ['{:tickets {[nil {}] ?t}}] "It only reads: :tickets has what is no lookup, [nil {}]"}}
  [pattern]
  (if-not (and (map? pattern) (every? keyword? (keys pattern)))
    "What it pulls is no map, {:tickets {{} ?tickets}}"
    (first (for [[coll of] pattern :when (map? of), q (keys of) :when (not (map? q))]
             (str "It only reads: " coll " has what is no lookup, " (pr-str q))))))

(defn asked
  "`pattern`, a view's, as it is asked of change `c`: each lookup in it."
  {:examples {['{:tickets {{} ?ts} :vars {{:var/id 1} ?v} :branches ?bs} "c"]
              '{:tickets {{:change/id "c"} ?ts} :vars {{:var/id 1 :change/id "c"} ?v} :branches ?bs}
              ['{:tickets {{:change/id "d"} ?ts} :branches {{:branch/name "main"} ?b}} "c"]
              '{:tickets {{:change/id "d"} ?ts} :branches {{:branch/name "main"} ?b}}}}
  [pattern c]
  (into {} (for [[coll of] pattern]
             [coll (if (and (map? of) (not (of-no-change coll)))
                     (update-keys of #(merge {:change/id c} %))
                     of)])))

(defn unwritable
  "Why `effects`, a view's, cannot be done, or nil."
  {:examples {[[[:tickets nil {:ticket/title "a"}] [:tickets {:ticket/id 1} nil]]] nil
              [[]] "What is written is a list of [collection query value], and no []"
              [[:tickets nil {}]] "What is written is a list of [collection query value], and no [:tickets nil {}]"}}
  [effects]
  (when-not (and (sequential? effects) (seq effects)
                 (every? (fn [e] (and (sequential? e) (= 3 (count e)) (keyword? (first e)) (every? #(or (nil? %) (map? %)) (rest e)))) effects))
    (str "What is written is a list of [collection query value], and no " (brief effects))))

(defn written
  "`effects`, a view's, as they are done to change `c`: each what it says of
  it."
  {:examples {[[[:tickets nil {:ticket/title "a"}] [:tickets {:ticket/id 1} nil] [:branches {:branch/name "b"} nil]] "c"]
              [[:tickets nil {:change/id "c" :ticket/title "a"}] [:tickets {:change/id "c" :ticket/id 1} nil] [:branches {:branch/name "b"} nil]]}}
  [effects c]
  (mapv (fn [[coll q v]]
          (cond (of-no-change coll) [coll q v]
                q [coll (merge {:change/id c} q) v]
                :else [coll nil (merge {:change/id c} v)]))
        effects))

(defn data
  "What a view is given of `bindings`, what its pattern took."
  {:examples {['{ts [1]}] {:ts [1]}, [nil] {}}}
  [bindings]
  (update-keys (or bindings {}) keyword))

(defn missing
  "Of `outside`, the names of others that a view's code uses, those not
  `known?` to what runs it."
  {:examples {[#{"clojure.core/map"} [{:excerpt/name "clojure.core/map"} {:excerpt/name "m/f" :excerpt/by ["a/b"]}]]
              [{:excerpt/name "m/f" :excerpt/by ["a/b"]}]}}
  [known? outside]
  (vec (remove (comp known? :excerpt/name) outside)))

;; ---------------------------------------------------------------------------
;; What it draws

(defn- refuse [& said] (throw (ex-info (apply str said) {:type ::hiccup})))

(defn- class-name? [x] (or (nil? x) (keyword? x) (symbol? x) (and (string? x) (not (re-find #"\s" x)))))

(defn- unfit
  "The attribute of `attrs` that no element can have so, [name value], or nil:
  a page with one would not be drawn at all."
  [attrs]
  (some (fn [[k v :as a]]
          (when-not (and (keyword? k)
                         (case k
                           :class (or (string? v) (class-name? v) (and (coll? v) (every? class-name? v)))
                           :style (or (nil? v) (string? v) (and (map? v) (every? keyword? (keys v))))
                           :on (or (nil? v) (map? v))
                           true))
            a))
        attrs))

(defn- acting
  "Attributes `attrs`, what is done in them by `action`."
  [action attrs]
  (when-let [[k v] (unfit attrs)] (refuse "No element has " (brief k) " as " (brief v)))
  (cond-> attrs
    (map? (:on attrs))
    (update :on update-vals
            (fn [actions]
              (cond (or (nil? actions) (fn? actions)) actions
                    (and (sequential? actions) (every? vector? actions)) (mapv action actions)
                    :else (refuse "What is done is a list of actions, [[:ui/set :a 1]], and no " (brief actions)))))))

(defn page
  "What a view drew, `x`, as the hiccup of a page. `:link` answers a link from
  what it is to and what is in it, `:text` what a text is drawn as, `:action` a
  page's action for a view's. Throws where `x` is no hiccup."
  {:examples {[{:action (fn [a] [:did a])} [:p {:on {:click [[:ui/set :a 1]]}} "a" 1 nil [:b :c] (list [:i])]]
              [:p {:on {:click [[:did [:ui/set :a 1]]]}} "a" "1" nil [:b ":c"] [[:i]]]
              [{:link (fn [to body] [:a to body])} [:clodolt/link {:to {:var/id 1}} "x"]] [:a {:var/id 1} ["x"]]
              [{:text (fn [t] [:span t])} [:div [:clodolt/text ["a" {:name "b"}]]]] [:div [:span ["a" {:name "b"}]]]}}
  [{:keys [link text action] :as fns} x]
  (cond
    (or (nil? x) (boolean? x)) nil
    (string? x) x
    (vector? x)
    (let [[tag & more] x
          attrs (when (map? (first more)) (first more))
          body (if attrs (rest more) more)
          drawn #(mapv (partial page fns) body)]
      (cond
        (not (keyword? tag)) (refuse "An element begins with what it is, [:p …], and not as " (brief x))
        (= :clodolt/link tag) (link (:to attrs) (drawn))
        (= :clodolt/text tag) (text (first body))
        (namespace tag) (refuse "There is no element " tag ": there are :clodolt/link and :clodolt/text")
        :else (into (if attrs [tag (acting action attrs)] [tag]) (drawn))))
    (sequential? x) (doall (map (partial page fns) x))
    :else (str x)))

(defn action
  "The page's action for `a`, a view's; `(route-of x)` is the route of what
  `:go` names."
  {:examples {[{} [:ui/set :state :open]] [:view/set :state :open]
              [{{:var/id 1} {:page :var}} [:go {:var/id 1}]] [:navigate {:page :var}]
              [{} [:go {:var/id 1}]] [:view/refused "Nothing is there to go to: {:var/id 1}"]
              [{} [:transact [[:tickets {:ticket/id 1} nil]]]] [:view/transact [[:tickets {:ticket/id 1} nil]]]
              [{} [:transact 1]] [:view/refused "What is written is a list of [collection query value], and no 1"]
              [{} [:project/trust]] [:view/refused "A view does :ui/set, :go and :transact, and no [:project/trust]"]}}
  [route-of [kind x v :as a]]
  (case kind
    :ui/set [:view/set x v]
    :go (if-let [r (route-of x)] [:navigate r] [:view/refused (str "Nothing is there to go to: " (brief x))])
    :transact (if-let [no (unwritable x)] [:view/refused no] [:view/transact x])
    [:view/refused (str "A view does :ui/set, :go and :transact, and no " (brief a))]))

(defn told
  "What is said of `error`, {:message :at :missing}, of a view that is not
  drawn."
  {:examples {[{:message "No."}] "No"
              [{:message "No" :at "a/f"}] "No (in a/f)"
              [{:message "No" :at "a/f" :missing [{:excerpt/name "m/g" :excerpt/by ["a/f" "a/h"]}]}]
              "No (in a/f). Not known to what draws it: m/g, used by a/f, a/h"}}
  [{:keys [message at missing]}]
  (str (str/replace message #"\.$" "") (when at (str " (in " at ")"))
       (when (seq missing)
         (str ". Not known to what draws it: "
              (str/join "; " (for [{:excerpt/keys [name by]} missing] (str name ", used by " (str/join ", " by))))))))
