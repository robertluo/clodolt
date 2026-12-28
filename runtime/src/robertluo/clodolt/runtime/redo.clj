(ns robertluo.clodolt.runtime.redo
  "What a process that runs one graph is to evaluate again to run another
  (docs/ai.md, section 10), or why it cannot get there: then a new one is
  started. The rule is that it must end up as a new process would; where that
  is not known to hold, it is given up, which is always right and only slow.

  Evaluated again are the units that read otherwise, those that ran code that
  did at load time, and those expanded by a macro that did. A function that
  calls another is not: it finds the other by its var."
  (:require [clojure.set :as set]
            [robertluo.clodolt :as clodolt]))

;; ---------------------------------------------------------------------------
;; What there is to know of a unit

(defn- var-name [g id]
  (let [{:keys [ns name]} (get-in g [:vars id])]
    (when name (str (get-in g [:namespaces ns :name]) "/" name))))

(defn- nodes [x] (tree-seq :children :children x))

(defn- code-children [node] (remove #(= :comment (:tag %)) (:children node)))

(defn- bare "`node` without the metadata put on it." [node]
  (if (#{:meta :meta*} (:tag node)) (recur (last (code-children node))) node))

(defn- referred
  "The vars that `node` refers to."
  [node]
  (for [n (nodes node) :when (= :reference (:role n)), v (cons (:target-var n) (:derived n)) :when v] v))

(defn- head-name [g form]
  (when (= :list (:tag form))
    (let [head (first (code-children form))]
      (or (var-name g (:target-var head)) (:value head)))))

(def ^:private functions #{"clojure.core/defn" "clojure.core/defn-" "clojure.core/defmacro" "clojure.test/deftest" "clojure.test/deftest-"})

(def ^:private passive "What runs no code of the project as it loads." #{"ns" "clojure.core/ns" "clojure.core/declare" "clojure.core/comment" "set!"})

(def ^:private types #{"clojure.core/defrecord" "clojure.core/deftype" "clojure.core/defprotocol" "clojure.core/definterface"})

(defn- before-arguments
  "The nodes of function definition `form` that are evaluated as it is
  defined: metadata, its attributes."
  [form]
  (let [[_ nm & more] (code-children form)]
    (cons nm (take-while #(not (#{:vector :list} (:tag (bare %)))) more))))

(defn- form-facts
  "Of top-level form `form`: `:runs`, the vars whose code may run as it loads;
  `:once`, that evaluating it again is not as evaluating it once; `:sets`, the
  compiler settings it makes; `:methods`, those it adds; `:marks`, the
  namespaces it does something to besides its own, :any when not known."
  [g anchor? form]
  (let [head (head-name g form)
        macros (filter #(get-in g [:vars % :macro?]) (referred form))]
    (cond
      (= "set!" head) {:sets [form]}
      (passive head) {}
      (functions head) {:runs (concat macros (mapcat referred (before-arguments form)))}
      (types head) {:runs macros :once true}
      (= "clojure.core/defmethod" head)
      (let [[_ multi dispatch] (code-children form)]
        {:runs macros :methods [[(:target-var multi) dispatch]]
         :marks [(or (get-in g [:namespaces (get-in g [:vars (:target-var multi) :ns]) :name]) :any)]
         ;; what it is added for may be another value next time
         :once (boolean (seq (referred dispatch)))})
      (= "clojure.test/use-fixtures" head) {:runs (referred form)}
      (#{"clojure.core/defmulti" "clojure.core/defonce"} head) {:runs (referred form) :once true}
      ;; a definition, by `def` or a macro of whatever make; anything else is for what it does
      :else {:runs (referred form) :once (not anchor?) :marks (when-not anchor? [:any])})))

(defn- provided
  "Of the `units` of graph `g`, by id: the vars each defines, `:own`, and those
  it is a part of, `:part`: the multimethod of a method, the methods of a
  protocol it implements. What uses either depends on it."
  [g units]
  (let [own (reduce (fn [m [id v]] (cond-> m (:unit v) (update (:unit v) (fnil conj #{}) id))) {} (:vars g))
        heads (fn [{:keys [items]}] (into #{} (keep #(head-name g %)) items))
        protocols (into {} (for [u units :when ((heads u) "clojure.core/defprotocol")] [(:var u) (own (:id u))]))]
    (into {} (for [{:keys [id kind var items] :as u} units]
               [id {:own (own id #{})
                    :part (cond (= :method kind) #{var}
                                (or (= :extend kind) (some (heads u) ["clojure.core/defrecord" "clojure.core/deftype"]))
                                (into #{} (comp (mapcat referred) (mapcat protocols)) items)
                                :else #{})}]))))

(defn- unit-facts [g has declared {:keys [id name] :as code} file]
  (let [{:keys [kind items anchor macros] :as u} (get-in g [:units id])
        forms (keep-indexed (fn [i x] (when-not (= :comment (:tag x))
                                        (form-facts g (and (= i anchor) (= :def kind)) x)))
                            items)
        uses (into (set macros) (mapcat referred) items)
        {:keys [own part]} (has id)]
    {:id id :name name
     ;; what it is evaluated from: also what its names stand for
     :reads [(:text code) name kind file
             (into #{} (map #(var-name g %)) uses)
             (into #{} (keep #(get-in g [:namespaces (:target-ns %) :name])) (mapcat nodes items))]
     :uses uses :own own :part part
     :own-names (into #{} (keep #(get-in g [:vars % :name])) own)
     :runs (into (set macros) (mapcat :runs) forms)
     :once (boolean (some :once forms))
     :sets (into [] (mapcat :sets) forms)
     :methods (into #{} (mapcat :methods) forms)
     :marks (into #{} (mapcat :marks) forms)
     ;; the reader calls what its tags stand for
     :tagged? (boolean (re-find #"#[A-Za-z][\w.*+!?<>=-]*/" (str (:text code))))
     :names (into #{} (map #(var-name g %)) (concat own (declared u)))}))

(defn- declared-in
  "The vars unit `u` declares."
  [g u]
  (into #{} (comp (filter #(= "clojure.core/declare" (head-name g %))) (mapcat (comp rest referred))) (:items u)))

(defn- ahead
  "The uses of vars of their own namespace, [unit var], that come before
  anything says those exist: with `units` in this order."
  [units declared]
  (let [at (into {} (for [[i u] (map-indexed vector units), v (:own u)] [v i]))]
    (loop [i 0, known #{}, out #{}]
      (if-let [{:keys [id uses]} (nth units i nil)]
        (let [known (into known (declared id))]
          (recur (inc i) known (into out (for [v uses :when (and (> (at v -1) i) (not (known v)))] [id v]))))
        out))))

(defn facts
  "What there is to know of graph `g`, of which `code` (`process/code`) can be
  loaded: {:units {id facts} :spaces {ns {:order ids :ahead :needs nses}}}."
  [g code]
  (let [has (provided g (map (comp #(get-in g [:units %]) :id) (mapcat :units (vals code))))
        declared (partial declared-in g)
        named (into #{} (map :ns) (vals code))
        ;; by a unit of it: another namespace, on no classpath of its, may have its name
        space-of (into {} (for [{:keys [ns units]} (vals code)] [ns (get-in g [:files (some #(get-in g [:units (:id %) :file]) units) :ns])]))
        spaces (for [{:keys [ns file units]} (vals code)]
                 [ns (mapv #(unit-facts g has declared % file) units)])]
    {:units (into {} (for [[ns us] spaces, u us] [(:id u) (assoc u :ns ns)]))
     :spaces (into {} (for [[ns us] spaces]
                        [ns {:order (mapv :id us)
                             :ahead (ahead us #(declared (get-in g [:units %])))
                             :needs (into #{} (comp (keep :edge) (remove #(= :as-alias (:alias-kind %))) (remove :macros?) (filter #(clodolt/holds? % :clj))
                                                    (map #(get-in g [:namespaces (:target %) :name])) (filter named))
                                          (get-in g [:requires (space-of ns)]))}]))}))

;; ---------------------------------------------------------------------------
;; From one graph to another

(defn in-order
  "Namespaces `nses` and what they need, each after what it needs; nil when they
  need each other in a circle."
  [spaces nses]
  (letfn [(visit [{:keys [done path] :as acc} n]
            (cond (nil? acc) nil
                  (done n) acc
                  (path n) nil
                  :else (some-> (reduce visit (update acc :path conj n) (sort (get-in spaces [n :needs])))
                                (assoc :path path)
                                (update :done conj n)
                                (update :order conj n))))]
    (:order (reduce visit {:done #{} :path #{} :order []} (sort nses)))))

(defn- depends
  "The vars whose doing may be other when that of the units `seeds` is, `units`
  being what may depend on them."
  [units seeds]
  (let [users (reduce (fn [m [v u]] (update m v (fnil conj []) u)) {} (for [u units, v (:uses u)] [v u]))
        gives #(set/union (:own %) (:part %))]
    (loop [seen (into #{} (mapcat gives) seeds), todo (vec seen)]
      (if-let [v (peek todo)]
        (let [more (into #{} (comp (mapcat gives) (remove seen)) (users v))]
          (recur (into seen more) (into (pop todo) more)))
        seen))))

(defn- sharing
  "`again` with the units that define or declare a var one of them does: a
  `declare` evaluated alone takes from a definition what is known of it."
  [units again]
  (loop [again again]
    (let [names (into #{} (mapcat :names) (filter (comp again :id) units))
          more (into again (comp (filter #(some names (:names %))) (map :id)) units)]
      (if (= more again) again (recur more)))))

(defn- not-again
  "Why unit `was`, evaluated once, cannot be as `is`, nil when it is gone."
  [was is]
  (cond (:once was) "is not to be evaluated twice"
        (not= (:sets was) (:sets is [])) "sets how the compiler works"
        (not (set/subset? (:methods was) (:methods is #{}))) "had a method that is no more"))

(defn needed
  "Namespaces `nses` and what they need."
  [spaces nses]
  (loop [seen (set nses), todo (vec seen)]
    (if-let [n (peek todo)]
      (let [more (remove seen (get-in spaces [n :needs]))]
        (recur (into seen more) (into (pop todo) more)))
      seen)))

(defn stranger
  "A namespace loaded in `held` that would not be, were only `nses` asked for,
  and that does something to those that would; nil when there is none."
  [held now nses]
  (let [wanted (needed (:spaces now) nses)]
    (some (fn [{:keys [ns marks]}] (when (and (not (wanted ns)) (some #(or (= :any %) (wanted %)) marks)) ns))
          (vals (:units held)))))

(defn plan
  "How a process that holds `held`, {:units :spaces} as `facts` tells but of
  what was evaluated, `:loaded` being the namespaces, comes to `now`, the facts
  of another graph: {:again [[ns ids]] in order, :dropped [[ns name]], vars that
  are no more, :gone, namespaces that are not}, or {:restart why}. A held unit
  that is `:stale` failed last time, or was not reached."
  [held now]
  (let [{:keys [loaded]} held
        gone-spaces (set (remove (:spaces now) loaded))
        kept (set/difference loaded gone-spaces)
        order (in-order (:spaces now) kept)
        units (for [n order :when (kept n), id (get-in now [:spaces n :order])] (get-in now [:units id]))
        here (into #{} (map :id) units)
        was #(get-in held [:units %])
        gone (remove (comp here :id) (vals (:units held)))
        changed (filter #(let [w (was (:id %))] (or (nil? w) (:stale w) (not= (:reads w) (:reads %)))) units)
        reached (depends units changed)
        again (if (or (seq changed) (seq gone))
                (sharing units (into (into #{} (map :id) changed)
                                     (comp (filter #(or (:tagged? %) (some reached (:runs %)))) (map :id))
                                     units))
                #{})
        moved? (fn [n] (let [both #(filterv (set (get-in % [:spaces n :order])) (get-in %2 [:spaces n :order]))]
                         (not= (both now held) (both held now))))
        names (into #{} (for [u units, n (:own-names u)] [(:ns u) n]))
        why (or (when-not (or order (empty? kept)) "Namespaces depend on each other in a circle")
                (some (fn [u] (when-let [w (not-again u nil)] (str (:name u) ", which is gone, " w))) gone)
                (some (fn [{:keys [id name sets] :as u}]
                        (if-let [w (was id)]
                          (when-let [y (not-again w u)] (str name " " y))
                          (when (seq sets) (str name " sets how the compiler works"))))
                      (filter (comp again :id) units))
                (some (fn [n] (cond (moved? n) (str "The order of " n " is another")
                                    (seq (set/difference (get-in now [:spaces n :ahead]) (get-in held [:spaces n :ahead])))
                                    (str n " uses a var before its definition")))
                      kept))]
    (if why
      {:restart why}
      {:again (vec (for [n order :let [ids (filterv again (get-in now [:spaces n :order]))] :when (and (kept n) (seq ids))] [n ids]))
       :dropped (vec (sort (distinct (for [u (vals (:units held)) :when (kept (:ns u)), n (:own-names u) :when (not (names [(:ns u) n]))] [(:ns u) n]))))
       :gone (vec (sort gone-spaces))})))

(defn after
  "`held` when namespaces `loaded` were loaded besides, and units `done`
  evaluated again, of those planned in `again`, all as `now` tells."
  [held now {:keys [again loaded done]}]
  (let [nses (into (set (filter (:spaces now) (:loaded held))) loaded)
        done (into (set done) (mapcat #(get-in now [:spaces % :order])) loaded)
        due (into #{} (mapcat second) again)]
    {:loaded nses
     :spaces (select-keys (:spaces now) nses)
     :units (into {} (for [n nses, id (get-in now [:spaces n :order])
                           :let [was (get-in held [:units id])
                                 u (cond (done id) (get-in now [:units id])
                                         (due id) (some-> was (assoc :stale true))
                                         :else was)]
                           :when u]
                       [id u]))}))
