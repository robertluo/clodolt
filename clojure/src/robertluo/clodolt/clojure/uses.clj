(ns robertluo.clodolt.clojure.uses
  "What a unit uses: what it refers to, and what it may use besides, by names
  that are resolved to nothing. The analyzer does not follow names in a macro it
  knows nothing of, so one there may be a use. What tests reach (`reach`) and what a
  change affects (`affected`) both count it: to tell of less than is used is wrong
  unseen, to tell of more only costs."
  (:require [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.syntax :as syntax]
            [robertluo.clodolt.clojure.twins :as twins]))

(defn nodes "`x` and all that is in it." [x] (tree-seq :children :children x))
(defn all-nodes [u] (mapcat nodes (:items u)))
(defn space "The name of namespace `id`." [g id] (get-in g [:namespaces id :name]))
(defn var-name [g id] (let [{:keys [ns name]} (get-in g [:vars id])] (str (space g ns) "/" name)))

(defn open-name
  "What symbol `node` says, when it is resolved to nothing: a local, a class,
  or a name the analyzer does not follow."
  [node]
  (when (and (= :symbol (:tag node)) (not (:role node))) (:value node)))

(defn references
  "The vars unit `u` refers to, on any platform, once per reference."
  [u]
  (mapcat graph/named (filter #(= :reference (:role %)) (all-nodes u))))

(defn referred
  "The vars unit `u` is known to use: those it refers to, or was expanded by."
  [u]
  (into (set (:macros u)) (references u)))

(defn called "The head of `node`, a call." [node] (when (= :list (:tag node)) (first (syntax/code-children node))))

(defn- never-runs?
  "Whether `node` is `(comment …)`, or what the reader leaves out."
  [g node]
  (or (= :uneval (:tag node))
      (contains? #{"clojure.core/comment" "cljs.core/comment"} (some->> (called node) :target-var (var-name g)))))

(defn- declares? "Whether `node` is `(declare …)`: names what is to come, and does nothing." [g node]
  (contains? #{"clojure.core/declare" "cljs.core/declare"} (some->> (called node) :target-var (var-name g))))

(defn- without-code
  "Unit `u` without the code in it that `idle?`."
  [idle? u]
  (let [alive (fn alive [n] (cond (idle? n) {:tag :comment :value ""}
                                  (some idle? (nodes n)) (update n :children (partial mapv alive))
                                  :else n))]
    (update u :items (partial mapv alive))))

(defn running "Unit `u` without the code in it that never runs." [g u]
  (without-code (partial never-runs? g) u))

(defn doing "Unit `u` without the code in it that does nothing: what never runs, and `declare`." [g u]
  (without-code (some-fn (partial never-runs? g) (partial declares? g)) u))

(def ^:private partly-followed
  "Calls whose names the analyzer does not all resolve: only `is` knows what the
  first two are, names of methods are none it knows, and in a project not read again
  since (`reread`) their bodies are left as they were."
  #{"thrown?" "thrown-with-msg?" "defrecord" "deftype" "reify" "proxy" "extend-type" "extend-protocol" "extend"})

(defn- not-followed?
  "Whether names in `node` may be uses that are not resolved, though a local has
  that name too: it is a call to a macro of the project's, to anything of a
  library, which may be a macro for all that is known here, or one of those
  followed in part."
  [g node]
  (when-let [head (called node)]
    (let [{:keys [ns name macro? external?]} (get-in g [:vars (:target-var head)])]
      (or (contains? partly-followed (or name (:value head)))
          (and (or macro? external?) (not (contains? #{"clojure.core" "clojure.test" "cljs.core" "cljs.test"} (space g ns))))))))

(defn- gathered
  "What is in unit `u`, in one walk: `:named`, the vars it refers to, and what its
  symbols that are resolved to nothing say, but where it never runs: `:open`, all
  of them, `:loose`, those where names are not followed, and `:bound`, those it
  may bind to locals: they stand in its vectors, taken apart or not, but in no
  call there. `:examples?`: whether it says `:examples`."
  [g u]
  (letfn [(gather [dead? loose? bound? found {:keys [tag role value children] :as node}]
            (cond
              (= :reference role) (update found :named into (graph/named node))
              (and (= :symbol tag) (not role)) (cond-> found
                                                 (not dead?) (update :open conj value)
                                                 (and loose? (not dead?)) (update :loose conj value)
                                                 (and bound? (not dead?)) (update :bound conj value))
              (seq children) (let [dead? (or dead? (never-runs? g node))
                                   loose? (or loose? (not-followed? g node))
                                   bound? (or (= :vector tag) (and bound? (contains? #{:map :meta :meta*} tag)))]
                               (reduce (fn [found child] (gather dead? loose? bound? found child)) found children))
              (= ":examples" value) (assoc found :examples? true)
              :else found))]
    (reduce (fn [found item] (gather false false false found item)) {:named #{} :open #{} :loose #{} :bound #{}} (:items u))))

(defn- may-name
  "By namespace `ns`, what a symbol in it that is not resolved may name:
  answers a function of its text, to vars: several where an alias is another
  on another platform. With `bare?`, one without an alias too, though it may
  be a local; one with an alias is none."
  [g]
  (let [vars (into {} (for [[id v] (:vars g)] [[(:ns v) (:name v)] id]))
        spaces (twins/by-name g), homes (twins/homes g)
        aliases (update-vals (:requires g) (fn [items] (reduce (fn [m {:keys [edge]}] (cond-> m (:alias edge) (update (:alias edge) (fnil conj []) (:target edge)))) {} items)))]
    (fn [ns bare? text]
      (let [[_ alias nm] (re-matches #"(?:([^/]+)/)?(.+)" text)
            ;; a record's constructors, and its class
            record (second (or (re-matches #"(?:map)?->(.+)" nm) (re-matches #"([A-Z][^.]*)\.?" nm)))
            in (if-not alias [ns] (or (get-in aliases [ns alias]) (some->> (seq (spaces alias)) (twins/ordered nil (homes ns)) (map :id))))]
        (keep (fn [in] (or (when (or alias bare?) (vars [in nm]))
                           (when record (vars [in record]))))
              in)))))

(defn- listed-in
  "Answers a function of a namespace's name, to its vars, [[id examples?]]:
  whether what defines one gives examples of it."
  [g]
  (let [by-space (delay (group-by (comp :ns val) (remove (comp :external? val) (:vars g))))
        ids (delay (group-by #(space g %) (keys @by-space)))
        examples? (fn [id unit] (boolean (when-let [u (get-in g [:units unit])]
                                           (some #(and (= id (:var %)) (definition/examples g %)) (cons u (definition/beside g u))))))]
    (memoize (fn [text] (vec (for [ns (@ids text), [id {:keys [unit]}] (@by-space ns)] [id (examples? id unit)]))))))

(def ^:private listing
  "What answers all the vars of a namespace, given its name."
  (set (for [ns ["clojure.core" "cljs.core"], n ["ns-interns" "ns-publics" "ns-map"]] (str ns "/" n))))

(defn naming "What names in graph `g` that are resolved to nothing may be, for `uses`." [g]
  {:may-name (may-name g)
   :listed-in (listed-in g)
   :lists? (into #{} (comp (filter (comp :external? val)) (map key) (filter #(listing (var-name g %)))) (:vars g))})

(defn uses
  "The vars unit `u` of namespace `ns` uses or may use, by the `naming` of
  its graph: a name bound to nothing in it is no local, and one that is may
  still be a use where names are not followed. What lists a namespace may use what
  is in it; only what has examples, when it is after `:examples`, as a test
  of them all is."
  [g {:keys [may-name listed-in lists?]} ns u]
  (let [{:keys [named open loose bound examples?]} (gathered g u)
        local? (fn [text] (and (bound text) (not (loose text))))]
    (-> (into named (:macros u))
        (into (mapcat (fn [text] (may-name ns (not (local? text)) text))) open)
        (into (when (some lists? named)
                (for [text open, [id has?] (listed-in text) :when (or has? (not examples?))] id))))))
