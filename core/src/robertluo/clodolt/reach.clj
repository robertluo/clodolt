(ns robertluo.clodolt.reach
  "What each test of a graph runs, and whether its result can be kept (see
  docs/data-model.md, Tests). Pure.

  A test is a `deftest`, or the examples a definition gives of itself. They are no
  part of what it does: who uses it does not depend on them.

  A test's result follows from the code it reaches, when none of that asks the
  world: `:key` is the hash of that code, by names, so it is the same on any
  machine. What it reaches is never less than what it runs, as far as references
  tell: a name in code that is not resolved counts as a use of what it may name.

  Code is pure unless it is known not to be: it calls what is listed here, or
  its name is marked `^:impure`. `^{:impure false}` says that what is under it
  does not count: it asks the world, but always answers the same."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.definition :as definition]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.uses :as uses :refer [all-nodes called nodes open-name space var-name]])
  (:import (java.security MessageDigest)
           (java.util HexFormat)))

;; ---------------------------------------------------------------------------
;; What asks the world

(def ^:private impure-core
  "Of clojure.core: files and streams, threads, chance, and what finds code by a
  name no reference tells of. New ids are not: no code goes by what one is."
  #{"slurp" "spit" "read-line" "file-seq" "load-file" "load" "load-reader" "load-string" "eval"
    "future" "future-call" "agent" "send" "send-off" "send-via" "promise" "shutdown-agents"
    "rand" "rand-int" "rand-nth" "random-sample" "shuffle"
    "resolve" "ns-resolve" "requiring-resolve" "find-var" "require" "use" "find-ns" "the-ns" "all-ns"
    "ns-publics" "ns-interns" "ns-map" "intern" "alter-var-root" "with-redefs" "with-redefs-fn"
    ;; of cljs.core
    "system-time"})

(def ^:private in-both-cores
  "Of those, what ClojureScript has too. A name that is one thing in both is told as
  Clojure's."
  #{"rand" "rand-int" "rand-nth" "random-sample" "shuffle" "resolve" "require" "use" "find-ns" "eval" "load-file"
    "ns-publics" "ns-interns" "with-redefs"})

(def ^:private impure-spaces
  "Namespaces of libraries, all of which is about files or processes. The last two run
  the tests in the comments of source files, which they read."
  #{"clojure.java.io" "clojure.java.shell" "clojure.java.process" "clojure.java.browse"
    "com.mjdowney.rich-comment-tests" "com.mjdowney.rich-comment-tests.test-runner"})

(def ^:private only-names "Of those namespaces, what is about a path and not the file there."
  #{"clojure.java.io/file" "clojure.java.io/as-file" "clojure.java.io/as-relative-path"})

(def ^:private chance #{"clojure.test.check" "clojure.test.check.clojure-test"})

(def ^:private impure-java
  #"(?x) (?:[a-z][\w]*\.)*
    (?: System/(?:getProperty|getProperties|getenv|setProperty|exit|in|out|err|currentTimeMillis|nanoTime)
      | (?:Instant|LocalDate|LocalDateTime|LocalTime|ZonedDateTime|OffsetDateTime|Clock)/(?:now|system\w*)
      | (?:Files|Runtime|Thread|ProcessHandle|FileSystems|HttpClient|InetAddress|ThreadLocalRandom|Executors|Class)/.*
      | (?:Thread|ProcessBuilder|Socket|ServerSocket|RandomAccessFile|SecureRandom
         |FileInputStream|FileOutputStream|FileReader|FileWriter)\. )
  | \.(?:exec|exists|isFile|isDirectory|list|listFiles|canExecute|setExecutable|delete|deleteOnExit|mkdir|mkdirs|createNewFile
        |renameTo|lastModified|getCanonicalPath|getCanonicalFile|toRealPath|openStream|openConnection)")

(def ^:private impure-js
  #"(?x) js/(?:Date\.now|Math\.random|fetch|XMLHttpRequest|WebSocket|setTimeout|setInterval|setImmediate|queueMicrotask|requestAnimationFrame
        |performance|process|require|document|window|navigator|localStorage|sessionStorage|indexedDB)(?:\..*)?")

(def ^:private node-modules "Modules of Node that ask the world."
  #{"fs" "fs/promises" "child_process" "http" "https" "http2" "net" "dgram" "dns" "tls" "os" "process" "readline" "timers" "worker_threads" "cluster"})

(def ^:private unsaid "What is the time, or chance, when made of nothing."
  #{"Date." "java.util.Date." "Random." "java.util.Random."})

;; ---------------------------------------------------------------------------
;; A unit

(defn- js-call
  "What a call, `texts` being what it is made of as far as those are names,
  asks of JavaScript: the time, or chance."
  {:examples {[["js/Date."]] "js/Date.", [["js/Date." nil]] nil, [["new" "js/Date"]] "js/Date.", [["new" "js/Date" nil]] nil
              [["js/Date" nil]] "js/Date", [[".now" "js/Date"]] "js/Date.now", [["." "js/Date" "now"]] "js/Date.now", [["." "js/Math" nil]] nil
              [[".random" "js/Math"]] "js/Math.random", [[".getTime" "js/Date"]] nil, [["instance?" "js/Date" "x"]] nil, [[]] nil}}
  [texts]
  (let [[head of member] texts
        method (cond (= "." head) member (and head (str/starts-with? head ".")) (subs head 1))]
    (cond
      (#{["js/Date."] ["new" "js/Date"]} (vec texts)) "js/Date."
      (= "js/Date" head) "js/Date"
      (#{["js/Date" "now"] ["js/Math" "random"]} [of method]) (str of "." method))))

(defn- modules
  "What names in namespace `ns` are of a module of Node that asks the world,
  required by a string: {alias or name module}."
  [g ns]
  (into {} (for [{:keys [literal]} (get-in g [:requires ns]) :when literal
                 {:keys [tag children]} (nodes literal) :when (= :vector tag)
                 :let [[{:keys [tag value]} & options] (remove #(= :comment (:tag %)) children)]
                 :when (= :string tag)
                 :let [module (str/replace (subs value 1 (dec (count value))) #"^node:" "")] :when (node-modules module)
                 n (mapcat nodes options) :when (= :symbol (:tag n))]
             [(:value n) module])))

(defn- asks
  "What of the world unit `u` of namespace `ns`, which uses `vars`, asks
  itself: [platform name], the platform being :jvm or :cljs where it is one
  for the other to have nothing of, or nil."
  [g ns vars u]
  (let [outside (for [v vars :let [x (get-in g [:vars v])] :when (:external? x)] [(space g (:ns x)) (:name x)])
        state (when (definition/defined-with? g u #{"def" "defonce"})
                (some-> (definition/anchor u) syntax/code-children last called :target-var (->> (var-name g))))
        all (all-nodes u)
        module (modules g ns)]
    (into (sorted-set)
          (concat (for [[ns nm] outside
                        :let [full (str ns "/" nm)
                              on (cond (and (= "cljs.core" ns) (impure-core nm)) [:cljs]
                                       (and (= "clojure.core" ns) (impure-core nm)) [(when-not (in-both-cores nm) :jvm)]
                                       (node-modules ns) [:cljs]
                                       (and (impure-spaces ns) (not (only-names full))) [:jvm])]
                        :when on]
                    (conj on full))
                  (for [n all :let [text (open-name n)] :when (and text (re-matches impure-java text))] [:jvm text])
                  (for [n all :let [text (open-name n)] :when (and text (re-matches impure-js text))] [:cljs text])
                  (for [n all :let [text (open-name n), [_ alias nm] (some->> text (re-matches #"(?:([^/]+)/)?(.+)"))
                                    m (some-> (or alias nm) module)] :when m]
                    [:cljs (if alias (str m "/" nm) (str m "/" text))])
                  (for [n all :let [text (open-name (called n))] :when (and (unsaid text) (= 1 (count (syntax/code-children n))))] [:jvm text])
                  (for [n all :when (= :list (:tag n)) :let [text (js-call (mapv open-name (syntax/code-children n)))] :when text] [:cljs text])
                  (when-let [[_ in] (re-matches #"(cljs|clojure)\.core/(?:atom|ref|agent|volatile!)" (str state))]
                    [[(when (= "cljs" in) :cljs) "state"]])))))

(defn- asked-on
  "The names among `asks` that are asked on `platform`."
  {:examples {[:clj [[nil "a"] [:jvm "b"] [:cljs "c"]]] ["a" "b"], [:bb [[nil "b"] [:cljs "c"] [:jvm "a"]]] ["a" "b"], [:cljs [[nil "a"] [:jvm "b"] [:cljs "c"]]] ["a" "c"]}}
  [platform asks]
  (vec (sort (for [[on nm] asks :when (or (nil? on) (= (= :cljs on) (= :cljs platform)))] nm))))

;; ---------------------------------------------------------------------------
;; Hashes

(defn- digest [x]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256")
                       (if (bytes? x) x (.getBytes ^String (binding [*print-length* nil, *print-level* nil, *print-meta* false, *print-namespace-maps* false, *print-dup* false]
                                                             (pr-str x))
                                                   "UTF-8")))))

(defn- code-hash
  "The hash of what unit `u` does, what it refers to by names. Not of how it
  reads."
  [g u]
  (digest (walk/postwalk (fn [x]
                           (if (and (map? x) (:tag x))
                             (into (sorted-map) (cond-> (dissoc x :derived)
                                                  (:target-var x) (update :target-var #(var-name g %))
                                                  (:targets x) (update :targets #(into (sorted-map) (update-vals % (partial var-name g))))
                                                  (:target-ns x) (update :target-ns #(space g %))))
                             x))
                         (into [(:kind u)] (keep affected/said) (:items u)))))

(defn- settings
  "The hash of what else code runs by on `platform`: which libraries, how data is
  read."
  [g platform]
  (let [files (cond-> #{"deps.edn" "data_readers.clj" "data_readers.cljc"}
                (= :bb platform) (conj "bb.edn")
                (= :cljs platform) (conj "package.json" "package-lock.json"))
        setting? (fn [path] (files (last (str/split path #"/"))))]
    (digest (into (sorted-map)
                  (concat (for [{:keys [path units]} (vals (:files g)) :when (setting? path)] [path (mapv #(code-hash g (get-in g [:units %])) units)])
                          (for [[path {:keys [content]}] (:assets g) :when (setting? path)] [path (digest content)]))))))

;; ---------------------------------------------------------------------------
;; A graph

(defn- own-facts
  "What unit `u` in namespace `ns` uses and asks, its examples apart."
  [g named ns u]
  (let [does (definition/itself g u), vars (uses/uses g named ns does), examples (definition/examples g u)]
    (cond-> {:unit does :ns ns :uses vars :mark (definition/impure g u) :asks (asks g ns vars does)}
      ;; a unit of its own, of the same names
      examples (assoc :examples (let [u {:kind :examples :items [examples]}, vars (uses/uses g named ns u)]
                                  {:unit u :uses vars :asks (asks g ns vars u)})))))

(defn- marked
  "What `marks` of the parts of a unit say of it: that it asks the world when one
  does, and that nothing in it counts only when all do."
  {:examples {[[nil]] nil, [[true]] true, [[false]] false, [[false nil]] nil, [[false true]] true, [[false false]] false}}
  [marks]
  (cond (some true? marks) true, (every? false? marks) false))

(defn- unit-facts
  "`own-facts`, of what is defined in conditionals beside it too: `:beside`."
  [g named ns u]
  (let [others (definition/beside g u)
        {:keys [unit] :as own} (own-facts g named ns u)]
    (if (empty? others)
      own
      (let [beside (mapv #(merge (own-facts g named ns %) {:as %}) others)
            alone (definition/without unit others)
            parts (cons (assoc own :asks (asks g ns (uses/uses g named ns alone) alone)) beside)]
        (assoc own :beside beside
                   :mark (marked (map :mark parts))
                   :asks (into (sorted-set) (mapcat :asks) (remove (comp false? :mark) parts)))))))

(defn saying
  "Of graph `g`: {var units}, the units that say what a var does, the methods
  of a multimethod among them."
  [g]
  (reduce (fn [m [id {:keys [own part]}]] (reduce #(update %1 %2 (fnil conj #{}) id) m (concat own part))) {} (affected/provided g)))

(defn- facts
  "Of graph `g`: `:units` {id facts}, `:users-of` a var, the units that say
  what it does, and `:loading` {ns ids}, those that do something by being
  loaded: a method or an extension of a library's, and forms beside a
  definition."
  [g]
  (let [named (uses/naming g)
        units (into {} (for [f (vals (:files g)), id (:units f), :let [u (get-in g [:units id])] :when u]
                         [id (unit-facts g named (:ns f) (uses/running g u))]))
        external? (fn [v] (get-in g [:vars v :external?]))
        beside? (fn [u] (next (remove #(or (= :comment (:tag %)) (#{"clojure.core/declare" "cljs.core/declare"} (some->> (called %) :target-var (var-name g)))) (:items u))))]
    {:units units
     :of (saying g)
     :loading (reduce (fn [m [id {:keys [unit ns uses]}]]
                        (cond-> m
                          (or (and (= :method (:kind unit)) (external? (:var unit)))
                              (and (= :extend (:kind unit)) (some external? uses))
                              (beside? unit))
                          (update ns (fnil conj #{}) id)))
                      {} units)}))

(defn closure
  "The units reached from units `ids`, they among them; not through one that
  `stop?`."
  [{:keys [units of loading]} stop? ids]
  (loop [seen (set ids), todo (vec seen)]
    (if-let [x (peek todo)]
      (let [{:keys [uses ns]} (when-not (stop? x) (units x))
            more (into #{} (remove seen) (concat (mapcat of uses) (loading ns)))]
        (recur (into seen more) (into (pop todo) more)))
      seen)))

(defn- by-chance? [g vars] (boolean (some #(chance (space g (get-in g [:vars % :ns]))) vars)))

(defn- of-tests
  "The tests among the units known: [{:id :as :own :from}], `:as` the
  definition that is one, in unit `:id`, `:own` the facts of its examples,
  when it is those, and `:from` the units it begins with."
  [g {:keys [units of]}]
  (for [[id {:keys [beside] :as facts}] units
        {:keys [unit examples as]} (cons facts beside)
        :when (= :def (:kind unit))
        own (cond-> [] (definition/test? g unit) (conj nil) examples (conj examples))]
    {:id id :as (or as unit) :beside? (some? as) :own own :from (into [id] (mapcat of) (:uses own))}))

(defn- overruled? "Whether what unit `id` asks does not count." [{:keys [units]} id] (false? (get-in units [id :mark])))

(defn- asks-itself? [{:keys [units] :as known} platform id]
  (let [{:keys [mark asks]} (units id)]
    (boolean (and (not (overruled? known id)) (or mark (seq (asked-on platform asks)))))))

(defn tests
  "The tests of graph `g` by name, each once for each platform it runs on:
  [{:in :name :file :platform :key :reaches :impure}], with `:examples? true`
  for the examples of a definition, and `:chance? true` for one that makes up
  what it tries. `:reaches` are the names of the project's vars it may use;
  `:impure`, when there is something, is why its result is not to be kept:
  [{:in :name :file :asks [name]}], what it reaches that asks the world
  itself, `:asks` empty where only a mark says so.

  `:directory` is where it is to run, when the project is for the platform
  only there.

  One that runs on no platform the project is for has `:nowhere? true`, and
  none of what is about running it."
  [g]
  (let [{:keys [units] :as known} (facts g)
        hashes (update-vals units (comp (partial code-hash g) :unit))
        base (into {} (for [p platforms/names] [p (delay (settings g p))]))
        names (reduce (fn [m [v {:keys [unit]}]] (update m unit (fnil conj []) v)) {} (filter (comp :unit val) (:vars g)))
        told (fn [{:keys [as beside? own from]}]
               (let [{:keys [file] :as named} (cond-> (affected/entry g as) own (assoc :examples? true))
                     on (platforms/running g file (definition/read-on g as))]
                 (if (empty? on)
                   [(assoc named :nowhere? true)]
                   (let [all (closure known (constantly false) from)
                         counts (closure known (partial overruled? known) from)
                         code [(sort (map hashes all)) (some->> (:unit own) (code-hash g))
                               ;; others are in its unit too
                               (when beside? (code-hash g (dissoc as :on)))]
                         reaches (into (sorted-set) (comp (mapcat names) (map #(var-name g %))) all)
                         chance? (some #(by-chance? g %) (cons (:uses own) (map (comp :uses units) all)))]
                     (for [{p :name :keys [directory]} on
                           :let [asked (asked-on p (:asks own))
                                 why (concat (when (seq asked) [(assoc (affected/entry g as) :asks asked)])
                                             (for [x counts :when (asks-itself? known p x) :let [{:keys [asks unit]} (units x)]]
                                               (assoc (affected/entry g unit) :asks (asked-on p asks))))]]
                       (cond-> (assoc named :platform p :key (digest (cond-> [p @(base p) code] directory (conj directory))) :reaches reaches)
                         directory (assoc :directory directory)
                         (seq why) (assoc :impure (vec (sort-by (juxt :name (comp str :in)) why)))
                         chance? (assoc :chance? true)))))))]
    ;; the platforms stay in their order
    (vec (sort-by (juxt :name :file) (mapcat told (of-tests g known))))))

;; ---------------------------------------------------------------------------
;; What no test reaches

(defn- asking
  "The units that ask the world on `platform`, themselves or by what they use."
  [{:keys [units of loading] :as known} platform]
  (let [users (reduce (fn [m [id used]] (update m used (fnil conj #{}) id)) {}
                      (for [[id {:keys [uses ns]}] units :when (not (overruled? known id))
                            used (concat (mapcat of uses) (loading ns))]
                        [id used]))]
    (loop [seen (into #{} (filter (partial asks-itself? known platform)) (keys units)), todo (vec seen)]
      (if-let [x (peek todo)]
        (let [more (into #{} (remove seen) (users x))]
          (recur (into seen more) (into (pop todo) more)))
        seen))))

(defn- root-of
  "The directory that a file of namespace `nm` at `path` is found from."
  {:examples {["core/src/a/my_b.clj" "a.my-b"] "core/src/", ["a.clj" "a"] "", ["scripts/x.clj" "build"] nil}}
  [path nm]
  (when-let [i (str/last-index-of path (str (str/replace (str/replace nm "-" "_") "." "/") "."))]
    (subs path 0 i)))

(defn- beside-tests
  "The namespaces of graph `g` that are there for tests: those that hold
  some, `ids`, and, where the code has directories without tests, all beside
  them."
  [g ids]
  (let [holding (into #{} (map #(get-in g [:files (get-in g [:units % :file]) :ns])) ids)
        roots (into {} (for [{:keys [path ns]} (vals (:files g)) :when ns] [ns (root-of path (get-in g [:namespaces ns :name]))]))
        theirs (into #{} (keep roots) holding)]
    (if (every? theirs (vals roots))
      holding
      (into holding (keep (fn [[ns root]] (when (theirs root) ns))) roots))))

(defn untested
  "The definitions of graph `g` that no pure test reaches, by file: [{:in
  :name :file}], `:impure? true` on those that ask the world, or use what
  does, and `:connected? true` on those that a test which asks the world
  reaches. Not those that are there for tests, nor those of no platform the
  project is for. A test reaches what it may use, so these are surely not
  tested, and others may not be either.

  One test is enough, on any of the platforms: it is to run on one, and to be
  pure there. What asks the world on some only has logic to check on the
  others.

  With `before`, a graph, those that are new in `g`: not so there, or doing
  something else now."
  ([g]
   (let [{:keys [units] :as known} (facts g)
         all (of-tests g known)
         on (fn [{:keys [file] :as unit}] (map :name (platforms/running g (get-in g [:files file :path]) (definition/read-on g unit))))
         worlds (into {} (for [p platforms/names] [p (delay (asking known p))]))
         asks? (fn [p id] (contains? @(worlds p) id))
         pure? (fn [{:keys [as own from]}] (some (fn [p] (not (or (seq (asked-on p (:asks own))) (some (partial asks? p) from)))) (on as)))
         [pure asking] ((juxt filter remove) pure? (filter (comp seq on :as) all))
         reached (fn [ts] (closure known (constantly false) (mapcat :from ts)))
         tested (reached pure), connected (reached asking)
         theirs (beside-tests g (map :id (remove :own all)))]
     (vec (sort-by (juxt :file :name)
                   (for [[id {:keys [unit ns]}] units
                         :when (and (= :def (:kind unit)) (not (tested id)) (not (theirs ns)))
                         :let [ps (on unit)]
                         :when (seq ps)]
                     (cond-> (affected/entry g unit)
                       (every? #(asks? % id) ps) (assoc :impure? true)
                       (connected id) (assoc :connected? true)))))))
  ([before g]
   (let [so (into #{} (map :in) (untested before))
         does-other (into #{} (comp (filter #(some #{:arguments :body} (:how %))) (map :in)) (:changed (affected/affected before g)))]
     (filterv #(or (not (so (:in %))) (does-other (:in %))) (untested g)))))

(defn libraries
  "The libraries that code of graph `g` calls with no mark on it: whether any
  of them asks the world is not known here. [{:name :by [{:in :name
  :file}]}]; not those of Clojure itself."
  [g]
  (let [{:keys [units]} (facts g)]
    (vec (for [[library ids] (sort-by key (reduce (fn [m [library id]] (update m library (fnil conj #{}) id)) {}
                                                  (for [[id {:keys [uses mark]}] units :when (nil? mark)
                                                        v uses :let [{:keys [ns external?]} (get-in g [:vars v]), library (space g ns)]
                                                        :when (and external? (not (re-find #"^cljs?\.|^clojure\." library)))]
                                                    [library id])))]
           {:name library :by (vec (sort-by (juxt :file :name) (map #(affected/entry g (:unit (units %))) ids)))}))))
