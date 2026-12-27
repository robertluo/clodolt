(ns robertluo.clodolt.laws-test
  "What always holds, of any project: tried on made-up ones, all in memory. The logic of the graph, of merging and of history is guarded here; tests with a database or files only see that those are set up right."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check :as check]
            [clojure.test.check.generators :as generators]
            [clojure.test.check.properties :as properties]
            [robertluo.clodolt :as clodolt]
            [robertluo.clodolt.affected :as affected]
            [robertluo.clodolt.api.code :as code]
            [robertluo.clodolt.api.edit :as edit]
            [robertluo.clodolt.api.move :as move]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.files :as files]
            [robertluo.clodolt.gen :as gen]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.sync :as sync]
            [robertluo.clodolt.view :as view]))

(defn- holds
  "Whether `f` holds of `trials` things that `gens` make up; the smallest it does
  not hold of is told, projects by their files."
  [trials gens f]
  (let [{:keys [pass? seed shrunk]}
          (check/quick-check trials (properties/for-all* gens f))
        {:keys [smallest result]} shrunk]
    (is pass?
        (pr-str {:seed seed
                 :smallest (mapv #(if (map? %) (dissoc % :g :fns) %) smallest)
                 :result (if (instance? Throwable result)
                           (ex-message result)
                           result)}))))

(defn- build [files] (graph/build (for [[p t] files] {:path p :text t})))

(defn- texts
  "What graph `g` prints: {path text}."
  [g]
  (into {} (for [[id f] (:files g)] [(:path f) (view/render g id)])))

(defn- same-code?
  "Whether two graphs say the same, ids aside. What a library has is left out: a
  library's var that a write leaves without a use stays in the graph."
  [a b]
  (let [own (fn [g]
              (-> (graph/canonical g)
                  (update :namespaces #(set (keys (remove val %))))
                  (update :vars
                          #(into {}
                                 (for [[k v] %
                                       :when (not (:external? v))]
                                   ;; false when read, not said when written
                                   [k (dissoc v :external?)])))))]
    (= (own a) (own b))))

(defn- var-of
  "The var of graph `g` whose full name is `id`."
  [g id]
  (some (fn [v]
          (when (= id
                   (str (get-in g [:namespaces (:ns v) :name]) "/" (:name v)))
            v))
        (vals (:vars g))))

(defn- rename [g id nm] (edit/rename-var g (:id (var-of g id)) nm))

(defn- rewrite
  "Graph `g` with function `id` given another body, which calls nothing of the
  project's."
  [g id n]
  (let [v (var-of g id)]
    (edit/put-unit g
                   "definition"
                   (:unit v)
                   {:definition/code
                      (str "(defn " (:name v) " [x] (- x " n "))")})))

(def ^:private one
  "A project, its graph and one of its functions."
  (generators/fmap (fn [[spec i]]
                     (let [{:keys [fns files]} (gen/project spec)]
                       {:fns fns
                        :files files
                        :g (build files)
                        :f (nth fns (mod i (count fns)))}))
                   (generators/tuple gen/spec generators/nat)))

;; ---------------------------------------------------------------------------
;; Text and graph
(deftest what-is-printed-reads-back
  (holds 100
         [one]
         (fn [{:keys [g fns]}]
           (and (same-code? g (build (texts g)))
                ;; each call is an edge to what it calls
                (every? (fn [{:keys [id calls]}]
                          (let [u (get-in g [:units (:unit (var-of g id))])
                                used (set (keep :target-var
                                                (mapcat #(tree-seq :children
                                                                   :children
                                                                   %)
                                                  (:items u))))]
                            (every? #(used (:id (var-of g %))) calls)))
                        fns)))))

(deftest code-told-reads-back
  (holds 100
         [one]
         (fn [{:keys [g]}]
           (every? (fn [{:keys [items anchor file] :as u}]
                     (let [nodes (fn [xs] (vec (keep shape/node xs)))
                           items (vec items)]
                       (= {:before (nodes (subvec items 0 anchor))
                           :form (shape/node (nth items anchor))
                           :after (nodes (subvec items (inc anchor)))}
                          (code/read-unit g
                                          (get-in g [:files file :ns])
                                          (code/unit-text g u)))))
                   (filter #(= :def (:kind %)) (vals (:units g)))))))

(deftest entities-are-the-graph
  (holds 50
         [one]
         (fn [{:keys [g]}]
           (= (texts g) (texts (unshape/graph (shape/entities "c" g)))))))

(deftest text-edited-is-the-graph-edited
  (holds
    100
    [one generators/nat]
    (fn [{:keys [g f]} n]
      (let [ids (fn [g] [(into {}
                               (for [[id v] (:vars g)
                                     :when (not (:external? v))]
                                 [id (:name v)])) (set (keys (:units g)))])]
        (every?
          (fn [edited]
            (let [{:keys [graph]} (sync/reconcile g (build (texts edited)))]
              (and (same-code? edited graph) (= (ids edited) (ids graph)))))
          ;; as it is, renamed, and with another body: ids stay
          [g (rename g (:id f) "renamed") (rewrite g (:id f) n)])))))

;; ---------------------------------------------------------------------------
;; Merging
(defn- edited
  "Graph `g` after edit `kind` at function `f`."
  [g kind f n]
  (case kind
    :rename (rename g (:id f) (str "renamed-" n))
    :rewrite (rewrite g (:id f) n)
    :add (edit/put-unit g
                        "definition"
                        nil
                        {:definition/file (gen/path (:ns f))
                         :definition/code
                           (str "(defn added [x] (- x " n "))")})))

(deftest merging
  (holds 100
         [one generators/nat generators/nat
          (generators/elements [:rename :rewrite :add])
          (generators/elements [:rename :rewrite])]
         (fn [{:keys [g f fns]} i n ours-kind theirs-kind]
           (let [other (nth fns (mod i (count fns)))
                 merged (fn [ours theirs]
                          (let [{:keys [graph report]}
                                  (merge/merge3 g
                                                ours
                                                theirs
                                                {:labels {:ours "ours"
                                                          :theirs "theirs"}})]
                            [graph (map :kind (:conflicts report))]))
                 is-code (fn [expected [graph conflicts]]
                           (and (empty? conflicts) (same-code? expected graph)))
                 ours (edited g ours-kind f n)
                 ;; without the ns forms: a require that each side still used stays
                 functions (fn [g]
                             (update-vals (texts g)
                                          #(second (str/split % #"\n\n" 2))))]
             (and
               ;; what one side did, or both the same, is what there is
               (is-code ours (merged ours g))
               (is-code ours (merged g ours))
               (is-code ours (merged ours ours))
               ;; done to two functions, both
               (or (= other f)
                   (= [(functions (edited ours theirs-kind other (inc n))) []]
                      (update (merged ours (edited g theirs-kind other (inc n)))
                              0
                              functions)))
               ;; a name and a body of one, both
               (is-code (rename (rewrite g (:id f) n) (:id f) "renamed")
                        (merged (rewrite g (:id f) n)
                                (rename g (:id f) "renamed")))
               ;; two bodies, or two names, of one: told
               (= [:unit]
                  (second (merged (rewrite g (:id f) n)
                                  (rewrite g (:id f) (inc n)))))
               (= [:rename]
                  (second (merged (rename g (:id f) "a")
                                  (rename g (:id f) "b")))))))))

(deftest what-is-affected-is-who-calls
  (holds 100
         [one generators/nat]
         (fn [{:keys [g f fns]} n]
           (let [callers (fn [ids]
                           (set (for [{:keys [id calls]} fns
                                      :when (some ids calls)]
                                  id)))
                 direct (callers #{(:id f)})
                 all (loop [seen direct]
                       (let [more (into seen (callers seen))]
                         (if (= more seen) seen (recur more))))
                 names (fn [xs] (set (map :name xs)))
                 body (affected/affected g (rewrite g (:id f) n))
                 renamed (affected/affected g (rename g (:id f) "renamed"))]
             (and (= direct (names (:direct body)))
                  (= (set/difference all direct) (names (:reached body)))
                  (= [[] []] ((juxt :direct :reached) renamed)))))))

;; ---------------------------------------------------------------------------
;; What uses what
(deftest a-definition-moves-whole-or-not
  (let [moved (atom 0)]
    (holds
      100
      [one generators/nat]
      (fn [{:keys [g f fns]} i]
        (let [to (:ns (nth fns (mod i (count fns))))
              {:keys [id unit]} (var-of g (:id f))
              g2 (when (not= to (:ns f))
                   (try (move/definition g unit (gen/path to) nil)
                        (catch clojure.lang.ExceptionInfo e
                          (when-not (= :invalid-mutation (:type (ex-data e)))
                            (throw e)))))]
          (or (nil? g2)
              (do (swap! moved inc)
                  (and (same-code? g2 (build (texts g2)))
                       (= id (:id (var-of g2 (str to "/" (:name f)))))))))))
    (is (< 10 @moved) "not all were refused")))

;; ---------------------------------------------------------------------------
;; A project as a value, and what is done to it
(def ^:private no-code
  "The value of a project that holds none."
  (delay (clodolt/db (files/memory "clodolt_laws_test"))))

(defn- holding
  "The value of a project holding `files`."
  [files]
  (:db-after (clodolt/with @no-code
                           (clodolt/edits (files/held files) @no-code))))

(deftest a-view-and-its-change-say-the-same
  (holds
    30
    [one generators/nat (generators/elements [:rename :rewrite :add])]
    (fn [{:keys [files f]} n kind]
      (let [db (holding files)
            empty-dir (files/held {})
            view (:db-after (clodolt/with empty-dir
                                          (clodolt/view empty-dir db "main")))
            wanted (edited (clodolt/graph db "main") kind f n)
            typed (reduce (fn [d [path text]]
                            (assoc-in d [:files path :text] text))
                    view
                    (texts wanted))
            {:keys [db-after operation]} (clodolt/with db
                                                       (clodolt/edits typed db))
            change (:op/change operation)
            shown
              (:db-after
                (clodolt/with
                  typed
                  (clodolt/view typed db-after change {:edits-taken? true})))]
        (and (= [] (:tx-data (clodolt/edits view db)))
             (same-code? wanted (clodolt/graph db-after change))
             (same-code? wanted (build (update-vals (:files shown) :text)))
             (= [] (:tx-data (clodolt/edits shown db-after))))))))

(defn- effect
  "What command [kind a b n] is on `db`, its numbers standing for some of the
  changes and vars there are; nil when there is nothing to do it to."
  [db [kind a b n]]
  (let [log (clodolt/log db)
        pick (fn [xs i] (when (seq xs) (nth xs (mod i (count xs)))))
        any (:change (pick log a))
        open (:change (pick (remove :immutable? log) a))
        other (:change (pick log b))
        v (when open
            (pick (sort-by :id
                           (remove :external?
                             (vals (:vars (clodolt/graph db open)))))
                  b))]
    (case kind
      :new [:changes nil {:change/parents [any]}]
      :merge [:changes nil {:change/parents [any other]}]
      :undo [:operations nil {:op/kind :undo}]
      :describe (when open
                  [:changes {:change/id open} {:change/description (str n)}])
      ;; not onto one that holds no code: merge3 then keeps a namespace that only
      ;; namespaces gone with it refer to
      :rebase (when (and open (seq (:files (clodolt/graph db other))))
                [:changes {:change/id open} {:change/parents [other]}])
      :abandon (when open [:changes {:change/id open} nil])
      :squash (when open [:operations nil {:op/kind :squash :op/change open}])
      :rename (when v
                [:vars {:change/id open :var/id (:id v)}
                 {:var/name (str "renamed-" n)}])
      :rewrite (when v
                 [:definitions {:change/id open :definition/id (:unit v)}
                  {:definition/code
                     (str "(defn " (:name v) " [x] (- x " n "))")}]))))

(defn- done
  "`db` after `effect`; as it was when that is refused, which is no failure."
  [db effect]
  (try (:db-after (clodolt/with db (if effect [effect] [])))
       (catch clojure.lang.ExceptionInfo e
         (if (:type (ex-data e)) db (throw e)))))

(deftest whatever-is-done-history-is-sound
  (holds
    40
    [gen/spec
     (generators/vector (generators/tuple (generators/elements
                                            [:new :new :merge :rename :rename
                                             :rewrite :rewrite :describe :rebase
                                             :squash :abandon :undo])
                                          generators/nat
                                          generators/nat
                                          generators/nat)
                        1
                        10)]
    (fn [spec commands]
      (let [start (holding (:files (gen/project spec)))
            heads (fn [db] (:heads (first (clodolt/op-log db 1))))
            steps (reductions (fn [db c] (done db (effect db c)))
                              start
                              (cons [:new 0 0 0] commands))
            end (last steps)
            undo #(done % [:operations nil {:op/kind :undo}])]
        (and
          ;; a change is there once, whatever was rewritten
          (every? #(apply distinct? (map :change (clodolt/log %))) steps)
          ;; what main reaches is not rewritten: only undoing moves it
          (every? (fn [[was is]]
                    (or (= :undo (:kind (first (clodolt/op-log is 1))))
                        (= (get (heads was) "main") (get (heads is) "main"))))
                  (partition 2 1 steps))
          ;; what a change without conflicts holds is code that reads as it is held
          (every? (fn [{:keys [change]}]
                    (or (seq (clodolt/conflicts end change))
                        (let [g (clodolt/graph end change)]
                          (same-code? g (build (texts g))))))
                  (clodolt/log end))
          ;; and undoing goes all the way back, to before the project was read in
          (= (heads @no-code)
             (heads (nth (iterate undo end) (+ 3 (count commands))))))))))
