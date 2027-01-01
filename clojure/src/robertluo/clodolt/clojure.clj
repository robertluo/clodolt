(ns robertluo.clodolt.clojure
  "Clojure files as data: what this component offers (docs/clojure.md). The namespaces
  under it are its details.

  A graph, `g`, has the code of files as units, each with its nodes, and the vars,
  namespaces and requires these are tied by: {:units :vars :namespaces :requires :files
  :conflicts}, each by id. What is written in one is open nodes, which say what they name
  as it is spelled, or text. Everything here is a function of values but `known` and
  `classpath`, which run `clojure` and read jars."
  (:require [robertluo.clodolt.clojure.affected :as affected]
            [robertluo.clodolt.clojure.assemble :as assemble]
            [robertluo.clodolt.clojure.branches :as branches]
            [robertluo.clodolt.clojure.check :as check]
            [robertluo.clodolt.clojure.definition :as definition]
            [robertluo.clodolt.clojure.edit :as edit]
            [robertluo.clodolt.clojure.excerpt :as excerpt]
            [robertluo.clodolt.clojure.graph :as graph]
            [robertluo.clodolt.clojure.known :as known]
            [robertluo.clodolt.clojure.layout :as layout]
            [robertluo.clodolt.clojure.lists :as lists]
            [robertluo.clodolt.clojure.merge :as merge]
            [robertluo.clodolt.clojure.move :as move]
            [robertluo.clodolt.clojure.platforms :as platforms]
            [robertluo.clodolt.clojure.reach :as reach]
            [robertluo.clodolt.clojure.sync :as sync]
            [robertluo.clodolt.clojure.text :as text]
            [robertluo.clodolt.clojure.unused :as unused]
            [robertluo.clodolt.clojure.view :as view]))

;; ---------------------------------------------------------------------------
;; Reading

(defn graph
  "The graph of `sources`, [{:path :text}]. What is `known` of code outside
  them: :externals {\"ns/name\" {:macro? bool}}, by default the vars of
  Clojure's own, and :expansion, both as `known` answers; :id-fn makes ids."
  ([sources] (graph/build sources))
  ([sources known] (graph/build sources known)))

(defn reconcile
  "Graph `new`, of files edited from a view of graph `old`, with old's ids for
  what is the same: {:graph :report}. Refused when a var that is deleted is
  still used. `opts`: :open, ids of the conflicts still marked; :re-resolve,
  ids of units to take anew though unchanged; :again?, whether all are."
  [old new opts]
  (sync/reconcile old new opts))

(defn known
  "What is known of code outside the project at `root`, for the code of its
  `sources`: {:externals :expansion}, as `graph` takes them, and :unread,
  [text], the libraries that could not be told. Runs `clojure`, and with
  `expand?` the project's own code, for its macros. `was`, an earlier answer
  for that folder, spares it reading the same libraries again."
  ([root sources expand?] (known root sources expand? nil))
  ([root sources expand? was] (known/known root sources expand? was)))

(defn classpath
  "The classpath of the project at `root`, [entry]; nil without a deps.edn.
  Runs `clojure`."
  [root]
  (known/classpath root))

;; ---------------------------------------------------------------------------
;; Printing

(defn text
  "The text of file `file-id` of graph `g`, laid out with zprint `options`, or
  as CloDolt does."
  ([g file-id] (view/render g file-id))
  ([g file-id options] (if options (view/render g file-id options) (view/render g file-id))))

(defn unit-text "Unit `u` of graph `g` as text, which `put-unit` takes back." [g u] (text/unit-text g u))

(defn sources
  "The namespaces of graph `g` in the files whose path is `wanted?`, in order:
  [{:path :ns :units [{:id :name :kind :text}]}], :conflict? true in place of
  the text of one in conflict."
  [g wanted?]
  (view/sources g wanted?))

(defn called "How unit `id` of graph `g` is called: what it defines, else its kind." [g id] (view/called g id))

(defn conflict-tag "How the markers of conflict `id` name it." [id] (view/conflict-tag id))

(defn same-code? "Whether texts `a` and `b` differ in layout only." [a b] (layout/same-code? a b))

(defn differing-files
  "The paths of the files that graphs `a` and `b` do not hold alike, their ids
  aside."
  [a b]
  (graph/differing-files a b))

(defn keep-layout
  "Text `theirs`, with the top-level forms it shares with text `ours` as
  `ours` lays them out; `said`, which may be nil, is `ours` as it would be
  printed."
  [ours said theirs]
  (layout/keep-layout ours said theirs))

;; ---------------------------------------------------------------------------
;; Looking at a graph

(defn named "The ids of the vars that `node` refers to or defines, on any platform." [node] (graph/named node))

(defn defines "The ids of the vars that unit `u` defines, its primary one first." [u] (definition/defined-vars u))

(defn definitions "Which unit defines each var of graph `g`: {var-id unit-id}." [g] (definition/definitions-by-var g))

(defn ns-form
  "What the `ns` form of namespace `ns-id` of graph `g` says, in nodes:
  {:before :meta :more-meta :doc :clauses :requires-at :after}; nil for one
  with none."
  [g ns-id]
  (definition/ns-form g ns-id))

(defn edges "What unit `u` is tied to: {:defines :uses :uses-ns}, sets of ids." [u] (check/edges u))

(defn check
  "Throws unless all that the code of graph `g` refers to is in it, and each
  name is one thing's; what it has of `base`, a graph that is so, is not read
  again."
  [g base]
  (check/check g base))

;; ---------------------------------------------------------------------------
;; Merging

(defn merged
  "The code of graph `theirs` merged into that of `ours`, from their merge
  base `base`: {:graph :theirs :report}
  (`robertluo.clodolt.clojure.merge/merged`). `opts`: :labels {:ours :theirs},
  and :id-fn, which makes ids."
  [base ours theirs opts]
  (merge/merged base ours theirs opts))

(defn merged-list
  "What two sides made of list `base`, each item in it once: [list clash?], a
  clash being one that both moved apart, where `ours` has it."
  [base ours theirs]
  (lists/merged base ours theirs))

;; ---------------------------------------------------------------------------
;; Writing. Each answers the new graph, and refuses with an ex-info whose :type is
;; :invalid-mutation or :not-found, and whose :because says more where there is more.

(defn assemble
  "The graph of what is told open, whole: {:namespaces :vars :requires :files
  :forms :units} (`robertluo.clodolt.clojure.assemble/assemble`)."
  [open]
  (assemble/assemble open))

(defn put-unit
  "Graph `g` with unit `id` of `kind`, :def, :method or :extend, as `v` says,
  or a new one for a nil `id`: {:before :form :after}, open nodes, or :text,
  all three as source; of a new one :file, its path, :follows, what it stands
  after, and :id."
  [g kind id v]
  (edit/put-unit g kind id v))

(defn delete-unit "Graph `g` without unit `id` of `kind`; refused while it is used." [g kind id] (edit/delete-unit g kind id))

(defn put-ns
  "Graph `g` with namespace `id` as `v` says, or a new one for a nil `id`:
  :name, :requires, open, and the parts of its `ns-form`; of a new one :path
  and :id."
  [g id v]
  (edit/put-namespace g id v))

(defn delete-ns "Graph `g` without namespace `id`; refused while it is used." [g id] (edit/delete-namespace g id))

(defn put-file
  "Graph `g` with the file at `path` as `v` says, or a new one, of no
  namespace, for a nil `path`: :path, :dialect, :order, [id], and :head, open
  nodes."
  [g path v]
  (edit/put-file g path v))

(defn delete-file "Graph `g` without the file at `path`, and what is in it." [g path] (edit/delete-file g path))

(defn rename-var "Graph `g` with var `id` named `nm`, which every use follows." [g id nm] (edit/rename-var g id nm))

(defn move
  "Graph `g` with definition `id` in the file at `path`, after `follows`, or
  where it can stand; every use follows."
  [g id path follows]
  (move/definition g id path follows))

(defn settled
  "Graph `after`, made of `before`, made consistent: no require is left that
  only what is gone needed, and every ns form prints those it has."
  [before after]
  (edit/finish before after))

(defn left-out
  "The comments and forms around unit `id` of graph `before` that it is
  without in `after`, as text; nil for none."
  [before after id]
  (text/left-out before after id))

;; ---------------------------------------------------------------------------
;; Asking. What is found is named {:in :name :file}, `:in` the API's id of it.

(defn affected
  "What graph `after` has different from graph `before`, and what in it
  depends on that (`robertluo.clodolt.clojure.affected/affected`)."
  [before after]
  (affected/affected before after))

(defn stale-uses
  "Uses that one of graphs `ours` and `theirs` added of what the other changed
  since `base`, still there in `merged`, which may be nil: [{:in :name :file
  :side :uses [{:in :name :how}]}]."
  [base ours theirs merged]
  (affected/stale-uses base ours theirs merged))

(defn stale-since
  "The `stale-uses` that rebases of a change made, `g` its graph on `under`:
  `versions`, oldest first, are {:had :on}, functions from ids of units to
  those it had, and those that what it sat on had, {id unit}."
  [under g versions]
  (affected/stale-since under g versions))

(defn entry "What names unit `u` of graph `g`: {:in :name :file}." [g u] (affected/entry g u))

(defn tests
  "The tests of graph `g`, and what each may reach: [{:in :name :file
  :platform :key :reaches :impure}] (`robertluo.clodolt.clojure.reach/tests`)."
  [g]
  (reach/tests g))

(defn untested
  "The definitions of graph `g` that no pure test reaches, or those of them
  that are so since graph `base` (`robertluo.clodolt.clojure.reach/untested`)."
  ([g] (reach/untested g))
  ([base g] (reach/untested base g)))

(defn unused
  "The definitions of graph `g` that nothing uses, or those of them that are
  so since graph `base`; `called` answers the vars that a graph's own data
  calls (`robertluo.clodolt.clojure.unused/unused`)."
  ([called g] (unused/unused called g))
  ([called base g] (unused/unused called base g)))

(defn libraries
  "The libraries that code of graph `g` calls with no mark on it: [{:name
  :by}]."
  [g]
  (reach/libraries g))

(defn excerpt
  "What `vars` of graph `g` take to run on `platform`: {:namespaces [{:ns
  :path :units [{:id :name :text}]}] :outside [{:name :by}]}."
  [g platform vars]
  (excerpt/excerpt g platform vars))

(defn privates "The ids of the private vars of graph `g`." [g] (definition/privates g))

(defn holds?
  "Whether what require edge `edge` says holds on `platform`."
  [edge platform]
  (branches/holds? edge platform))

;; ---------------------------------------------------------------------------
;; Platforms

(def platforms "The platforms code runs on here, in the order they are told." platforms/names)

(defn in-order "Platforms `names` in that order, those not known here last." [names] (platforms/ordered names))
