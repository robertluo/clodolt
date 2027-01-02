(ns robertluo.clodolt.api.schema
  "The API's schema (docs/api.md) in Malli: the shape of every entity and
  node, of a project's tree as each role sees it, and of a caller's root,
  the projects it can see. Roles are not in it: a role is what its tree
  holds and the keys its collections take, a read's and those of the writes
  it may make. It only grows: new collections, new optional attributes, new
  node kinds."
  (:refer-clojure :exclude [identity])
  (:require [malli.core :as m]
            [malli.util :as mu]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.clojure :as clj]
            [sg.flybot.lasagna.pattern.malli :as pm]))

(def version "41")

(defn- closed [& entries] (into [:map {:closed true}] entries))
(defn- opt [k schema] [k {:optional true} schema])

(def ^:private spelling [:enum :alias :refer :qualified :same-ns :core])

(defn- node-of [kind & entries]
  [kind (apply closed [:node/kind [:= kind]] entries)])

(def ^:private items [:node/items [:vector [:ref ::node]]])
(def ^:private form [:node/form [:ref ::node]])
(def ^:private segments [:vector [:or (closed [:doc/text :string]) (closed [:doc/link [:ref ::node]])]])

(def ^:private node
  (into [:multi {:dispatch :node/kind}]
        (concat
         (for [k [:list :vector :set :map :fn]] (node-of k items))
         (for [k [:quote :syntax-quote :unquote :unquote-splicing :var :deref :eval :discard]] (node-of k form))
         (for [k [:string :number :char :regex]] (node-of k [:literal/text :string]))
         [(node-of :meta [:meta/value [:ref ::node]] form (opt :meta/old-style? :boolean))
          (node-of :namespaced-map
                   [:map/qualifier (closed (opt :map/ns :string) (opt :map/ns-ref :uuid)
                                           (opt :map/auto? :boolean) (opt :ref/spelling spelling))]
                   items)
          (node-of :reader-conditional items (opt :conditional/splicing? :boolean))
          (node-of :tagged [:tagged/tag :string] form)
          (node-of :symbol [:symbol/name :string] (opt :symbol/ns :string))
          (node-of :keyword [:keyword/name :string] (opt :keyword/ns :string) (opt :keyword/ns-ref :uuid)
                   (opt :keyword/auto? :boolean))
          (node-of :boolean [:boolean/value :boolean])
          (node-of :nil)
          ;; written, a reference may name what the change does not hold yet
          (node-of :ref (opt :ref/var :uuid) (opt :ref/name :string)
                   ;; what it is on another platform
                   (opt :ref/targets [:map-of :keyword [:or :uuid :string]]) (opt :ref/spelling spelling))
          (node-of :ns-ref (opt :ref/ns :uuid) (opt :ref/ns-name :string) (opt :ref/spelling spelling))
          (node-of :name (opt :name/var :uuid) (opt :name/ns :uuid) (opt :name/new :string))
          (node-of :doc [:doc/segments segments])
          ;; its text, or, when it has links, its segments
          (node-of :comment (opt :comment/text :string) (opt :comment/segments segments) (opt :comment/trailing? :boolean))])))

(def ^:private nodes [:vector [:ref ::node]])

(def ^:private change-id :string)

(def ^:private platform "A platform code runs on here." (into [:enum] clj/platforms))
(def ^:private function
  "A function as data: text, or in process a form too. What it may be is for
  `functions/made` to say."
  [:or :string [:fn {:error/message "is a function, (fn [base ours theirs] …)"} seq?]])
(def ^:private own-query
  [:and [:map-of :keyword :any] [:fn {:error/message "says of which change: :change/id"} #(string? (:change/id %))]])
(def ^:private attributes
  "Those of a kind: what each is, is for `kinds/made` to check."
  [:map-of :keyword [:map-of :keyword :any]])
(def ^:private own-id "What one of a kind of the project's is known by." [:map-of {:min 1 :max 1} :keyword :uuid])
(def ^:private files "Of which format files are, and where: {:markdown [\"docs/*.md\"]}." [:map-of {:min 1 :max 1} :keyword [:vector {:min 1} [:string {:min 1}]]])
(def ^:private declared "A platform a project may say it is for: another, too." [:and :keyword [:fn {:error/message "is a name like :clj"} simple-keyword?]])

(def ^:private about "What a decision is about." [:vector [:or (closed [:var/id :uuid]) (closed [:ns/id :uuid])]])
(def ^:private rule
  "Datalog clauses, or the text of them, which a pattern can hold; what they may
  be is `rules/check`'s to say."
  [:or [:string {:min 1}] [:vector {:min 1} :any]])

(defn- in-change [& entries] (apply closed [:change/id change-id] entries))

(defn- unit-entity [prefix & entries]
  (apply in-change
         [(keyword prefix "id") :uuid]
         [(keyword prefix "file") :string]
         [(keyword prefix "form") [:maybe [:ref ::node]]]
         [(keyword prefix "before") nodes]
         [(keyword prefix "after") nodes]
         ;; the vars of the macros it was expanded through, when it was
         (opt (keyword prefix "macros") [:vector :uuid])
         ;; before, form and after as qualified code (docs/ai.md), when asked for
         (opt (keyword prefix "code") :string)
         ;; what a write as code left out of what was attached, told by its answer alone
         (opt (keyword prefix "left-out") [:vector :string])
         entries))

(def project-name
  "What a project may be named: it is a key of the root, and its
  database's name by default."
  [:re "^[a-z][a-z0-9_-]{0,47}$"])

(def role [:enum :reader :member :admin])

(def identity
  "Who a request is from, as the application's authentication says: grants
  name the user; commits it makes carry name and email as their author."
  [:map [:user/name [:string {:min 1}]] [:user/email [:string {:min 1}]]])

(def ^:private failing (closed [:commit :string] [:why :string] [:since inst?]))
(def ^:private unsent (closed [:change :string] [:why :string] [:since inst?]))
(def ^:private away (closed [:why :string] [:since inst?]))

(def ^:private remotes
  "The projects elsewhere it fetches from and pushes to, by name. One of
  `:kind` :git is a Git repository: `:branches` are those it is kept in step
  with, all there are when it has none; `:starts` the Git commits that are
  commits here, what came before them being left there. What is in the way:
  `:failing`, by branch, the commit that could not be brought; `:away`, that
  it does not answer; `:left`, the branches that cannot be followed;
  `:rewritten`, by branch, where it was there before it was written anew;
  `:unsent`, by branch, the change that did not go out. `:out` are the
  branches that go out: none when it has none; `:sent` the Git commits that
  were made of commits here."
  [:map-of [:string {:min 1}]
   (closed [:url [:string {:min 1}]] [:project [:string {:min 1}]]
           (opt :kind [:= :git])
           (opt :branches [:set [:string {:min 1}]])
           (opt :starts [:map-of :string :string])
           (opt :out [:set [:string {:min 1}]])
           (opt :sent [:map-of :string :string])
           (opt :failing [:map-of :string failing])
           (opt :unsent [:map-of :string unsent])
           (opt :away away)
           (opt :left [:map-of :string :string])
           (opt :rewritten [:map-of :string (closed [:was :string] [:since inst?])]))])

(def registry
  "Every shape of the schema, by name."
  {::node node
   ::project (closed [:project/name :string] [:project/description :string] [:project/created inst?] [:project/trusted? :boolean]
                     (opt :project/directory :string)
                     (opt :project/test-command [:vector :string])
                     (opt :project/remotes remotes)
                     (opt :project/unreadable :string))
   ::registered (closed [:project/name :string]
                        [:project/description :string]
                        [:project/created inst?]
                        [:project/database :string]
                        [:project/deleted? :boolean]
                        (opt :project/directory :string)
                        (opt :project/unreadable :string))
   ::grant (closed [:grant/user :string] [:grant/role role])
   ::admin (closed [:admin/user :string])
   ::change (closed [:change/id change-id]
                    [:change/parents [:vector change-id]]
                    (opt :change/parent-commits [:vector :string])
                    [:change/description :string]
                    [:change/author (closed [:author/name :string] [:author/email :string])]
                    [:change/date inst?]
                    [:change/commit :string]
                    [:change/immutable? :boolean]
                    [:change/branches [:vector :string]]
                    [:change/conflicted? :boolean])
   ::remote (closed [:remote/name :string] [:remote/url :string] [:remote/project :string]
                    (opt :remote/kind [:= :git])
                    (opt :remote/only [:set :string])
                    (opt :remote/out [:set :string])
                    (opt :remote/away away)
                    (opt :remote/left [:map-of :string :string])
                    [:remote/branches
                     [:vector (closed [:branch/name :string]
                                      [:branch/state [:enum :even :behind :ahead :diverged :rewritten :there :here :none]]
                                      (opt :branch/here :string)
                                      (opt :branch/there :string)
                                      (opt :branch/ahead :int)
                                      (opt :branch/behind :int)
                                      (opt :branch/failing failing)
                                      (opt :branch/unsent unsent))]])
   ::branch (closed [:branch/name :string] [:branch/change change-id] [:branch/commit :string]
                    [:branch/protected? :boolean])
   ::commit (closed [:commit/id :string]
                    [:commit/code :string]
                    [:commit/parents [:vector :string]]
                    [:commit/change change-id]
                    [:commit/description :string]
                    [:commit/author (closed [:author/name :string] [:author/email :string])]
                    [:commit/date inst?]
                    ;; what it changes from its first parent, for another CloDolt
                    (opt :commit/pack bytes?))
   ::operation (closed [:op/id :string]
                       [:op/kind :keyword]
                       [:op/description :string]
                       [:op/user [:maybe :string]]
                       [:op/time inst?]
                       [:op/branches [:map-of :string change-id]]
                       (opt :op/change change-id)
                       (opt :op/undoes :string)
                       (opt :op/restores :string)
                       ;; what the temporary ids of a transaction became
                       (opt :op/tempids [:map-of :keyword [:or :uuid :string]])
                       ;; what its writes as code left out of definitions, by id
                       (opt :op/left-out [:map-of :uuid [:vector :string]]))
   ::require (closed (opt :require/ns :uuid)
                     (opt :require/name :string)
                     (opt :require/form [:ref ::node])
                     (opt :require/as :string)
                     (opt :require/as-alias :string)
                     (opt :require/refer [:vector :uuid])
                     (opt :require/refer-names [:vector :string])
                     (opt :require/refer-all? :boolean)
                     (opt :require/macros? :boolean)
                     (opt :require/on :keyword)
                     (opt :require/unless [:vector :keyword])
                     (opt :require/options nodes)
                     (opt :require/origin [:enum :derived :explicit]))
   ::namespace (in-change [:ns/id :uuid]
                          [:ns/name :string]
                          [:ns/external? :boolean]
                          (opt :ns/file :string)
                          (opt :ns/meta [:ref ::node])
                          (opt :ns/more-meta nodes)
                          (opt :ns/doc [:ref ::node])
                          (opt :ns/requires [:vector [:ref ::require]])
                          (opt :ns/clauses nodes)
                          (opt :ns/requires-at :int)
                          (opt :ns/before nodes)
                          (opt :ns/after nodes))
   ::var (in-change [:var/id :uuid]
                    [:var/ns :uuid]
                    [:var/name :string]
                    [:var/macro? :boolean]
                    [:var/external? :boolean]
                    (opt :var/definition :uuid))
   ::definition (unit-entity "definition" [:definition/vars [:vector :uuid]])
   ::method (unit-entity "method" (opt :method/multi :uuid))
   ::extension (unit-entity "extension" (opt :extension/protocol :uuid))
   ::file (in-change [:file/path :string]
                     [:file/dialect [:enum :clj :cljs :cljc :edn]]
                     (opt :file/ns :uuid)
                     [:file/head nodes]
                     [:file/order [:vector :uuid]])
   ::asset (in-change [:asset/path :string] [:asset/content bytes?] [:asset/executable? :boolean])
   ::decision (in-change [:decision/id :uuid]
                         [:decision/name :string]
                         [:decision/why :string]
                         [:decision/about about]
                         (opt :decision/where :string)
                         (opt :decision/check :keyword)
                         (opt :decision/enforced? :boolean)
                         (opt :decision/reports :string)
                         (opt :decision/passes :string))
   ::platform (in-change [:platform/name declared] (opt :platform/in [:vector :string]))
   ::violation (closed [:violation/decision (closed [:decision/id :uuid])]
                       [:violation/name :string]
                       [:violation/why :string]
                       [:violation/enforced? :boolean]
                       (opt :violation/check :keyword)
                       (opt :violation/state [:enum :unknown :running])
                       [:violation/found
                        [:sequential (closed [:violation/in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                                                         (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                                                         (closed [:file/path :string]) (closed [:var/id :uuid])
                                                         ;; what a check finds may be of a kind of the project's
                                                         own-id]]
                                         [:violation/item :string]
                                         (opt :violation/says :string)
                                         (opt :violation/file :string)
                                         (opt :violation/with [:vector :string]))]]
                       (opt :violation/error :string))
   ::kind (in-change [:kind/name :keyword] [:kind/attributes attributes] (opt :kind/merge :string) (opt :kind/format files) (opt :kind/part-of :keyword))
   ;; an entity of a kind of the project's, which says what else it has
   ::own [:map-of :keyword :any]
   ::conflict (in-change [:conflict/id :uuid]
                         [:conflict/kind [:enum :unit :rename :name-clash :order :decision :asset :entity :kind]]
                         [:conflict/subject [:or (closed [:definition/id :uuid])
                                             (closed [:var/id :uuid])
                                             (closed [:decision/id :uuid])
                                             (closed [:asset/path :string])
                                             (closed [:kind/name :keyword] (opt :entity/id :uuid) [:entity/attributes [:vector :keyword]])]]
                         [:conflict/labels (closed [:ours :string] [:theirs :string])]
                         (opt :conflict/error :string)
                         (opt :conflict/paths [:vector [:vector {:min 1} :any]])
                         (opt :conflict/definitions [:vector (closed [:definition/id :uuid])])
                         (opt :conflict/sides [:map-of :keyword :any]))
   ::diff (closed [:diff/change change-id]
                  [:diff/base [:maybe change-id]]
                  [:diff/entries [:sequential [:ref ::diff-entry]]])
   ::diff-entry (closed [:diff/collection :keyword] ; one of these collections, or a kind of the project's
                        [:diff/status [:enum :added :removed :changed]]
                        (opt :diff/old [:or [:ref ::namespace] [:ref ::var] [:ref ::definition] [:ref ::method]
                                        [:ref ::extension] [:ref ::file] [:ref ::asset] [:ref ::decision] [:ref ::platform]
                                        [:ref ::kind] [:ref ::own]])
                        (opt :diff/new [:or [:ref ::namespace] [:ref ::var] [:ref ::definition] [:ref ::method]
                                        [:ref ::extension] [:ref ::file] [:ref ::asset] [:ref ::decision] [:ref ::platform]
                                        [:ref ::kind] [:ref ::own]]))
   ::reference (closed [:reference/in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                                       (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                                       (closed [:file/path :string])]]
                       [:reference/count :int])
   ;; one of a kind of the project's that refers to something
   ::mention (closed [:mention/kind :keyword] [:mention/attributes [:vector :keyword]] [:mention/entity [:ref ::own]])
   ::stale-use (let [in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                         (closed [:extension/id :uuid]) (closed [:ns/id :uuid]) (closed [:file/path :string])]]
                 (closed [:stale/in in] [:stale/name :string] [:stale/file :string] [:stale/side change-id]
                         [:stale/uses [:vector (closed [:affected/in in] [:affected/name :string]
                                                       [:affected/how [:vector [:enum :arguments :body]]])]]))
   ::affected (let [in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                        (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                        (closed [:file/path :string]) (closed [:asset/path :string]) (closed [:decision/id :uuid])
                        (closed [:platform/name declared])]
                    entry (fn [& more] [:sequential (apply closed [:affected/in in] [:affected/name :string]
                                                       [:affected/file :string] more)])]
                (closed [:affected/changed (entry [:affected/how [:vector [:enum :added :removed :renamed :arguments
                                                                           :body :examples :requires :text]]])]
                        [:affected/direct (entry [:affected/uses [:vector :string]])]
                        [:affected/reached (entry)]
                        [:affected/tests [:vector :string]]
                        [:affected/decisions [:sequential (closed [:affected/in in] [:affected/name :string] [:affected/why :string]
                                                              [:affected/about [:vector :string]])]]
                        [:affected/entities [:sequential (closed [:affected/in own-id] [:affected/kind :keyword] [:affected/name :string]
                                                             [:affected/about [:vector :string]])]]))
   ;; names in a text that are said as those of the code are, and are nothing's
   ::dead-name (closed [:dead/in own-id] [:dead/kind :keyword] [:dead/name :string] [:dead/attribute :keyword]
                       [:dead/names [:vector :string]])})

(def ^:private options {:registry (merge (m/default-schemas) (mu/schemas) registry)})

(defn schema
  "Shape `k` of the registry (e.g. ::change), as a Malli schema."
  [k]
  (m/schema [:ref k] options))

(defn- code
  "A collection of a change's code: looked up with :change/id and the entity's
  key, or :change/id alone for all of them."
  [k key-entries]
  [:map-of
   (apply closed [:change/id change-id] (for [[kk s] key-entries] (opt kk s)))
   [:or [:ref k] [:sequential [:ref k]]]])

;; ---------------------------------------------------------------------------
;; Writes

(def ^:private change-writes
  {:query (closed [:change/id change-id])
   :create (closed [:change/parents [:vector {:min 1 :max 2} change-id]]
                   (opt :change/description :string))
   :update (closed (opt :change/description :string)
                   (opt :change/parents [:vector {:min 1 :max 1} change-id]))})

(def ^:private branch-writes
  {:query (closed [:branch/name :string])
   :create (closed [:branch/name [:string {:min 1}]] [:branch/change change-id])
   :update (closed [:branch/change change-id])})

(def ^:private squash (closed [:op/kind [:= :squash]] [:op/change change-id]))

(def ^:private reread (closed [:op/kind [:= :reread]] [:op/change change-id]))

(def ^:private push
  "Branches moved to commits sent before, from where the sender saw them."
  (closed [:op/kind [:= :push]]
          [:op/moves [:map-of {:min 1} [:string {:min 1}] (closed [:from [:maybe :string]] [:to :string])]]))

(def ^:private fetch
  "Where the branches of a remote are, all of them, their commits sent before;
  and the branches here that move along."
  (closed [:op/kind [:= :fetch]]
          [:op/remote [:string {:min 1}]]
          [:op/seen [:map-of [:string {:min 1}] :string]]
          (opt :op/moves [:map-of [:string {:min 1}] (closed [:from :string] [:to :string])])))

(def ^:private view-sync
  "A directory view written into its change: what it changed since commit
  :op/base (without it, the change as it is), as entities, and the ids of
  what it removed."
  (closed [:op/kind [:= :sync]]
          [:op/change change-id]
          (opt :op/base :string)
          (opt :op/branch :string)
          (opt :op/entities (closed (opt :namespaces [:vector [:ref ::namespace]])
                                    (opt :vars [:vector [:ref ::var]])
                                    (opt :definitions [:vector [:ref ::definition]])
                                    (opt :methods [:vector [:ref ::method]])
                                    (opt :extensions [:vector [:ref ::extension]])
                                    (opt :files [:vector [:ref ::file]])
                                    (opt :assets [:vector [:ref ::asset]])
                                    (opt :decisions [:vector [:ref ::decision]])
                                    (opt :platforms [:vector [:ref ::platform]])
                                    (opt :kinds [:vector [:ref ::kind]])
                                    (opt :entities [:vector [:ref ::own]])))
          (opt :op/removed (closed (opt :namespaces [:vector :uuid])
                                   (opt :vars [:vector :uuid])
                                   (opt :definitions [:vector :uuid])
                                   (opt :methods [:vector :uuid])
                                   (opt :extensions [:vector :uuid])
                                   (opt :files [:vector :string])
                                   (opt :assets [:vector :string])
                                   (opt :decisions [:vector :uuid])
                                   (opt :platforms [:vector platform])
                                   (opt :kinds [:vector :keyword])
                                   (opt :entities [:vector [:map-of :keyword :uuid]])
                                   (opt :conflicts [:vector :uuid])))))

(def ^:private transact
  "Effects done as one operation, which says why. Each is checked as the write
  it is when it is done."
  (closed [:op/kind [:= :transact]]
          [:op/description [:string {:min 1}]]
          [:op/effects [:vector {:min 1}
                        [:tuple :keyword
                         [:maybe [:map-of :keyword :any]]
                         [:maybe [:map-of :keyword :any]]]]]))

(defn- code-writes
  "What a change's code may be written with, per collection."
  []
  (let [q (fn [& ks] (apply closed [:change/id change-id] ks))
        unit (fn [prefix]
               (let [k #(keyword prefix %)
                     parts [(opt (k "before") nodes) (opt (k "after") nodes) (opt (k "follows") [:maybe :uuid])]]
                 {:query (q [(k "id") :uuid])
                  :create (apply closed [:change/id change-id] [(k "file") :string] (opt (k "form") [:ref ::node])
                                 (opt (k "code") :string) parts)
                  :update (apply closed (opt (k "form") [:ref ::node]) (opt (k "code") :string)
                                 ;; another file: it moves there
                                 (cond->> parts (= "definition" prefix) (cons (opt :definition/file :string))))}))
        ns-parts [(opt :ns/meta [:maybe [:ref ::node]]) (opt :ns/more-meta nodes) (opt :ns/doc [:maybe [:ref ::node]]) (opt :ns/requires [:vector [:ref ::require]])
                  (opt :ns/clauses nodes) (opt :ns/requires-at [:int {:min 0}]) (opt :ns/before nodes) (opt :ns/after nodes)]]
    {:vars {:query (q [:var/id :uuid]) :update (closed [:var/name [:string {:min 1}]])}
     :namespaces {:query (q [:ns/id :uuid])
                  :create (apply closed [:change/id change-id] [:ns/name [:string {:min 1}]] [:ns/file :string] ns-parts)
                  :update (apply closed (opt :ns/name [:string {:min 1}]) ns-parts)}
     :definitions (unit "definition")
     :methods (unit "method")
     :extensions (unit "extension")
     :files {:query (q [:file/path :string])
             :create (closed [:change/id change-id] [:file/path :string]
                             (opt :file/dialect [:enum :clj :cljs :cljc :edn]) (opt :file/head nodes))
             :update (closed (opt :file/path :string) (opt :file/order [:vector :uuid]) (opt :file/head nodes))}
     :assets {:query (q [:asset/path :string])
              :create (closed [:change/id change-id] [:asset/path :string] [:asset/content bytes?]
                              (opt :asset/executable? :boolean))
              :update (closed (opt :asset/content bytes?) (opt :asset/executable? :boolean))}
     :decisions {:query (q [:decision/id :uuid])
                 :create (closed [:change/id change-id] [:decision/name [:string {:min 1}]] (opt :decision/why :string)
                                 (opt :decision/about about) (opt :decision/where rule) (opt :decision/check :keyword)
                                 (opt :decision/enforced? :boolean)
                                 (opt :decision/reports rule) (opt :decision/passes rule))
                 :update (closed (opt :decision/name [:string {:min 1}]) (opt :decision/why :string)
                                 (opt :decision/about about) (opt :decision/where [:maybe rule]) (opt :decision/check [:maybe :keyword])
                                 (opt :decision/enforced? :boolean)
                                 (opt :decision/reports [:maybe rule]) (opt :decision/passes [:maybe rule]))}
     :platforms {:query (q [:platform/name declared])
                 :create (closed [:change/id change-id] [:platform/name declared] (opt :platform/in [:vector [:string {:min 1}]]))
                 :update (closed [:platform/in [:maybe [:vector [:string {:min 1}]]]])}
     :kinds {:query (q [:kind/name :keyword])
             :create (closed [:change/id change-id] [:kind/name :keyword] (opt :kind/attributes attributes) (opt :kind/merge function) (opt :kind/format files))
             :update (closed (opt :kind/attributes attributes) (opt :kind/merge [:maybe function]) (opt :kind/format files))}
     :conflicts {:query (q [:conflict/id :uuid])
                 :update (closed [:conflict/take [:enum :base :ours :theirs]])}}))

(def ^:private project-writes
  {:query (closed [:project/name :string])
   :update (closed (opt :project/description :string)
                   (opt :project/directory [:maybe [:string {:min 1}]])
                   (opt :project/test-command [:maybe [:vector {:min 1} [:string {:min 1}]]])
                   (opt :project/remotes [:maybe remotes])
                   (opt :project/trusted? :boolean))})

(def ^:private grant-writes
  {:query (closed [:grant/user :string])
   :create (closed [:grant/user [:string {:min 1}]] [:grant/role role])
   :update (closed [:grant/role role])})

(def ^:private registry-writes
  {:query (closed [:project/name :string])
   :create (closed [:project/name project-name]
                   (opt :project/description :string)
                   (opt :project/database project-name)
                   (opt :project/admin [:string {:min 1}]))
   :update (closed (opt :project/description :string)
                   (opt :project/deleted? [:= false]))})

(def ^:private admin-writes
  {:query (closed [:admin/user :string])
   :create (closed [:admin/user [:string {:min 1}]])})

(defn- role-writes
  "What `role` may write in a project, per collection, as Malli forms."
  [role]
  (let [code (code-writes)]
    (case role
      :reader {}
      :member (merge code
                     {:changes change-writes
                      :commits {:create [:ref ::commit]}
                      :branches branch-writes
                      :operations {:create [:multi {:dispatch :op/kind}
                                            [:squash squash]
                                            [:reread reread]
                                            [:push push]
                                            [:sync view-sync]
                                            [:transact transact]]}})
      :admin (merge code
                    {:changes change-writes
                     :commits {:create [:ref ::commit]}
                     :branches branch-writes
                     :operations {:create [:multi {:dispatch :op/kind}
                                           [:squash squash]
                                           [:reread reread]
                                           [:push push]
                                           [:sync view-sync]
                                           [:fetch fetch]
                                           [:transact transact]
                                           [:undo (closed [:op/kind [:= :undo]])]
                                           [:restore (closed [:op/kind [:= :restore]] [:op/restores :string])]]}
                     :project project-writes
                     :grants grant-writes}))))

;; ---------------------------------------------------------------------------
;; Trees

(def ^:private collections
  "A project's collections, in every role's tree: [:listed query entity] is
  listed whole and looked up, [:map-of query answer] only looked up."
  [[:project [:listed (closed [:project/name :string]) [:ref ::project]]]
   [:changes [:listed (closed (opt :change/id change-id) (opt :change/commit :string) (opt :branch/name :string)) [:ref ::change]]]
   [:changes/found [:map-of (closed (opt :change/id change-id) (opt :branch/name :string) (opt :change/matching :string)) [:sequential [:ref ::change]]]]
   [:branches [:listed (closed [:branch/name :string]) [:ref ::branch]]]
   [:remotes [:listed (closed [:remote/name :string]) [:ref ::remote]]]
   [:commits [:map-of [:or (closed [:commit/id :string])
                                           (closed [:branch/name :string] (opt :commit/since [:vector :string]))]
              [:or [:ref ::commit] [:sequential [:ref ::commit]]]]]
   [:operations [:listed (closed [:op/id :string]) [:ref ::operation]]]
   [:totals [:map-of [:or (closed [:total/of [:enum :changes :operations]])
                      (closed [:total/of [:= :changes/found]] (opt :change/id change-id) (opt :branch/name :string) (opt :change/matching :string))
                      (closed [:total/of [:= :diffs]] [:change/id change-id] (opt :diff/units? :boolean))]
             :int]]
   [:namespaces (code ::namespace [[:ns/id :uuid] [:ns/name :string]])]
   [:vars (code ::var [[:var/id :uuid] [:var/ns :string] [:var/name :string]])]
   [:definitions (code ::definition [[:definition/id :uuid]])]
   [:methods (code ::method [[:method/id :uuid]])]
   [:extensions (code ::extension [[:extension/id :uuid]])]
   [:files (code ::file [[:file/path :string]])]
   [:assets (code ::asset [[:asset/path :string]])]
   [:decisions (code ::decision [[:decision/id :uuid] [:decision/name :string]])]
   [:platforms (code ::platform [[:platform/name declared]])]
   [:kinds (code ::kind [[:kind/name :keyword]])]
   [:conflicts (code ::conflict [[:conflict/id :uuid]])]
   [:references [:map-of (closed [:change/id change-id] [:var/id :uuid]) [:sequential [:ref ::reference]]]]
   [:entities [:map-of (closed [:change/id change-id]) [:sequential [:ref ::own]]]]
   [:mentions [:map-of own-query [:sequential [:ref ::mention]]]]
   [:files/text [:map-of (closed [:change/id change-id] [:file/path :string]) :string]]
   [:diffs [:map-of (closed [:change/id change-id] (opt :diff/units? :boolean)) [:ref ::diff]]]
   [:files/diffs [:map-of (closed [:change/id change-id] (opt :diff/base change-id) (opt :file/path :string))
                  [:sequential (closed [:file/path :string]
                                   [:diff/status [:enum :added :removed :changed]]
                                   (opt :text/old :string)
                                   (opt :text/new :string)
                                   (opt :file/binary? :boolean))]]]
   [:affected [:map-of (closed [:change/id change-id] (opt :diff/base change-id)) [:ref ::affected]]]
   [:dead-names [:map-of (closed [:change/id change-id]) [:sequential [:ref ::dead-name]]]]
   [:stale-uses [:map-of (closed [:change/id change-id] (opt :change/with change-id)) [:sequential [:ref ::stale-use]]]]
   [:untested [:map-of (closed [:change/id change-id] (opt :diff/base [:maybe change-id]))
               [:sequential (closed [:untested/in (closed [:definition/id :uuid])] [:untested/name :string] [:untested/file :string]
                                (opt :untested/impure? :boolean) (opt :untested/connected? :boolean))]]]
   [:unused [:map-of (closed [:change/id change-id] (opt :diff/base [:maybe change-id]))
             [:sequential (closed [:unused/in (closed [:definition/id :uuid])] [:unused/name :string] [:unused/file :string]
                              (opt :unused/private? :boolean) (opt :unused/tested? :boolean) (opt :unused/by [:vector :string]))]]]
   [:violations [:map-of (closed [:change/id change-id] (opt :diff/base [:maybe change-id])
                                 (opt :check/run? :boolean) (opt :check/wait-ms [:int {:min 0 :max 600000}]))
                 [:sequential [:ref ::violation]]]]
   [:history [:map-of [:or (closed [:change/id change-id] [:var/id :uuid])
                                           (closed [:change/id change-id] [:ns/id :uuid])
                                           (closed [:change/id change-id] [:asset/path :string])
                                           (closed [:change/id change-id] [:entity/id :uuid])]
              [:sequential (closed [:history/change change-id]
                               [:history/base [:maybe change-id]]
                               [:history/description :string]
                               [:history/author (closed [:author/name :string] [:author/email :string])]
                               [:history/date inst?]
                               [:history/entries [:sequential [:ref ::diff-entry]]])]]]
   [:assets/index [:map-of (closed [:change/id change-id])
                   [:sequential (closed [:asset/path :string] [:asset/size :int] [:asset/executable? :boolean])]]]])

(def ^:private role-taken
  "What each role may write, per collection; a server admin, in the registry.
  What is looked up by a :query is deleted by it too, but a var: it goes with
  its definition."
  (update-vals {:reader (role-writes :reader)
                :member (role-writes :member)
                :admin (role-writes :admin)
                :server-admin {:registry registry-writes :admins admin-writes}}
               (fn [writes]
                 (into {} (for [[k w] writes]
                            [k (update-vals (cond-> w (and (:query w) (not= :vars k)) (assoc :delete (:query w)))
                                            #(m/schema % options))])))))

(def ^:private own-writes
  "What entities of a kind the project declares may be written with. What they are is
  for the kind to say, in the change written (`robertluo.clodolt.kinds`)."
  (update-vals {:query own-query :delete own-query :create own-query :update [:map-of [:or :keyword [:vector {:min 1} :any]] :any]}
               #(m/schema % options)))

(defn writes
  "The writes `role` (:server-admin for the server's own) may make on collection
  `k`: its :query :create :update :delete, those there are, as Malli schemas.
  Nil when it takes none."
  [role k]
  (or (get-in role-taken [role k])
      (when (and (kinds/own? k) (#{:member :admin} role)) own-writes)))

(defn- entry
  "Collection entry [k schema], its keys those it is read by and those of the
  writes `w`, each by the name of what it does."
  [[k [type read answer]] {:keys [query create update delete]}]
  (let [looked-up [:map-of
                   (cond-> [:orn [:read read]]
                     create (conj [:create [:tuple :nil create]])
                     update (conj [:update [:tuple query update]])
                     delete (conj [:delete [:tuple delete :nil]]))
                   answer]]
    [k (if (= :listed type) [:or [:sequential answer] looked-up] looked-up)]))

(defn- tree
  "A project's tree as `role` sees it, with collections `more`, {name schema},
  that are only read, and those of `own`, the kinds it declares."
  [role more own]
  (m/schema (into [:map {:closed true}]
                  (map (fn [[k :as c]] (entry c (when-not (contains? more k) (writes role k)))))
                  (cond-> (into collections (for [k own :when (not (contains? more k))] [k [:map-of own-query [:or [:ref ::own] [:sequential [:ref ::own]]]]]))
                    (= :admin role) (conj [:grants [:listed (closed [:grant/user :string]) [:ref ::grant]]])
                    true (into (sort-by key more))))
            options))

(def ^:private role-trees
  {:reader (tree :reader nil nil)
   :member (tree :member nil nil)
   :admin (tree :admin nil nil)})

(def trees
  "A project's tree as each role sees it. A reader's collections take no
  writes; a member's take writes on history and code; an admin's take all
  of them, undo and restore among the operations, and hold the project's
  grants."
  (update-vals role-trees pm/schema))

(def ^:private tree-with "Kept: a server's collections are few, and always the same." (memoize tree))

(def ^:private pattern-tree-with (memoize (comp pm/schema tree)))

(defn tree-of
  "A project's tree as `role` sees it, `more` being the collections it holds besides, {name
  schema}, Malli forms, and `own` the kinds it declares."
  ([role more] (tree-of role more nil))
  ([role more own] (if (or (seq more) (seq own)) (pattern-tree-with role more own) (trees role))))

(def ^:private registry-entry
  (entry [:registry [:listed (closed [:project/name :string]) [:ref ::registered]]]
         (writes :server-admin :registry)))

(def ^:private admins-entry
  (entry [:admins [:listed (closed [:admin/user :string]) [:ref ::admin]]]
         (writes :server-admin :admins)))

(defn root
  "A caller's schema: `projects`, {project-name role}, the projects it can
  see, each with its role's tree; and, for a server admin, the registry of
  every project, and the server's admins. `more` are the collections a server has besides, {name
  schema}, Malli forms; `own` the kinds each project declares, {project-name kinds};
  `servers` the collections of the server itself, a server admin's, as `more`."
  ([projects server-admin?] (root projects server-admin? nil nil nil))
  ([projects server-admin? more own servers]
  (pm/schema
   (m/schema (cond-> [:map {:closed true :version version}
                     [:projects (into [:map {:closed true}]
                                      (for [[p r] (sort-by key projects)] [(keyword p) (if (or (seq more) (seq (get own p))) (tree-with r more (get own p)) (role-trees r))]))]]
              server-admin? (-> (conj registry-entry admins-entry) (into (sort-by key servers))))
            options))))
