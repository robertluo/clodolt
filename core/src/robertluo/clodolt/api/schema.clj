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
            [sg.flybot.lasagna.collection.malli :as coll-malli]))

(def version "16")

(defn- closed [& entries] (into [:map {:closed true}] entries))
(defn- opt [k schema] [k {:optional true} schema])

(def ^:private spelling [:enum :alias :refer :qualified :same-ns :core])

(defn- node-of [kind & entries]
  [kind (apply closed [:node/kind [:= kind]] entries)])

(def ^:private items [:node/items [:vector [:ref ::node]]])
(def ^:private form [:node/form [:ref ::node]])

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
          (node-of :ref (opt :ref/var :uuid) (opt :ref/name :string) (opt :ref/spelling spelling))
          (node-of :ns-ref (opt :ref/ns :uuid) (opt :ref/ns-name :string) (opt :ref/spelling spelling))
          (node-of :name (opt :name/var :uuid) (opt :name/ns :uuid) (opt :name/new :string))
          (node-of :doc [:doc/segments [:vector [:or (closed [:doc/text :string])
                                                 (closed [:doc/link [:ref ::node]])]]])
          (node-of :comment [:comment/text :string] (opt :comment/trailing? :boolean))])))

(def ^:private nodes [:vector [:ref ::node]])

(def ^:private change-id :string)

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

(def ^:private remotes
  "The projects elsewhere it fetches from and pushes to, by name."
  [:map-of [:string {:min 1}] (closed [:url [:string {:min 1}]] [:project [:string {:min 1}]])])

(def registry
  "Every shape of the schema, by name."
  {::node node
   ::project (closed [:project/name :string] [:project/description :string] [:project/created inst?]
                     (opt :project/directory :string)
                     (opt :project/test-command [:vector :string])
                     (opt :project/remotes remotes))
   ::evaluation (closed [:eval/change change-id]
                        [:eval/commit :string]
                        (opt :eval/value :string)
                        (opt :eval/failed [:vector (closed [:eval/name :string]
                                                           (opt :eval/unit :uuid)
                                                           (opt :eval/line :int)
                                                           [:eval/message :string]
                                                           (opt :eval/type :string))])
                        (opt :eval/refused :string)
                        (opt :eval/thrown (closed [:eval/message :string]
                                                  [:eval/type :string]
                                                  (opt :eval/data :string)
                                                  [:eval/at [:vector (closed [:eval/name :string] [:eval/unit :uuid] [:eval/line :int])]]))
                        (opt :eval/out :string)
                        (opt :eval/loaded [:vector :string])
                        (opt :eval/again [:vector :string])
                        (opt :eval/restarted :string))
   ::test-run (closed [:test/change change-id]
                      [:test/commit :string]
                      [:test/namespaces [:vector :string]]
                      [:test/state [:enum :running :done]]
                      [:test/started inst?]
                      (opt :test/finished inst?)
                      (opt :test/passed? :boolean)
                      (opt :test/exit :int)
                      (opt :test/counts (closed [:tests :int] [:assertions :int] [:failures :int] [:errors :int]))
                      (opt :test/failures [:vector (closed [:test/var :string]
                                                           [:test/kind [:enum :fail :error]]
                                                           [:test/file :string]
                                                           [:test/line [:maybe :int]]
                                                           (opt :test/message :string)
                                                           (opt :test/expected :string)
                                                           (opt :test/actual :string))])
                      (opt :test/output :string)
                      (opt :test/error :string))
   ::registered (closed [:project/name :string]
                        [:project/description :string]
                        [:project/created inst?]
                        [:project/database :string]
                        [:project/deleted? :boolean]
                        (opt :project/directory :string))
   ::grant (closed [:grant/user :string] [:grant/role role])
   ::change (closed [:change/id change-id]
                    [:change/parents [:vector change-id]]
                    [:change/description :string]
                    [:change/author (closed [:author/name :string] [:author/email :string])]
                    [:change/date inst?]
                    [:change/commit :string]
                    [:change/immutable? :boolean]
                    [:change/branches [:vector :string]]
                    [:change/conflicted? :boolean])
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
                       (opt :op/restores :string))
   ::require (closed (opt :require/ns :uuid)
                     (opt :require/name :string)
                     (opt :require/form [:ref ::node])
                     (opt :require/as :string)
                     (opt :require/as-alias :string)
                     (opt :require/refer [:vector :uuid])
                     (opt :require/refer-names [:vector :string])
                     (opt :require/refer-all? :boolean)
                     (opt :require/options nodes)
                     (opt :require/origin [:enum :derived :explicit]))
   ::namespace (in-change [:ns/id :uuid]
                          [:ns/name :string]
                          [:ns/external? :boolean]
                          (opt :ns/file :string)
                          (opt :ns/meta [:ref ::node])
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
                         (opt :decision/enforced? :boolean))
   ::violation (closed [:violation/decision (closed [:decision/id :uuid])]
                       [:violation/name :string]
                       [:violation/why :string]
                       [:violation/enforced? :boolean]
                       [:violation/found
                        [:vector (closed [:violation/in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                                                         (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                                                         (closed [:file/path :string]) (closed [:var/id :uuid])]]
                                         [:violation/item :string]
                                         (opt :violation/file :string)
                                         (opt :violation/with [:vector :string]))]]
                       (opt :violation/error :string))
   ::conflict (in-change [:conflict/id :uuid]
                         [:conflict/kind [:enum :unit :rename :name-clash :decision :asset]]
                         [:conflict/subject [:or (closed [:definition/id :uuid])
                                             (closed [:var/id :uuid])
                                             (closed [:decision/id :uuid])
                                             (closed [:asset/path :string])]]
                         [:conflict/labels (closed [:ours :string] [:theirs :string])]
                         (opt :conflict/sides [:map-of :keyword :any]))
   ::diff (closed [:diff/change change-id]
                  [:diff/base [:maybe change-id]]
                  [:diff/entries [:vector [:ref ::diff-entry]]])
   ::diff-entry (closed [:diff/collection [:enum :namespaces :vars :definitions :methods :extensions :files :assets :decisions]]
                        [:diff/status [:enum :added :removed :changed]]
                        (opt :diff/old [:or [:ref ::namespace] [:ref ::var] [:ref ::definition] [:ref ::method]
                                        [:ref ::extension] [:ref ::file] [:ref ::asset] [:ref ::decision]])
                        (opt :diff/new [:or [:ref ::namespace] [:ref ::var] [:ref ::definition] [:ref ::method]
                                        [:ref ::extension] [:ref ::file] [:ref ::asset] [:ref ::decision]]))
   ::reference (closed [:reference/in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                                       (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                                       (closed [:file/path :string])]]
                       [:reference/count :int])
   ::stale-use (let [in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                         (closed [:extension/id :uuid]) (closed [:ns/id :uuid]) (closed [:file/path :string])]]
                 (closed [:stale/in in] [:stale/name :string] [:stale/file :string] [:stale/side change-id]
                         [:stale/uses [:vector (closed [:affected/in in] [:affected/name :string]
                                                       [:affected/how [:vector [:enum :arguments :body]]])]]))
   ::affected (let [in [:or (closed [:definition/id :uuid]) (closed [:method/id :uuid])
                        (closed [:extension/id :uuid]) (closed [:ns/id :uuid])
                        (closed [:file/path :string]) (closed [:asset/path :string]) (closed [:decision/id :uuid])]
                    entry (fn [& more] [:vector (apply closed [:affected/in in] [:affected/name :string]
                                                       [:affected/file :string] more)])]
                (closed [:affected/changed (entry [:affected/how [:vector [:enum :added :removed :renamed :arguments
                                                                           :body :requires :text]]])]
                        [:affected/direct (entry [:affected/uses [:vector :string]])]
                        [:affected/reached (entry)]
                        [:affected/tests [:vector :string]]
                        [:affected/decisions [:vector (closed [:affected/in in] [:affected/name :string] [:affected/why :string]
                                                              [:affected/about [:vector :string]])]]))})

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
   [:or [:ref k] [:vector [:ref k]]]])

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
                                    (opt :decisions [:vector [:ref ::decision]])))
          (opt :op/removed (closed (opt :namespaces [:vector :uuid])
                                   (opt :vars [:vector :uuid])
                                   (opt :definitions [:vector :uuid])
                                   (opt :methods [:vector :uuid])
                                   (opt :extensions [:vector :uuid])
                                   (opt :files [:vector :string])
                                   (opt :assets [:vector :string])
                                   (opt :decisions [:vector :uuid])
                                   (opt :conflicts [:vector :uuid])))))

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
        ns-parts [(opt :ns/meta [:ref ::node]) (opt :ns/doc [:ref ::node]) (opt :ns/requires [:vector [:ref ::require]])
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
                                 (opt :decision/about about) (opt :decision/where rule) (opt :decision/enforced? :boolean))
                 :update (closed (opt :decision/name [:string {:min 1}]) (opt :decision/why :string)
                                 (opt :decision/about about) (opt :decision/where [:maybe rule])
                                 (opt :decision/enforced? :boolean))}
     :conflicts {:query (q [:conflict/id :uuid])
                 :update (closed [:conflict/take [:enum :base :ours :theirs]])}}))

(def ^:private project-writes
  {:query (closed [:project/name :string])
   :update (closed (opt :project/description :string)
                   (opt :project/directory [:maybe [:string {:min 1}]])
                   (opt :project/test-command [:maybe [:vector {:min 1} [:string {:min 1}]]])
                   (opt :project/remotes [:maybe remotes]))})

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
                                            [:push push]
                                            [:sync view-sync]]}})
      :admin (merge code
                    {:changes change-writes
                     :commits {:create [:ref ::commit]}
                     :branches branch-writes
                     :operations {:create [:multi {:dispatch :op/kind}
                                           [:squash squash]
                                           [:push push]
                                           [:sync view-sync]
                                           [:fetch fetch]
                                           [:undo (closed [:op/kind [:= :undo]])]
                                           [:restore (closed [:op/kind [:= :restore]] [:op/restores :string])]]}
                     :project project-writes
                     :grants grant-writes}))))

;; ---------------------------------------------------------------------------
;; Trees

(def ^:private collections
  "A project's collections, in every role's tree."
  [[:project [:vector {:ilookup (closed [:project/name :string])} [:ref ::project]]]
   [:changes [:vector {:ilookup (closed (opt :change/id change-id) (opt :branch/name :string))} [:ref ::change]]]
   [:branches [:vector {:ilookup (closed [:branch/name :string])} [:ref ::branch]]]
   [:commits [:map-of [:or (closed [:commit/id :string])
                                           (closed [:branch/name :string] (opt :commit/since [:vector :string]))]
              [:or [:ref ::commit] [:vector [:ref ::commit]]]]]
   [:operations [:vector {:ilookup (closed [:op/id :string])} [:ref ::operation]]]
   [:namespaces (code ::namespace [[:ns/id :uuid] [:ns/name :string]])]
   [:vars (code ::var [[:var/id :uuid] [:var/ns :string] [:var/name :string]])]
   [:definitions (code ::definition [[:definition/id :uuid]])]
   [:methods (code ::method [[:method/id :uuid]])]
   [:extensions (code ::extension [[:extension/id :uuid]])]
   [:files (code ::file [[:file/path :string]])]
   [:assets (code ::asset [[:asset/path :string]])]
   [:decisions (code ::decision [[:decision/id :uuid] [:decision/name :string]])]
   [:conflicts (code ::conflict [[:conflict/id :uuid]])]
   [:references [:map-of (closed [:change/id change-id] [:var/id :uuid]) [:vector [:ref ::reference]]]]
   [:files/text [:map-of (closed [:change/id change-id] [:file/path :string]) :string]]
   [:diffs [:map-of (closed [:change/id change-id]) [:ref ::diff]]]
   [:files/diffs [:map-of (closed [:change/id change-id] (opt :diff/base change-id) (opt :file/path :string))
                  [:vector (closed [:file/path :string]
                                   [:diff/status [:enum :added :removed :changed]]
                                   (opt :text/old :string)
                                   (opt :text/new :string)
                                   (opt :file/binary? :boolean))]]]
   [:affected [:map-of (closed [:change/id change-id] (opt :diff/base change-id)) [:ref ::affected]]]
   [:stale-uses [:map-of (closed [:change/id change-id] (opt :change/with change-id)) [:vector [:ref ::stale-use]]]]
   [:violations [:map-of (closed [:change/id change-id] (opt :diff/base [:maybe change-id])) [:vector [:ref ::violation]]]]
   [:test-runs [:map-of (closed [:change/id change-id]
                                                (opt :test/namespaces [:vector [:string {:min 1}]])
                                                (opt :test/run? :boolean)
                                                (opt :test/wait-ms [:int {:min 0 :max 600000}]))
                [:maybe [:ref ::test-run]]]]
   [:evals [:map-of (closed [:change/id change-id]
                            (opt :eval/ns [:string {:min 1}])
                            (opt :eval/code [:string {:min 1}])
                            (opt :eval/fresh? :boolean)
                            (opt :eval/timeout-ms [:int {:min 1 :max 600000}]))
            [:maybe [:ref ::evaluation]]]]
   [:history [:map-of [:or (closed [:change/id change-id] [:var/id :uuid])
                                           (closed [:change/id change-id] [:ns/id :uuid])
                                           (closed [:change/id change-id] [:asset/path :string])]
              [:vector (closed [:history/change change-id]
                               [:history/base [:maybe change-id]]
                               [:history/entries [:vector [:ref ::diff-entry]]])]]]
   [:assets/index [:map-of (closed [:change/id change-id])
                   [:vector (closed [:asset/path :string] [:asset/size :int] [:asset/executable? :boolean])]]]])

(def ^:private role-taken
  "What each role may write, per collection; a server admin, in the registry.
  What is looked up by a :query is deleted by it too, but a var: it goes with
  its definition."
  (update-vals {:reader (role-writes :reader)
                :member (role-writes :member)
                :admin (role-writes :admin)
                :server-admin {:registry registry-writes}}
               (fn [writes]
                 (into {} (for [[k w] writes]
                            [k (update-vals (cond-> w (and (:query w) (not= :vars k)) (assoc :delete (:query w)))
                                            #(m/schema % options))])))))

(defn writes
  "The writes `role` (:server-admin for the registry) may make on collection
  `k`: its :query :create :update :delete, those there are, as Malli schemas.
  Nil when it takes none."
  [role k]
  (get-in role-taken [role k]))

(defn- entry
  "Collection entry [k schema], its keys those it is read by and those of the
  writes `w`."
  [[k [type a b]] {:keys [query create update delete]}]
  (let [keys-of (fn [read]
                  (coll-malli/key-schema (cond-> {:read (m/schema read options)}
                                           create (assoc :create create)
                                           update (assoc :update [query update])
                                           delete (assoc :delete delete))))]
    [k (case type
         :vector [:vector {:ilookup (keys-of (:ilookup a))} b]
         :map-of [:map-of (keys-of a) b])]))

(defn- tree [role]
  (m/schema (into [:map {:closed true}]
                  (map #(entry % (writes role (first %))))
                  (cond-> collections
                    (= :admin role) (conj [:grants [:vector {:ilookup (closed [:grant/user :string])} [:ref ::grant]]])))
            options))

(def trees
  "A project's tree as each role sees it. A reader's collections take no
  writes; a member's take writes on history and code; an admin's take all
  of them, undo and restore among the operations, and hold the project's
  grants."
  {:reader (tree :reader)
   :member (tree :member)
   :admin (tree :admin)})

(def ^:private registry-entry
  (entry [:registry [:vector {:ilookup (closed [:project/name :string])} [:ref ::registered]]]
         (writes :server-admin :registry)))

(defn root
  "A caller's schema: `projects`, {project-name role}, the projects it can
  see, each with its role's tree; and, for a server admin, the registry of
  every project."
  [projects server-admin?]
  (m/schema (cond-> [:map {:closed true :version version}
                     [:projects (into [:map {:closed true}]
                                      (for [[p r] (sort-by key projects)] [(keyword p) (trees r)]))]]
              server-admin? (conj registry-entry))
            options))
