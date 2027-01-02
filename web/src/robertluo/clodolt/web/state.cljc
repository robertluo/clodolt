(ns robertluo.clodolt.web.state
  "The web client's state, and the data its pages show, pure. The state is
  a map:

    :route    the page shown (`web.route`)
    :data     what arrived, by key: [:schema], [:log p], [:code p c] …
    :pending  the keys asked for and not answered yet
    :errors   the keys whose request failed, with the error
    :ui       what the pages hold besides: selection, inputs, confirmations
    :toasts   messages shown for a while
    :colours  the texts shown, by their syntax (`web.colours`): {[language text]
              parts}, nil for one that is asked about, or in none
    :program  what the code of a view came to (`web.brought`): {:of what
              `program-wanted` said, :pattern, :draw a function} or :error

  What a page shows follows from its route: `needs` says which data, as
  requests, and `to-fetch`/`to-drop` which to start and stop. A request is
  `[:schema]` (the caller's schema, GET /api/_schema) or `[:sub pattern]`,
  a subscription (/sync, `:view` mode): its data arrives again whenever it
  changes, so pages follow operations from anyone. The client starts and
  stops what these answer and gives back `arrived` or `failed`; it decides
  nothing."
  (:require [robertluo.clodolt.web.brought :as brought]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.colours :as colours]
            [robertluo.clodolt.web.content :as content]
            [robertluo.clodolt.web.files :as files]
            [robertluo.clodolt.web.marked :as marked]
            [robertluo.clodolt.web.operations :as operations]
            [robertluo.clodolt.web.own :as own]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.search :as search]))

(def initial {:route nil :data {} :pending #{} :errors {} :ui {} :toasts [] :next-toast 0 :colours {}})

;; ---------------------------------------------------------------------------
;; The caller's schema

(defn- entries
  "The entries of Malli map form `m`, [key properties schema], properties
  {} when it has none."
  [m]
  (for [[k & more] (drop (if (map? (second m)) 2 1) m)]
    (if (map? (first more)) (into [k] more) [k {} (first more)])))

(defn- entry [m k] (some #(when (= k (first %)) %) (entries m)))

(defn- role-of
  "The role a project's tree in the schema gives: an admin's holds
  `:grants`, a member's `:changes` are created, a reader's only read."
  [tree]
  (cond
    (entry tree :grants) :admin
    (some #(and (vector? %) (= :create (first %))) (tree-seq vector? seq (entry tree :changes))) :member
    :else :reader))

(defn projects-of
  "The projects the caller holds a role in, {name role}, from its schema
  (the Malli form `GET /api/_schema` answers under :schema)."
  [schema]
  (into (sorted-map)
        (for [[p _ tree] (some-> (entry schema :projects) (nth 2) entries)]
          [(name p) (role-of tree)])))

(defn projects
  "{name role} of the caller's projects, nil until its schema is here."
  [{:keys [data]}]
  (some-> (get data [:schema]) projects-of))

(defn role
  "The caller's role in the project of the route, or nil."
  [{:keys [route] :as s}]
  (get (projects s) (:project route)))

(defn runs-tests?
  "Whether the server tells what the tests of the route's project come to: one
  that runs no code does not."
  [{:keys [route data]}]
  (boolean (some-> (get data [:schema]) (entry :projects) (nth 2) (entry (keyword (:project route))) (nth 2) (entry :test-results))))

(defn writer? [s] (contains? #{:member :admin} (role s)))
(defn admin? [s] (= :admin (role s)))
(defn server-admin?
  "Whether the caller is one: the registry is in their schema only."
  [{:keys [data]}]
  (some? (some-> (get data [:schema]) (entry :registry))))

(defn trusted?
  "Whether code of the route's project may run by itself; nil while not known."
  [{:keys [route data]}]
  (let [p (:project route)] (:project/trusted? (get-in data [[:projects [p]] p]))))

;; ---------------------------------------------------------------------------
;; Patterns

(defn- in-project [p sub] {:projects {(keyword p) sub}})

(defn projects-pattern
  "One pull of every project's entity, bound by its name."
  [names]
  {:projects (into {} (for [p names] [(keyword p) {:project {{:project/name p} (symbol (str "?" p))}}]))})

(defn- unit-var [coll i] (symbol (str "?" (subs (name coll) 0 1) i)))

(defn- units-pattern [p c ids]
  (in-project p (into {} (for [coll (keys code/unit-kinds)]
                           [coll (into {} (map-indexed (fn [i id] [{:change/id c (code/unit-attr coll "id") id} (unit-var coll i)]) ids))]))))

(defn- first-of
  "What binds list `v` in a pattern: as many as window `w` shows and one more,
  that says there is more; without a window all of it."
  {:examples '{[{:first 50} ?ops] [(?ops* :take 51) ?_*], [nil ?ops] ?ops}}
  [w v]
  (if-let [n (:first w)] [(list (symbol (str v "*")) :take (inc n)) '?_*] v))

(defn- with-total
  "Pattern `pulled` of a list, and how many that has, `?total`, asked for as `q`
  says; not where all of it is asked for, without a window `w`."
  {:examples '{[{:first 50} {:total/of :operations} {:operations ?ops}] {:operations ?ops :totals {{:total/of :operations} ?total}}
               [nil {:total/of :operations} {:operations ?ops}] {:operations ?ops}}}
  [w q pulled]
  (cond-> pulled (:first w) (assoc :totals {q '?total})))

(defn request
  "The request for data `k`."
  [[kind p c x :as k]]
  (case kind
    :schema [:schema]
    :projects [:sub (projects-pattern (nth k 1))]
    :log [:sub (in-project p (with-total c {:total/of :changes} {:changes (first-of c '?changes)}))]
    :found [:sub (in-project p (with-total x (assoc c :total/of :changes/found) {:changes/found {c (first-of x '?changes)}}))]
    :branches [:sub (in-project p '{:branches ?branches})]
    :remotes [:sub (in-project p '{:remotes ?remotes})]
    :ops [:sub (in-project p (with-total c {:total/of :operations} {:operations (first-of c '?ops)}))]
    :change [:sub (in-project p {:changes {{:branch/name c} '?b {:change/id c} '?c}})]
    :there [:sub (in-project p {:changes (into {} (map-indexed (fn [i id] [{:change/id id} (symbol (str "?c" i))])) c)})]
    :code [:sub (in-project p {:namespaces {{:change/id c} '?ns} :vars {{:change/id c} '?vs} :files {{:change/id c} '?fs}})]
    :units [:sub (units-pattern p c (nth k 4))]
    :definition [:sub (in-project p {:definitions {{:change/id c :definition/id x} '?d}})]
    :refs [:sub (in-project p {:references {{:change/id c :var/id x} '?r}})]
    :text [:sub (in-project p {:files/text {{:change/id c :file/path x} '?t}})]
    :assets [:sub (in-project p {:assets/index {{:change/id c} '?ai}})]
    :kinds [:sub (in-project p {:kinds {{:change/id c} '?ks}})]
    :pages [:sub (in-project p (into {} (for [n x] [n {{:change/id c} (symbol (str "?" (name n)))}])))]
    ;; all there is of the kinds, but for data, which may be big
    :own [:sub (in-project p (if x
                               (into {} (for [[n as] x] [n {{:change/id c :entity/only as} (symbol (str "?" (name n)))}]))
                               {:entities {{:change/id c} '?es}}))]
    :entity [:sub (in-project p {x {(assoc (nth k 4) :change/id c) '?e}})]
    :excerpts [:sub (in-project p {:excerpts {{:change/id c :excerpt/of x} '?x}})]
    :shown [:sub (in-project p (brought/asked x c))]
    :mentions [:sub (in-project p {:mentions {(assoc x :change/id c) '?ms}})]
    :history [:sub (in-project p {:history {(assoc x :change/id c) (first-of (nth k 4) '?h)}})]
    :asset [:sub (in-project p {:assets {{:change/id c :asset/path x} '?a}})]
    :diff [:sub (in-project p {:diffs {{:change/id c :diff/units? false} '?d}})]
    :diff-units [:sub (in-project p (with-total x {:total/of :diffs :change/id c :diff/units? true}
                                             {:diffs {{:change/id c :diff/units? true} {:diff/entries (first-of x '?us)}}}))]
    :conflicts [:sub (in-project p {:conflicts {{:change/id c} '?cs}})]
    :untested [:sub (in-project p {:untested {{:change/id c} '?u}})]
    :tests [:sub (in-project p {:test-results {{:change/id c} '?t}})]))

;; ---------------------------------------------------------------------------
;; Lists, as much of them as is shown

(def ^:private at-once "How many of a list are shown at first, and how many more each time." 50)

(defn- window
  "The part shown of the list with key `k`, `more`, {key times}, saying how
  often more of it was asked for: the key with its window."
  {:examples {[{} [:ops "p"]] [:ops "p" {:first 50}], [{[:ops "p"] 2} [:ops "p"]] [:ops "p" {:first 150}]}}
  [more k]
  (conj k {:first (* at-once (inc (get more k 0)))}))

(defn- same-list?
  "Whether keys `a` and `b` are windows of one list."
  {:examples {[[:ops "p" {:first 50}] [:ops "p" {:first 100}]] true, [[:ops "p" {:first 50}] [:ops "q" {:first 50}]] false
              [[:mentions "p" {:var/id 1}] [:mentions "p" {:var/id 2}]] false, [[:schema] [:schema]] false}}
  [a b]
  (boolean (and (:first (peek a)) (:first (peek b)) (= (pop a) (pop b)))))

(defn list-key "The key of what is asked for of the list with key `k`." [{:keys [ui]} k] (window (:more ui) k))

(defn listed
  "What is shown of the list with key `k`, {:items :more? :next :key :total},
  `:key` that of its window, `:next` the one after those shown, `:total` how many
  it has, where that is known; while a wider one is asked for, what was,
  `:coming?`; nil when none of it is here."
  [{:keys [data ui totals]} k]
  (let [want (window (:more ui) k)
        have (if (contains? data want) want (first (filter #(same-list? want %) (keys data))))]
    (when have
      (let [xs (get data have), n (min (:first (peek have)) (:first (peek want)))]
        (cond-> {:items (vec (take n xs)) :more? (< n (count xs)) :next (nth xs n nil) :key want}
          (get totals have) (assoc :total (get totals have))
          (not= have want) (assoc :coming? true))))))

(defn part
  "As `listed`, of list `xs` that is all here, known as `k`."
  [{:keys [ui]} k xs]
  (let [want (window (:more ui) k), n (:first (peek want))]
    {:items (take n xs) :more? (boolean (seq (drop n xs))) :key want :total (count xs)}))

(defn operations
  "What is shown of the project's operations, as `listed`, each with what it
  moved (`operations/told`)."
  [{:keys [route] :as s}]
  (when-let [{:keys [items next] :as l} (listed s [:ops (:project route)])]
    (assoc l :items (operations/told items next))))

(defn- there-key
  "The key of which of the changes that the operations shown name are there."
  [{:keys [route] :as s}]
  (when-let [ids (seq (operations/named (:items (operations s))))] [:there (:project route) (vec ids)]))

(defn gone?
  "Whether change `c` is known to be there no more: abandoned, or folded into
  another."
  [{:keys [data] :as s} c]
  (let [there (get data (there-key s))] (and (some? there) (not (there c)))))

(defn log-key
  "The key of the changes on the left: all, or those of the line chosen, a change
  and what it sits on."
  {:examples {[{:route {:project "p"}}] [:log "p"]
              [{:route {:project "p"} :ui {:line {:branch/name "b"}}}] [:found "p" {:branch/name "b"}]}}
  [{:keys [route ui]}]
  (if-let [l (:line ui)] [:found (:project route) l] [:log (:project route)]))

(defn changes
  "The project's changes: all, where the page needs all, else those shown."
  [{:keys [route data] :as s}]
  (or (get data [:log (:project route)]) (:items (listed s (log-key s)))))

;; ---------------------------------------------------------------------------
;; What a page needs

(defn change-of
  "The change the route names, once found: its entity."
  [{:keys [route data]}]
  (let [c (get data [:change (:project route) (:rev route)])]
    (when (map? c) c)))

(defn no-change?
  "Whether the change the route names was looked for and is not there."
  [{:keys [route data]}]
  (= ::none (get data [:change (:project route) (:rev route)])))

(defn versions-of-route
  "The commits of the change the route names, when it is there in several
  versions."
  [{:keys [route] :as s}]
  (let [cs (for [{:change/keys [id commit]} (changes s) :when (= id (:rev route))] commit)]
    (when (next cs) (vec cs))))

(defn code-of
  "The index of the code of the route's change, once here."
  [{:keys [route] :as s}]
  (when-let [c (:change/id (change-of s))]
    (get-in s [:data [:code (:project route) c]])))

(defn ns-of-route
  "The namespace entity the route names, once its code is here."
  [{:keys [route] :as s}]
  (get-in (code-of s) [:ns-by-name (:ns route)]))

(defn var-of-route [{:keys [route] :as s}]
  (when-let [ix (code-of s)]
    (when-let [ns (get-in ix [:ns-by-name (:ns route)])]
      (some #(when (= (:name route) (:var/name %)) %) (get-in ix [:vars-by-ns (:ns/id ns)])))))

(defn units-key
  "The key of the units of namespace `ns`'s file in change `c`."
  [s p c ns]
  (when-let [f (get-in (code-of s) [:file-by-path (:ns/file ns)])]
    [:units p c (:file/path f) (:file/order f)]))

(defn own-key
  "The key of what there is of the project's kinds in the route's change, data
  aside; nil while the kinds are not here, or when there are none."
  [{:keys [route data] :as s}]
  (let [p (:project route), c (:change/id (change-of s))]
    (when-let [kinds (seq (get data [:kinds p c]))]
      (let [only (own/but-data kinds)] (cond-> [:own p c] only (conj only))))))

(defn own-of
  "What the project declares, in the route's change, as `own/index` has it: its
  kinds, and their entities once a page asked for them. Nil while the kinds are
  not here."
  [{:keys [route data] :as s}]
  (let [p (:project route), c (:change/id (change-of s)), kinds (get data [:kinds p c])]
    (when kinds (own/index kinds (get data (own-key s))))))

(defn entity-of-route
  "What the entity the route names is known by, {:ticket/id id}, once its kind
  is here."
  [{:keys [route] :as s}]
  (when-let [{:keys [kind-of]} (own-of s)]
    (when-let [a (some (fn [[a n]] (when (= (:kind route) (name n)) a)) kind-of)]
      {a (parse-uuid (:id route))})))

(defn entity-key
  "The key of all there is of the entity the route names, where its kind has
  data."
  [{:keys [route] :as s}]
  (when-let [l (entity-of-route s)]
    (let [n (keyword (:kind route))]
      (when (some (fn [[_ {:keys [type]}]] (= :data type)) (get-in (own-of s) [:kinds n :kind/attributes]))
        [:entity (:project route) (:change/id (change-of s)) n l]))))

(defn view-of-route
  "The view that the page is: the one the route names, or, unless the plain
  page is asked for, the one that stands in for the kind it names."
  [{:keys [route ui] :as s}]
  (when (#{:view :kind} (:page route))
    (let [views (brought/views (own-of s))]
      (if (= :view (:page route))
        (some #(when (= (:id route) (str (:view/id %))) %) views)
        (when-not (:plain? ui) (brought/standing-in views (keyword (:kind route))))))))

(defn- drawing
  "The view the page is, when it may be drawn: it has all it takes, and the
  project is trusted."
  [s]
  (let [{:view/keys [draw pull] :as v} (view-of-route s)]
    (when (and draw pull (trusted? s) (not (get-in s [:ui :plain?]))) v)))

(defn- excerpts-key [{:keys [route] :as s} {:view/keys [draw pull]}]
  [:excerpts (:project route) (:change/id (change-of s)) [(:var/id draw) (:var/id pull)]])

(defn program-wanted
  "What code is to be made a program for the page, {:excerpt :draw :pull :view},
  by the names its two vars have; nil when there is none, or it was."
  [{:keys [data program] :as s}]
  (when-let [{:view/keys [id draw pull] :as v} (drawing s)]
    (let [ix (code-of s), named #(some->> (get-in ix [:var-by-id (:var/id %)]) (code/qualified-name ix))
          of {:excerpt (get data (excerpts-key s v)) :draw (named draw) :pull (named pull) :view id}]
      (when (and (every? some? (vals of)) (not= of (:of program))) of))))

(defn programmed
  "Program `r`, {:draw :pattern} or {:error}, is what `of` came to."
  [s of {:keys [pattern error] :as r}]
  (let [no (when-not error (brought/unreadable pattern))]
    (assoc s :program (assoc (if no {:error {:message no :at (:pull of)}} r) :of of))))

(defn program
  "The program of view `v`; what it was goes on until its new code is here."
  [{:keys [program]} v]
  (when (= (:view/id v) (get-in program [:of :view])) program))

(defn view-keys
  "What data the page's view is made of: its code, then what that asks for."
  [{:keys [route] :as s}]
  (when-let [v (drawing s)]
    (let [{:keys [pattern error]} (program s v)]
      (cond-> [(excerpts-key s v)]
        (and pattern (not error)) (conj [:shown (:project route) (:change/id (change-of s)) pattern])))))

(defn history-of
  "What the history page of state `s` is of, as the API looks it up: a var
  `{:var/id}`, a namespace `{:ns/id}`, another file `{:asset/path}` or an entity
  of a kind of the project's `{:entity/id}`; nil while that is not known yet."
  [{:keys [route] :as s}]
  (case (:of route)
    :var (some->> (var-of-route s) :var/id (hash-map :var/id))
    :ns (some->> (ns-of-route s) :ns/id (hash-map :ns/id))
    :asset {:asset/path (:path route)}
    :entity {:entity/id (parse-uuid (:id route))}
    nil))

(defn pages-key
  "The key of the files that are entities of the project's kinds, nil where none
  are."
  [{:keys [route data] :as s}]
  (let [p (:project route), c (:change/id (change-of s))]
    (when-let [ns (seq (files/kinds (get data [:kinds p c])))]
      [:pages p c (vec ns)])))

(def ^:private pictures-in "`marked/pictures`, once for a text." (memoize marked/pictures))

(defn picture-keys
  "The keys of the pictures in the Markdown file that the route names, those
  there are."
  [{:keys [route data] :as s}]
  (let [p (:project route), c (:change/id (change-of s)), path (:path route)]
    (when (content/markdown? path)
      (when-let [urls (some-> (get data [:asset p c path]) :asset/text pictures-in seq)]
        (let [there (into #{} (map :asset/path) (get data [:assets p c]))]
          (for [{at :path} (keep (partial files/target path) urls) :when (and (there at) (content/picture-type at))] [:asset p c at]))))))

(defn source?
  "Whether a file is shown as its text: asked for, or a line of it is."
  [{:keys [route ui]}]
  (boolean (or (:source? ui) (some->> (:at route) (re-find #"^L\d+$")))))

(def ^:private codes-in "`marked/codes`, once for a text." (memoize marked/codes))

(defn data-files "The files among diff `entries` that are data." [entries]
  (filter #(and (= :files (:diff/collection %)) (files/data? (or (:diff/new %) (:diff/old %)))) entries))

(defn- path-of [{:diff/keys [old new]}] (let [f (or new old)] (or (:asset/path f) (:file/path f))))

(defn file-open?
  "Whether what a change, `at`, did to a file, diff entry `e`, is unfolded: what it
  changed is, until folded."
  [{:keys [ui]} at {:diff/keys [status] :as e}]
  (get-in ui [:open [:file at (path-of e)]] (= :changed status)))

(defn- diffs-shown
  "The diffs on the page, {:at :base :entries} each."
  [{:keys [route data] :as s}]
  (let [p (:project route)]
    (case (:page route)
      :change (let [{:diff/keys [base change entries]} (get data [:diff p (:change/id (change-of s))])]
                [{:at change :base base :entries entries}])
      :history (for [{:history/keys [change entries]} (:items (listed s [:history p (:change/id (change-of s)) (history-of s)]))]
                 {:at change :entries entries})
      nil)))

(defn- open-files
  "Of diff `d`, the files listed and unfolded."
  [s {:keys [at entries]}]
  (for [[k es] {:assets (filter #(= :assets (:diff/collection %)) entries) :data (data-files entries)}
        e (:items (part s [k at] es)) :when (file-open? s at e)]
    e))

(defn- text-keys
  "The keys of the texts of data file `e`, before and after: [old new]."
  [{:keys [route]} {:keys [at base]} {:diff/keys [old new] :as e}]
  (let [key (fn [f c] (when (and f c) [:text (:project route) c (path-of e)]))]
    [(key old base) (key new at)]))

(defn texts-of
  "The texts of file entry `e` of diff `d`, before and after: [old new], nil where
  there is none, or none here yet."
  [{:keys [data] :as s} d {:diff/keys [collection old new] :as e}]
  (if (= :assets collection) (mapv :asset/text [old new]) (mapv #(get data %) (text-keys s d e))))

(defn data-text-keys
  "The keys of the texts that say what the change shown did to files of data."
  [s]
  (when (= :change (:page (:route s)))
    (for [d (diffs-shown s), e (open-files s d) :when (= :files (:diff/collection e)), k (text-keys s d e) :when k] k)))

(defn texts-shown
  "The texts of the page that have a syntax, [language text] each."
  [{:keys [route data] :as s}]
  (let [{:keys [page path project]} route, c (:change/id (change-of s))
        text (case page :file (get data [:text project c path]) :asset (:asset/text (get data [:asset project c path])) nil)]
    (keep (fn [[l t]] (colours/colourable l t))
          (if-not text
            (for [d (diffs-shown s), e (open-files s d), t (texts-of s d e)] [(colours/language (path-of e)) t])
            (if (and (content/markdown? path) (not (source? s))) (codes-in text) [[(colours/language path) text]])))))

(defn to-colour "The texts of the page not asked about yet." [s]
  (seq (remove (partial contains? (:colours s)) (distinct (texts-shown s)))))

(defn coloured
  "The parts of texts arrived, `found` by [language text]; those of other pages go."
  [s found]
  (update s :colours #(merge (select-keys % (texts-shown s)) found)))

(defn side-level
  "What the left pane is of: `:project`, its changes, or `:change`, what the
  change shown holds. The one chosen, on the pages of a change; else that of
  the project beside what is said of the change, and of the change beside what
  is in it. While a change is picked it is where that is done."
  {:examples {[{:route {:page :log}}] :project, [{:route {:page :ops} :ui {:pane :change}}] :project
              [{:route {:page :change}}] :project, [{:route {:page :change} :ui {:pane :change}}] :change
              [{:route {:page :var}}] :change, [{:route {:page :var} :ui {:pane :project}}] :project
              [{:route {:page :var} :ui {:pick {:kind :merge}}}] :project}}
  [{:keys [route ui]}]
  (cond (or (:pick ui) (not (route/change-route? route))) :project
        (:pane ui) (:pane ui)
        (= :change (:page route)) :project
        :else :change))

(defn search-key
  "The key of the changes that what is in the search box asks for, where that
  finds changes."
  [{:keys [route ui] :as s}]
  (when-let [q (and (= :project (side-level s)) (search/asked (:search ui)))]
    [:found (:project route) {:change/matching q} {:first search/at-most}]))

(defn needs
  "The data the page of state `s` shows: a set of keys. The schema first:
  it says which projects there are."
  [{:keys [route data] :as s}]
  (let [ps (projects s)
        p (:project route)
        seen? (contains? ps p)
        c (:change/id (change-of s))
        page (:page route)
        shown (partial window (get-in s [:ui :more]))]
    (cond-> #{[:schema]}
      (and (seq ps) (= :projects page)) (conj [:projects (vec (keys ps))])
      seen? (conj (shown (log-key s)) [:branches p] (search-key s))
      ;; all of them: to go down the line to one, and to find the versions of one
      (and seen? (or (= :squash (get-in s [:ui :pick :kind])) (no-change? s))) (conj [:log p])
      (and seen? (= :log page)) (conj [:projects [p]] [:remotes p])
      (and seen? (= :ops page)) (conj (shown [:ops p]) (there-key s))
      (and seen? (route/change-route? route)) (conj [:change p (:rev route)])
      (and seen? c (route/change-route? route)) (conj [:code p c] [:assets p c] [:kinds p c] (pages-key s))
      ;; what others are called is known with all of them here
      (and seen? c (or (#{:kind :entity :view :change} page) (= [:history :entity] [page (:of route)]))) (conj (own-key s))
      (and seen? c (= :entity page)) (conj (entity-key s))
      (and seen? c (= :entity page) (entity-of-route s)) (conj [:mentions p c (entity-of-route s)])
      (and seen? c (view-of-route s)) (into (cons [:projects [p]] (view-keys s)))
      (and seen? c (= :asset page)) (into (cons [:asset p c (:path route)] (picture-keys s)))
      (and seen? c (= :history page) (history-of s)) (conj (shown [:history p c (history-of s)]))
      (and seen? c (= :change page)) (conj [:diff p c] (shown [:diff-units p c]) [:conflicts p c] [:untested p c])
      (and seen? c) (into (data-text-keys s))
      (and seen? c (= :change page) (runs-tests? s)) (conj [:tests p c])
      (and seen? c (= :file page)) (conj [:text p c (:path route)])
      (and seen? c (= :ns page) (ns-of-route s))
      (conj (units-key s p c (ns-of-route s)))
      (and seen? c (= :var page) (var-of-route s))
      (into (let [v (var-of-route s)]
              (cond-> [[:refs p c (:var/id v)]]
                (seq (get data [:kinds p c])) (conj [:mentions p c {:var/id (:var/id v)}])
                (:var/definition v) (conj [:definition p c (:var/definition v)])))))))

(defn to-fetch
  "The keys `needs` holds that are neither here, asked for, nor failed."
  [{:keys [data pending errors] :as s}]
  (into #{} (remove (fn [k] (or (contains? data k) (pending k) (contains? errors k)))) (disj (needs s) nil)))

(defn to-drop
  "The keys held or asked for that no page needs any more, the schema aside:
  their subscriptions stop. What is here of a list stays until more of it is."
  [{:keys [data pending] :as s}]
  (let [n (needs s), late (remove (partial contains? data) n)]
    (into #{} (remove #(or (n %) (= [:schema] %) (and (contains? data %) (some (partial same-list? %) late))))
          (concat (keys data) pending))))

;; ---------------------------------------------------------------------------
;; Data arriving

(defn fetching [s ks] (update s :pending into ks))

(defn dropped [s ks]
  (-> s
      (update :data #(apply dissoc % ks))
      (update :totals #(apply dissoc % ks))
      (update :errors #(apply dissoc % ks))
      (update :pending #(apply disj % ks))))

(defn- unit-entities
  "The units a [:units …] pull bound, in the file's order."
  [[_ _ _ _ ids] body]
  (vec (for [[i _] (map-indexed vector ids)
             coll (keys code/unit-kinds)
             :let [e (get body (symbol (str (subs (name coll) 0 1) i)))]
             :when e]
         [coll e])))

(defn- readable
  "Diff `entries`, the other files among them as `content/shown` has them."
  [entries]
  (mapv (fn [e] (if (= :assets (:diff/collection e)) (-> e (update :diff/old content/shown) (update :diff/new content/shown)) e)) entries))

(defn- shaped
  "What arrived for `k`, as the views read it."
  [k body]
  (case (first k)
    :schema (:schema body)
    :projects (into (sorted-map) (for [[v p] body] [(name v) p]))
    (:log :found) (or (get body 'changes) [])
    :branches (or (get body 'branches) [])
    :remotes (or (get body 'remotes) [])
    :ops (or (get body 'ops) [])
    :change (or (get body 'b) (get body 'c) ::none)
    :there (into #{} (keep :change/id) (vals body))
    :code (code/index {:namespaces (get body 'ns) :vars (get body 'vs) :files (get body 'fs)})
    :units (unit-entities k body)
    :definition (get body 'd)
    :refs (or (get body 'r) [])
    :text (get body 't)
    :assets (or (get body 'ai) [])
    :kinds (or (get body 'ks) [])
    :own (into [] cat (vals body))
    :entity (get body 'e)
    :pages (into {} (for [[n es] body] [(keyword (name n)) es]))
    :mentions (or (get body 'ms) [])
    :excerpts (get body 'x)
    :shown (brought/data body)
    :history (mapv #(update % :history/entries readable) (get body 'h))
    :asset (content/shown (get body 'a))
    :diff (some-> (get body 'd) (update :diff/entries readable))
    :diff-units (or (get body 'us) [])
    :conflicts (or (get body 'cs) [])
    :tests (get body 't)
    :untested (or (get body 'u) [])
    body))

(defn arrived
  "Data for `k` arrived: `body`, the bindings (or the schema answer). Not
  kept when no page needs it any more."
  [s k body]
  (if (and (not ((needs s) k)) (not (contains? (:data s) k)) (not= [:schema] k))
    (update s :pending disj k)
    (cond-> (-> s
                (update :pending disj k)
                (update :errors dissoc k)
                (assoc-in [:data k] (shaped k body)))
      (get body 'total) (assoc-in [:totals k] (get body 'total)))))

(defn failed
  "Asking for `k` failed with `error`, {:code :reason :status} or
  {:type :message}."
  [s k error]
  (-> s
      (update :pending disj k)
      (assoc-in [:errors k] error)))

(defn retry
  "Forget the failures, so what the page needs is asked for again."
  [s]
  (assoc s :errors {}))

(defn- side-chosen
  "The level chosen of the left pane once `route` is shown, `pane` being that
  before: what is in a change is shown beside the rest of that, and a page of
  the project has none."
  {:examples {[:project {:page :var}] :change, [nil {:page :kind}] :change, [:project {:page :change}] :project
              [:change {:page :change}] :change, [:change {:page :ops}] nil}}
  [pane {:keys [page] :as route}]
  (cond (not (route/change-route? route)) nil
        (= :change page) pane
        :else :change))

(defn navigate
  "Shows `route`; of the changes on the left as many as before."
  [s route]
  (assoc s :route route
         :ui (-> (select-keys (:ui s) (cond-> [:search :pane :open :pick :testing :more] (= (:project route) (:project (:route s))) (conj :line)))
                 (update :pane side-chosen route)
                 (update :more #(into {} (filter (fn [[k _]] (#{:log :found} (first k)))) %)))))

;; ---------------------------------------------------------------------------
;; Messages

(defn toast
  "Shows `message` for a while; `kind` :error or :info."
  [s kind message]
  (let [id (:next-toast s)]
    (-> s
        (update :toasts conj {:id id :kind kind :message message})
        (update :next-toast inc))))

(defn untoast [s id]
  (update s :toasts (fn [ts] (vec (remove #(= id (:id %)) ts)))))

(defn error-message
  "What an error says, whatever its shape."
  [{:keys [reason message code type status]}]
  (str (or reason message (some-> (or code type) name) "Failed")
       (when (and status (pos? status) (not reason) (not message)) (str " (" status ")"))))
