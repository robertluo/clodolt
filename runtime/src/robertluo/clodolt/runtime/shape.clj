(ns robertluo.clodolt.runtime.shape
  "What is asked of the collections a server offers (`robertluo.clodolt.runtime`),
  and what they answer: pure.")

(defn- closed [& entries] (into [:map {:closed true}] entries))
(defn- opt [k schema] [k {:optional true} schema])

(def ^:private platform [:enum :clj :bb :cljs])

(def evaluation
  "What `:evals` answers."
  (closed [:eval/change :string]
           [:eval/commit :string]
           [:eval/platform platform]
           (opt :eval/value :string)
           (opt :eval/too-big (closed (opt :eval/value :string) (opt :eval/out :string)))
           (opt :eval/unmatched (closed [:eval/message :string] [:eval/path :string] [:eval/found :string]))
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
           (opt :eval/restarted :string)))

(def tests-run
  "What `:test-runs` answers."
  (closed [:test/change :string]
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
          (opt :test/error :string)))

(def evaluation-asked
  (closed [:change/id :string]
          (opt :eval/ns [:string {:min 1}])
          (opt :eval/code [:string {:min 1}])
          (opt :eval/pattern [:string {:min 1}])
          (opt :eval/platform platform)
          (opt :eval/fresh? :boolean)
          (opt :eval/most-chars [:int {:min 1 :max 1000000}])
          (opt :eval/timeout-ms [:int {:min 1 :max 600000}])))

(def tests-asked
  (closed [:change/id :string]
          (opt :test/namespaces [:vector [:string {:min 1}]])
          (opt :test/run? :boolean)
          (opt :test/wait-ms [:int {:min 0 :max 600000}])))

(defn options
  "The options of `robertluo.clodolt.runtime/eval` that query `q` of `:evals` gives."
  [{:eval/keys [ns code pattern most-chars fresh? timeout-ms platform]}]
  (cond-> {:ns ns :code code :fresh fresh?} pattern (assoc :pattern pattern) most-chars (assoc :most-chars most-chars)
    timeout-ms (assoc :timeout-ms timeout-ms) platform (assoc :platform platform)))

(defn- unknown-platform
  "What is wrong with `platform`, when it is none of `platforms`."
  [platform platforms]
  (when-not (contains? platforms platform) (str "No platform " (pr-str platform) ": there are " (apply str (interpose ", " (sort platforms))))))

(defn results-checked
  "The options `opts` of `test-results`; or what is wrong with them is thrown."
  [{:keys [platform] :as opts}]
  (when-let [wrong (when platform (unknown-platform platform #{:clj :bb :cljs}))] (throw (ex-info wrong {:type :invalid-mutation})))
  opts)

(defn checked
  "The options `opts` of `eval`, `:platform` said, one of `platforms`; or what is
  wrong with them is thrown."
  [{:keys [ns code pattern platform] :or {platform :clj} :as opts} platforms]
  (let [wrong (cond (and code (not ns)) "Code is evaluated in a namespace: give :ns"
                    (and pattern (not code)) "A pattern takes of what code answers: give :code"
                    :else (unknown-platform platform platforms))]
    (when wrong (throw (ex-info wrong {:type :invalid-mutation})))
    (assoc opts :platform platform)))

(defn- named [m] (update-keys m #(if (= :id %) :eval/unit (keyword "eval" (name %)))))

(defn evaluated
  "Answer `r` of `eval` on `change` as `:evals` answers it."
  [{:change/keys [id commit]} r]
  (cond-> (assoc (named r) :eval/change id :eval/commit commit)
    (:too-big r) (assoc :eval/too-big (named (:too-big r)))
    (:unmatched r) (assoc :eval/unmatched (named (:unmatched r)))
    (:failed r) (assoc :eval/failed (mapv #(select-keys (named %) [:eval/name :eval/unit :eval/line :eval/message :eval/type])
                                          (:failed r)))
    (:thrown r) (assoc :eval/thrown (named (update (:thrown r) :at (partial mapv named))))))

;; ---------------------------------------------------------------------------
;; Results of tests

(def ^:private thrown
  [:map {:closed true} [:result/message :string] [:result/type :string] (opt :result/data :string)
   (opt :result/at [:vector (closed [:result/name :string] [:result/unit :uuid] [:result/line :int])])])

(def ^:private about-test [[:result/in [:map-of :keyword :any]] [:result/name :string] [:result/file :string] (opt :result/platform platform)])

(def ^:private counts (closed [:passed :int] [:failed :int] [:kept :int] [:unknown :int] [:left :int]))

(def results
  "What `:test-results` answers."
  (closed [:result/change :string]
          [:result/commit :string]
          (opt :result/passed? :boolean)
          [:result/counts counts]
          (opt :result/by-platform [:map-of platform counts])
          [:result/failed-tests
           [:vector (into (apply closed about-test)
                          [(opt :result/examples? :boolean)
                           [:result/kept? :boolean]
                           (opt :result/assertions :int)
                           (opt :result/failures
                                [:vector (closed (opt :result/message :string) (opt :result/arguments :string) (opt :result/expected :string)
                                                 (opt :result/actual :string) (opt :result/thrown thrown) (opt :result/path :string)
                                                 (opt :result/found :string) (opt :result/line :int))])
                           (opt :result/failed (closed [:result/name :string] (opt :result/unit :uuid) (opt :result/line :int)
                                                       [:result/message :string] (opt :result/type :string)))
                           (opt :result/ended thrown)
                           (opt :result/late :int)
                           (opt :result/absent :boolean)
                           (opt :result/seed :int)
                           (opt :result/out :string)])]]
          (opt :result/threw [:vector (closed [:result/name :string] [:result/arguments :string] [:result/type :string] [:result/message :string])])
          (opt :result/nowhere [:vector (apply closed about-test)])
          (opt :result/ignored [:vector :keyword])
          (opt :result/unpinned [:vector :string])))

(def results-asked
  (closed [:change/id :string]
          (opt :result/only [:vector [:string {:min 1}]])
          (opt :result/platform platform)
          (opt :result/run? :boolean)
          (opt :result/fresh? :boolean)
          (opt :result/limit-ms [:int {:min 1 :max 600000}])))

(defn results-options
  "The options of `robertluo.clodolt.runtime/test-results` that query `q` gives: to
  look runs nothing."
  [{:result/keys [only platform run? fresh? limit-ms]}]
  (cond-> {:run? (boolean run?) :fresh (boolean (and run? fresh?))} only (assoc :only only) platform (assoc :platform platform) limit-ms (assoc :limit-ms limit-ms)))

(defn- as-result
  "`x` with the plain keys of its maps in the namespace of what is answered."
  [x]
  (cond (map? x) (into {} (for [[k v] x] [(cond (= :id k) :result/unit (simple-keyword? k) (keyword "result" (name k)) :else k) (as-result v)]))
        (sequential? x) (mapv as-result x)
        :else x))

(defn- told-test
  "Test `t`, that failed, as it is told: of what does not load, what and where."
  [t]
  (as-result (cond-> (dissoc t :passed? :impure :threw)
               (:failed t) (update :failed select-keys [:name :id :line :message :type]))))

(defn- counted [{:keys [tests unknown left]}]
  {:passed (count (filter :passed? tests)) :failed (count (remove :passed? tests)) :kept (count (filter :kept? tests))
   :unknown (count unknown) :left (count left)})

(defn- by-platform
  "What answer `r` counts on each platform, nil where there is one at most."
  [r]
  (let [of (update-vals (select-keys r [:tests :unknown :left]) (partial group-by :platform))
        all (distinct (filter some? (mapcat keys (vals of))))]
    (when (next all) (into {} (map (fn [p] [p (counted (update-vals of #(get % p)))])) all))))

(defn resulted
  "Answer `r` of `test-results` on `change` as `:test-results` answers it: those
  that passed are counted, on each platform too where there are several. Whether all did is not said while some are not known."
  [{:change/keys [id commit]} {:keys [tests unknown nowhere ignored unpinned] :as r}]
  (let [{passed true failed false} (group-by (comp boolean :passed?) tests)
        threw (for [t passed, call (:threw t)] (as-result (assoc call :name (:name t))))]
    (cond-> {:result/change id :result/commit commit
             :result/counts (counted r)
             :result/failed-tests (mapv told-test failed)}
      (or (seq failed) (empty? unknown)) (assoc :result/passed? (empty? failed))
      (seq threw) (assoc :result/threw (vec threw))
      (seq nowhere) (assoc :result/nowhere (mapv as-result nowhere))
      (by-platform r) (assoc :result/by-platform (by-platform r))
      (seq ignored) (assoc :result/ignored ignored)
      (seq unpinned) (assoc :result/unpinned unpinned))))
