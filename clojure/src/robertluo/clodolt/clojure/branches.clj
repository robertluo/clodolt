(ns robertluo.clodolt.clojure.branches
  "Which platforms something in a reader conditional holds on (docs/platforms.md):
  `:on`, the branch it is in, and `:unless`, those before that a platform might take
  instead. What has neither holds everywhere. Pure."
  (:require [clojure.string :as str]))

(def ^:private apart
  "Branches of which no platform takes more than one."
  [#{:clj :cljs :cljr} #{:bb :cljs :cljr}])

(defn- before
  "Of branches `ks`, tried before `k`, those a platform that has `k` might take."
  [ks k]
  (vec (remove (fn [b] (some #(and (% b) (% k)) apart)) ks)))

(defn- mark [x ks k] (let [unless (before ks k)] (cond-> (assoc x :on k) (seq unless) (assoc :unless unless))))

(def ^:private features {:clj #{:clj} :cljs #{:cljs} :bb #{:bb :clj} :cljr #{:cljr}})

(defn holds?
  "Whether what is `on` and `unless` holds on `platform`."
  {:examples {[{} :clj] true, [{:on :clj} :bb] true, [{:on :clj :unless [:bb]} :bb] false, [{:on :cljs} :clj] false
              [{:on :default :unless [:clj]} :clj] false, [{:on :default :unless [:clj]} :cljs] true}}
  [{:keys [on unless]} platform]
  (let [has? #(or (= :default %) (contains? (features platform #{platform}) %))]
    (or (nil? on) (and (has? on) (not-any? has? unless)))))

(defn meet?
  "Whether what is `a` and what is `b` hold on one platform together."
  {:examples {[{} {:on :cljs}] true, [{:on :clj} {:on :cljs}] false, [{:on :bb} {:on :clj}] true, [{:on :bb} {:on :clj :unless [:bb]}] false}}
  [a b]
  (boolean (some #(and (holds? a %) (holds? b %)) (keys features))))

;; ---------------------------------------------------------------------------
;; Where code stands

(defn platforms
  "Those that code in a file of `dialect` is read on, of the two that are
  analysed."
  {:examples {[:clj] [:clj], [:cljs] [:cljs], [:cljc] [:clj :cljs], [nil] [:clj :cljs]}}
  [dialect]
  ({:clj [:clj] :cljs [:cljs]} dialect [:clj :cljs]))

(defn readers
  "The platforms that read a file of `dialect`, those that a project may be for."
  {:examples {[:clj] [:clj :bb], [:cljs] [:cljs], [:cljc] [:clj :cljs :bb]}}
  [dialect]
  ({:clj [:clj :bb] :cljs [:cljs]} dialect [:clj :cljs :bb]))

(defn within
  "Those of `platforms` that take branch `k` where branches `ks` come before
  it; the branch itself when that is one of a platform not among them. One
  that nothing reads, `:clj` in `:cljs`, stands where the conditional does."
  {:examples {[[:clj :cljs] [] :cljs] [:cljs], [[:clj :cljs] [:clj] :default] [:cljs], [[:clj :cljs] [:bb] :default] [:clj :cljs]
              [[:clj :cljs] [] :bb] [:bb], [[:clj] [:bb] :clj] [:clj], [[:clj :cljs] [:clj :cljs] :default] [:default]
              [[:cljs] [] :clj] [:cljs], [[:cljs] [] :bb] [:cljs], [[:clj] [] :cljs] [:clj], [[:clj] [:clj] :default] [:clj], [[:clj] [] :bb] [:bb]}}
  [platforms ks k]
  (let [takes? (partial holds? {:on k :unless ks})]
    (cond (some takes? platforms) (filterv takes? platforms)
          ;; babashka takes `:clj` too
          (or (= [:cljs] platforms) (and (= [:clj] platforms) (not (takes? :bb)))) platforms
          :else [k])))

(declare key-of)

(defn standing
  "On which of `platforms` each of `kids`, what is in the list of a
  conditional, is read. `(kind kid)` is a branch's key, or :aside for what is
  no code."
  ([platforms kids] (standing platforms kids #(if (#{:comment :uneval} (:tag %)) :aside (key-of %))))
  ([platforms kids kind]
   (first (reduce (fn [[out k ks] kid]
                    (let [found (kind kid)]
                      (cond (= :aside found) [(conj out platforms) k ks]
                            k [(conj out (within platforms ks k)) nil (conj ks k)]
                            :else [(conj out platforms) (or found :none) ks])))
                  [[] nil []] kids))))

;; ---------------------------------------------------------------------------
;; Read

(defn- key-of [{:keys [tag value]}]
  (when (and (= :keyword tag) (re-matches #":[^:].*" (str value))) (keyword (subs value 1))))

(defn conditional
  "What reader conditional `node` is made of: {:splicing? :branches [[key
  node]]}; nil when it is none, or has a comment, a branch twice or one that
  is never taken."
  [{:keys [tag children]}]
  (let [[{:keys [value]} {in :tag parts :children} & more] children
        pairs (partition-all 2 parts), ks (map (comp key-of first) pairs)]
    (when (and (= :reader-macro tag) (#{"?" "?@"} value) (= :list in) (empty? more)
               (even? (count parts)) (seq ks) (every? some? ks) (apply distinct? ks)
               (not-any? #{:default} (butlast ks))
               (not-any? #(#{:comment :uneval} (:tag %)) (tree-seq :children :children (second children))))
      {:splicing? (= "?@" value) :branches (mapv vector ks (map second pairs))})))

(defn entries
  "The nodes in conditional `node`, each with what it holds on: [[node {:on
  :unless}]]; nil when it is not one that is understood (`conditional`)."
  [node]
  (let [{:keys [splicing? branches]} (conditional node), ks (map first branches)]
    (when (and branches (or (not splicing?) (every? #(#{:vector :list} (:tag (second %))) branches)))
      (vec (for [[i [k x]] (map-indexed vector branches), n (if splicing? (:children x) [x])]
             [n (mark {} (take i ks) k)])))))

(defn read-by
  "What `platform` reads of `node`, nodes: of each conditional the branch it
  takes, which may be none, or several that are spliced."
  [platform {:keys [tag children] :as node}]
  (if (and (= :reader-macro tag) (#{"?" "?@"} (:value (first children))))
    (let [pairs (partition 2 (remove #(#{:comment :uneval} (:tag %)) (:children (second children))))
          ks (map (comp key-of first) pairs)
          x (first (keep-indexed (fn [i [_ x]] (when (holds? {:on (nth ks i) :unless (take i ks)} platform) x)) pairs))]
      (mapcat (partial read-by platform) (cond (nil? x) [] (= "?@" (:value (first children))) (:children x) :else [x])))
    [(cond-> node children (assoc :children (into [] (mapcat (partial read-by platform)) children)))]))

;; ---------------------------------------------------------------------------
;; Laid bare: what the analyzer reads of a branch it does not know the key of

(defn- taken
  "The branches of `node`, [[key node]], that some platform takes, however it is
  written; nil when it is no conditional."
  [{:keys [tag children]}]
  (when (and (= :reader-macro tag) (#{"?" "?@"} (:value (first children))))
    (let [pairs (filter #(key-of (first %)) (partition 2 (remove #(#{:comment :uneval} (:tag %)) (:children (second children)))))
          ks (map (comp key-of first) pairs)]
      (for [[i [_ x]] (map-indexed vector pairs) :let [k (nth ks i)] :when (holds? {:on k :unless (take i ks)} k)] [k x]))))

(defn unread
  "The keys in `nodes` of branches for platforms that are not analysed."
  [nodes]
  (into (sorted-set) (comp (mapcat #(tree-seq :children :children %)) (mapcat taken) (map first) (remove #{:clj :cljs :default})) nodes))

(defn- around
  "What of `node` is not code where `k` is taken: [[from to]], positions."
  [k node]
  (let [start (comp (juxt :row :col) meta), end (comp (juxt :end-row :end-col) meta)]
    (if-let [[_ x] (first (filter (comp #{k} first) (taken node)))]
      (let [kept (if (= "?@" (:value (first (:children node)))) (remove #(#{:comment :uneval} (:tag %)) (:children x)) [x])]
        (concat (map vector (cons (start node) (map end kept)) (concat (map start kept) [(end node)]))
                (mapcat (partial around k) kept)))
      (mapcat (partial around k) (:children node)))))

(defn bared
  "`text`, of `nodes`, with each branch `k` in place of its conditional, all
  of it where it was: the rest is blank."
  [text nodes k]
  (let [lines (str/split text #"\r\n|\r|\n|\f" -1)
        starts (vec (reductions + 0 (map (comp inc count) lines)))
        at (fn [[row col]] (+ (starts (dec row)) (dec col)))
        text (str/join "\n" lines)
        [out from] (reduce (fn [[out from] [a b]] [(conj out (subs text from a) (str/replace (subs text a b) #"[^\n]" " ")) b])
                           [[] 0] (sort (map (partial mapv at) (mapcat (partial around k) nodes))))]
    (str (str/join out) (subs text from))))

;; ---------------------------------------------------------------------------
;; Written

(defn- branch-key [k] (cond-> {:tag :keyword :value (str k) :name (name k)} (namespace k) (assoc :ns (namespace k))))

(defn node
  "The conditional of `branches`, [[key nodes]]: spliced, unless each has one."
  [branches]
  (let [one? (every? #(= 1 (count (second %))) branches)]
    {:tag :reader-macro
     :children [(let [mark (if one? "?" "?@")] {:tag :symbol :value mark :name mark})
                {:tag :list :children (vec (mapcat (fn [[k nodes]] [(branch-key k) (if one? (first nodes) {:tag :vector :children (vec nodes)})]) branches))}]}))

(defn- joined
  "`branches` with node `n` of `at` in them; nil when it would hold elsewhere
  there."
  [branches {:keys [on] :as at} n]
  (let [ks (mapv first branches), i (dec (count ks)), at (select-keys at [:on :unless])]
    (cond (= on (peek ks)) (when (= at (mark {} (pop ks) on)) (update-in branches [i 1] conj n))
          (some #{on} ks) nil
          (= at (mark {} ks on)) (conj branches [on [n]]))))

(defn together
  "`items`, [[node {:on :unless}]], as nodes in the same order: neighbours
  that hold somewhere only in one conditional, where they fit."
  [items]
  (let [close (fn [{:keys [out open]}] (cond-> out open (conj (node open))))
        opened (fn [{:keys [on unless]} n] (conj (mapv #(vector % []) unless) [on [n]]))]
    (close (reduce (fn [{:keys [out open] :as acc} [n {:keys [on] :as at}]]
                     (if-let [more (and on open (joined open at n))]
                       {:out out :open more}
                       {:out (cond-> (close acc) (not on) (conj n)) :open (when on (opened at n))}))
                   {:out [] :open nil}
                   items))))

;; ---------------------------------------------------------------------------
;; Taken apart

(defn split-clause
  "Conditional `clause` of an ns form, by what `(kind clause)` says of those
  in it: a map for one that is wanted. {:entries [[node {:on :unless}]]
  :rest}: the entries of those, that map in each, and the conditional that is
  left, or nil. Nil when it has none, or they cannot be taken apart."
  [clause kind]
  (let [ks (map first (:branches (conditional clause)))
        found (entries clause)
        [yes no] ((juxt filter remove) (comp kind first) found)]
    (when (and (seq yes) (every? (comp #{:list} :tag first) found)
               ;; without a branch, those after it might be taken where they were not
               (or (empty? no) (every? #(= [] (before (remove #{%} ks) %)) ks)))
      {:entries (vec (for [[c at] yes, n (rest (:children c))] [n (merge at (kind c))]))
       :rest (first (together no))})))

(defn inside
  "Node `n` with conditionals in it, as one for each of their branches, and
  one for those that take none: [[node {:on :unless}]]. Nil when it has none,
  or they are not all of the same branches."
  [n]
  (let [conditionals (fn cs [n] (if (= :reader-macro (:tag n)) [(conditional n)] (mapcat cs (:children n))))
        found (conditionals n), ks (map first (:branches (first found)))
        chosen (fn chosen [k n]
                 (cond-> n
                   (:children n) (assoc :children (vec (mapcat (fn [c] (if (= :reader-macro (:tag c))
                                                                         (keep (fn [[x {:keys [on]}]] (when (= k on) x)) (entries c))
                                                                         [(chosen k c)]))
                                                               (:children n))))))]
    (when (and (seq found) (not= :reader-macro (:tag n)) (every? some? found) (every? #(= ks (map first (:branches %))) found))
      (vec (for [[i k] (map-indexed vector (cond-> ks (not= :default (last ks)) (concat [:default])))]
             [(chosen k n) (mark {} (take i ks) k)])))))
