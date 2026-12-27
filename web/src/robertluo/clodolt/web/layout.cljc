(ns robertluo.clodolt.web.layout
  "Code laid out for the browser (docs/web.md, Showing code): a node, as a
  tree of elements, one per node, holding the text it prints and the line
  breaks between what it holds. The browser shows it in a `pre`, each
  element a span, so a node can be selected and a reference be a link.

  An element is {:path :node :parts}: `path` is where the node is, as
  `get-in` takes it from what was laid out (`[:node/items 2 :node/form]`),
  `parts` strings, {:nl indent} (a new line, indented) and elements.

  A collection that fits in the width stays on one line. One that does not
  breaks the way Clojure is usually written: a list keeps its head (and,
  for a form with a body, what comes before the body) on its first line,
  then indents its body by 2, or lines its arguments up under the first;
  maps, binding vectors and `cond` clauses go a pair a line. Comments end
  their line. The layout is close to zprint's, not the same: a file as
  zprint prints it is `:files/text`."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.code :as code]))

(def default-width 80)

;; ---------------------------------------------------------------------------
;; Forms

(def ^:private body-heads
  "Heads of forms with a body, and how many of their arguments stay on the
  first line."
  (merge (zipmap '[def defn defn- defmacro defmulti defonce defprotocol definterface defstruct
                   fn fn* let letfn loop binding with-open with-redefs with-local-vars doseq dotimes for
                   when when-not when-let when-some when-first if if-not if-let if-some while case
                   cond-> cond->> some-> some->> -> ->> doto locking ns testing deftest
                   extend-protocol extend-type extend future-call]
                 (repeat 1))
         (zipmap '[defmethod defrecord deftype condp as-> catch proxy]
                 (repeat 2))
         (zipmap '[comment do try finally cond reify future delay]
                 (repeat 0))))

(def ^:private pairs-body
  "Heads whose body goes a pair a line."
  '#{cond case condp cond-> cond->>})

(def ^:private binding-heads
  "Heads whose first argument is a binding vector."
  '#{let loop binding with-open with-redefs with-local-vars doseq dotimes for
     when-let when-some when-first if-let if-some})

(defn- head-name
  "The name a list's head prints with, without its namespace, when it is
  a symbol or a reference."
  [{:keys [ix]} node]
  (case (:node/kind node)
    :symbol (symbol (:symbol/name node))
    :ref (some-> (get-in ix [:var-by-id (:ref/var node) :var/name]) symbol)
    nil))

;; ---------------------------------------------------------------------------
;; Measuring

(defn- leaf-text [{:keys [ix ns]} node] (code/token ix ns node))

(defn- flat-width
  "The width of `node` on one line, or nil when it cannot be on one: it
  holds a comment or a line break."
  [ctx node]
  (if-let [t (leaf-text ctx node)]
    (when-not (or (= :comment (:node/kind node)) (str/includes? t "\n")) (count t))
    (let [kids (map #(get-in node %) (code/children node))
          ws (map #(flat-width ctx %) kids)]
      (when (every? some? ws)
        (let [inner (+ (reduce + 0 ws) (max 0 (dec (count ws))))]
          (case (:node/kind node)
            :meta (+ (if (:meta/old-style? node) 2 1) inner)
            :tagged (+ 2 (count (str (:tagged/tag node))) inner)
            (if-let [p (code/prefix-of (:node/kind node))]
              (+ (count p) inner)
              (let [[o c] (code/opening node)] (+ (count o) (count c) inner)))))))))

(defn- fits?
  "Whether `node` fits on one line from `col`, with `right` columns after
  it on that line (the brackets that close around it)."
  ([ctx node col] (fits? ctx node col 0))
  ([ctx node col right]
   (when-let [w (flat-width ctx node)] (<= (+ col w right) (:width ctx)))))

;; ---------------------------------------------------------------------------
;; Laying out

(declare lay)

(defn- comment? [node] (= :comment (:node/kind node)))

(defn- end-col
  "The column after text `t` printed at `col`."
  [col t]
  (if-let [i (str/last-index-of t "\n")] (- (count t) i 1) (+ col (count t))))

(defn- groups
  "Items `xs` ([node path] pairs) grouped for laying out: in pairs (`pairs?`,
  comments alone) or one by one."
  [xs pairs?]
  (if-not pairs?
    (map vector xs)
    (loop [xs xs, out []]
      (cond
        (empty? xs) out
        (comment? (ffirst xs)) (recur (rest xs) (conj out [(first xs)]))
        (and (second xs) (not (comment? (first (second xs)))))
        (recur (drop 2 xs) (conj out [(first xs) (second xs)]))
        :else (recur (rest xs) (conj out [(first xs)]))))))

(defn- lay-items
  "Items `xs` ([node path]) laid out from `col`, the first on the current
  line, each next group on a new line at `indent` (`:fill?`: on the same
  line while it fits), in pairs when `:pairs?`; `:right` columns follow the
  last. Answers [parts col broke?], `broke?` when the last item was a
  comment, so what follows starts a line."
  [ctx xs col indent {:keys [pairs? fill? right] :or {right 0}}]
  (loop [[g & more] (groups xs pairs?), parts [], col col, first? true, must-break? false]
    (if-not g
      [parts col must-break?]
      (let [[[n p] & [[vn vp]]] g
            last? (empty? more)
            r (if (and last? (not vn)) right 0)
            trailing? (and (comment? n) (:comment/trailing? n) (not first?) (not must-break?))
            same-line? (and (not first?) (not must-break?)
                            (or trailing?
                                (and fill? (not (comment? n)) (fits? ctx n (inc col) r))))
            [parts col] (cond
                          first? [parts col]
                          same-line? [(conj parts " ") (inc col)]
                          :else [(conj parts {:nl indent}) indent])
            [e c] (lay ctx n p col {:right r})
            parts (conj parts e)]
        (if vn
          (let [vr (if last? right 0)
                short-key? (some-> (flat-width ctx n) (<= 12))
                inline? (or (fits? ctx vn (inc c) vr) (and short-key? (< (inc c) (quot (:width ctx) 2))))
                [parts vcol] (if inline? [(conj parts " ") (inc c)] [(conj parts {:nl (+ indent 2)}) (+ indent 2)])
                [ve vc] (lay ctx vn vp vcol {:right vr})]
            (recur more (conj parts ve) vc false (comment? vn)))
          (recur more parts c false (comment? n)))))))

(defn- close
  "Closes a collection: on a new line at `indent` after a comment."
  [parts col c broke? indent]
  (if broke?
    [(conj parts {:nl indent} c) (+ indent (count c))]
    [(conj parts c) (+ col (count c))]))

(defn- lay-coll [ctx node path col right]
  (let [[o c] (code/opening node)
        items (:node/items node)
        xs (map-indexed (fn [i n] [n (conj path :node/items i)]) items)
        start (+ col (count o))
        inner-right (+ right (count c))
        kind (:node/kind node)
        width (:width ctx)
        head (when (#{:list :fn} kind) (first items))
        hname (when head (head-name ctx head))]
    (cond
      (empty? items) [[o c] (+ col (count o) (count c))]

      (fits? ctx node col right)
      (let [[parts col* broke?] (lay-items ctx xs start start {:fill? true})]
        (close (into [o] parts) col* c broke? start))

      (and head (not (comment? head)) (or (body-heads hname) (#{:symbol :ref :keyword} (:node/kind head))))
      (let [[hd & args] xs
            body? (some? (body-heads hname))
            [he hc] (lay ctx (first hd) (second hd) start)
            align (inc hc)
            [a1] (first args)
            only? (= 1 (count args))
            inline? (and (not body?) a1 (not (comment? a1))
                         (or (fits? ctx a1 align (if only? inner-right 0))
                             (and (:node/items a1) (seq (:node/items a1)) (< align (quot (* 3 width) 5)))))
            n-head (cond body? (min (body-heads hname) (count args)) inline? 1 :else 0)
            header (take n-head args)
            body (drop n-head args)
            [parts c1 broke?] (reduce (fn [[parts cc broke?] [i [n p]]]
                                        (let [r (if (and (empty? body) (= i (dec n-head))) inner-right 0)]
                                          (if broke?
                                            (let [[e cc] (lay ctx n p (+ col 4) {:right r})]
                                              [(conj parts {:nl (+ col 4)} e) cc (comment? n)])
                                            (let [binding? (and (= i 0) (binding-heads hname) (= :vector (:node/kind n)))
                                                  [e cc] (lay ctx n p (inc cc) {:right r :pairs? binding?})]
                                              [(conj parts " " e) cc (comment? n)]))))
                                      [[o he] hc false]
                                      (map-indexed vector header))
            indent (cond body? (+ col 2) inline? align :else (inc col))]
        (if (empty? body)
          (close parts c1 c broke? (inc col))
          (let [[bparts bc bbroke?] (lay-items ctx body indent indent {:pairs? (pairs-body hname) :right inner-right})]
            (close (-> parts (conj {:nl indent}) (into bparts)) bc c bbroke? (inc col)))))

      :else
      (let [opts (cond
                   (#{:map :namespaced-map :reader-conditional} kind) {:pairs? true}
                   (and (#{:vector :set} kind) (every? #(leaf-text ctx %) items) (not-any? comment? items)) {:fill? true}
                   :else {})
            [parts col* broke?] (lay-items ctx xs start start (assoc opts :right inner-right))]
        (close (into [o] parts) col* c broke? start)))))

(defn lay
  "Node `node` at `path` laid out from column `col`: [element col-after].
  `opts`: `:right`, the columns that follow it on its last line;
  `:pairs?`, a vector of bindings."
  ([ctx node path col] (lay ctx node path col nil))
  ([ctx node path col {:keys [right pairs?] :or {right 0}}]
   (let [kind (:node/kind node)
         element (fn [parts] {:path path :node node :parts parts})]
     (if-let [t (leaf-text ctx node)]
       [(element [t]) (end-col col t)]
       (case kind
         :meta (let [p (if (:meta/old-style? node) "#^" "^")
                     [me mc] (lay ctx (:meta/value node) (conj path :meta/value) (+ col (count p)))
                     [fe fc] (lay ctx (:node/form node) (conj path :node/form) (inc mc) {:right right})]
                 [(element [p me " " fe]) fc])
         :tagged (let [p (str "#" (:tagged/tag node) " ")
                       [fe fc] (lay ctx (:node/form node) (conj path :node/form) (+ col (count p)) {:right right})]
                   [(element [p fe]) fc])
         (if-let [p (code/prefix-of kind)]
           (let [[fe fc] (lay ctx (:node/form node) (conj path :node/form) (+ col (count p)) {:right right})]
             [(element [p fe]) fc])
           (cond
             (nil? (code/opening node))
             ;; a kind this client does not know: readers ignore it
             (let [t (str "#<" (some-> kind name) ">")] [(element [t]) (+ col (count t))])

             (and pairs? (= :vector kind) (not (fits? ctx node col right)))
             (let [xs (map-indexed (fn [i n] [n (conj path :node/items i)]) (:node/items node))
                   [parts c broke?] (lay-items ctx xs (inc col) (inc col) {:pairs? true :right (inc right)})
                   [parts c] (close (into ["["] parts) c "]" broke? (inc col))]
               [(element parts) c])

             :else
             (let [[parts c] (lay-coll ctx node path col right)]
               [(element parts) c]))))))))

(defn layout
  "Node `node` laid out at column 0: its element, its path `path` (the
  root's, `[]` by default). `ix` is the change's index (`web.code`), `ns`
  the namespace entity the node is in, `width` the columns (80)."
  [node {:keys [ix ns width path] :or {width default-width path []}}]
  (first (lay {:ix ix :ns ns :width width} node path 0)))

(defn text
  "The text an element prints, as laid out."
  [element]
  (let [sb #?(:clj (StringBuilder.) :cljs (array))
        add #?(:clj #(.append ^StringBuilder sb ^String %) :cljs #(.push sb %))]
    ((fn walk [e]
       (doseq [p (:parts e)]
         (cond
           (string? p) (add p)
           (:nl p) (add (str "\n" (apply str (repeat (:nl p) " "))))
           :else (walk p))))
     element)
    #?(:clj (str sb) :cljs (.join sb ""))))

(defn paths
  "The paths of every element, in order."
  [element]
  (map :path (tree-seq :parts #(filter map? (remove :nl (:parts %))) element)))
