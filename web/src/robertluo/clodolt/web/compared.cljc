(ns robertluo.clodolt.web.compared
  "Two printed values, one expected and one that came, laid out with what differs
  marked and what is the same left out where there is much of it. They are taken
  as text with a structure and never read as values: a browser has no 1.0 that
  is not 1, no characters, no ratios. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.diff :as diff]))

;; ---------------------------------------------------------------------------
;; Text with a structure: a node is a string, or {:kind :open :items :close},
;; :kind being :map, whose items are [key value], :set or :seq

(def ^:private token
  (re-pattern (str "#?\"[^\"\\\\]*(?:\\\\[\\s\\S][^\"\\\\]*)*\""
                   "|\\\\(?:[A-Za-z0-9]+|[\\s\\S])"
                   "|#?[\\[({]|[\\])}]"
                   "|[^\\s,()\\[\\]{}\"\\\\]+"
                   "|\"|\\\\")))

(def ^:private closing {"[" "]", "(" ")", "{" "}", "#{" "}", "#(" ")"})

(defn- before-form? "Whether token `t` is said of the form after it." [t]
  (boolean (or (re-find #"^['`~@^]+$|^#'$|^#\^$" t) (re-find #"^#[^\s\"#<_]*[^\s\"#(\[{]$" t))))

(defn- spelled "Key `k` of a map printed as `#:prefix{…}`, as it is." [prefix k]
  (if (and (string? k) (re-find #"^:[^:]" k))
    (cond (str/starts-with? k ":_/") (str ":" (subs k 3)) (re-find #"^:[^/]+/" k) k :else (str ":" prefix "/" (subs k 1)))
    k))

(declare form)

(defn- forms
  "[nodes more]: the forms up to `end`, more being what comes after it; nil when it
  is not there."
  [end tokens]
  (loop [out [], [t :as tokens] tokens]
    (cond (nil? t) nil
          (= end t) [out (next tokens)]
          :else (when-let [[x more] (form tokens)] (recur (conj out x) more)))))

(defn- form
  "[node more]: the form that `tokens` begin with; nil when there is none."
  [[t & more]]
  (cond
    (or (nil? t) (contains? #{"]" ")" "}" "\"" "\\"} t)) nil
    (closing t) (when-let [[items more] (forms (closing t) more)]
                  (let [node {:kind (case t "{" :map "#{" :set :seq) :open t :close (closing t) :items items}]
                    (cond (not= "{" t) [node more]
                          (even? (count items)) [(assoc node :items (mapv vec (partition 2 items))) more])))
    (before-form? t) (when-let [[x more] (form more)]
                       (let [prefix (second (re-find #"^#::?([^:]+)$" t)), gap (if (re-find #"^#[^:'^]" t) " " "")
                             ;; a record's name, or #object, stands right before what it holds
                             gap* (if (str/includes? t "/") gap "")]
                         [(cond (string? x) (str t gap x)
                                (and prefix (= :map (:kind x))) (update x :items (partial mapv (fn [[k v]] [(spelled prefix k) v])))
                                :else (update x :open #(str t gap* %)))
                          more]))
    :else [t more]))

(defn node
  "The one form that `text` is, as a node; nil for anything else."
  {:examples {["1.0"] "1.0", ["\\a"] "\\a", ["\"a \\\" b\""] "\"a \\\" b\"", ["#inst \"2026\""] "#inst \"2026\""
              ["[1, (2)]"] {:kind :seq :open "[" :close "]" :items ["1" {:kind :seq :open "(" :close ")" :items ["2"]}]}
              ["{:a 1}"] {:kind :map :open "{" :close "}" :items [[":a" "1"]]}
              ["#:p{:a 1 :_/b 2 :c/d 3}"] {:kind :map :open "{" :close "}" :items [[":p/a" "1"] [":b" "2"] [":c/d" "3"]]}
              ["#{a}"] {:kind :set :open "#{" :close "}" :items ["a"]}
              ["#m.P{:a 1}"] {:kind :map :open "#m.P{" :close "}" :items [[":a" "1"]]}
              ["1 2"] nil, ["[1"] nil, ["{:a}"] nil, ["]"] nil, ["\"a"] nil, [""] nil, [nil] nil}}
  [text]
  (when-let [[x more] (form (re-seq token (or text "")))] (when-not more x)))

(defn- meant
  "What node `x` is equal by: the order of a map or set, and a list or a vector,
  make no difference."
  [x]
  (if (string? x)
    x
    (let [{:keys [kind open items]} x, prefix (str/replace open #"#?[\[({]$" "")]
      [kind prefix (case kind
                     :map (into {} (map (fn [[k v]] [(meant k) (meant v)])) items)
                     :set (into #{} (map meant) items)
                     (mapv meant items))])))

(defn flat "Node `x` on one line." [x]
  (if (string? x)
    x
    (str (:open x) (str/join (if (= :map (:kind x)) ", " " ") (map (fn [i] (if (vector? i) (str/join " " (map flat i)) (flat i))) (:items x))) (:close x))))

;; ---------------------------------------------------------------------------
;; What differs: items as {:key? :form :state}, the state :same, :other, all of it
;; differing, or :within, differing in part; :alone? an entry whose key the other
;; does not have

(defn- left-out?
  "Whether `x` says that something was left out where it was printed, so that
  nobody knows whether it differs."
  [x]
  (str/starts-with? (flat x) "#clodolt/more"))

(defn- same [x] {:form x :state :same})
(defn- other [x] {:form x :state (if (left-out? x) :same :other)})

(declare against)

(defn- both-of-seq [as bs]
  (let [told (fn [ops] (loop [ops ops, i 0, j 0, outs [[] []]]
                         (if-let [[op] (first ops)]
                           (if (= :same op)
                             (recur (next ops) (inc i) (inc j) (-> outs (update 0 conj (same (as i))) (update 1 conj (same (bs j)))))
                             (let [run (take-while #(not= :same (first %)) ops)
                                   n (count (filter #(= :del (first %)) run)), m (- (count run) n), k (min n m)
                                   pairs (map against (subvec as i (+ i k)) (subvec bs j (+ j k)))]
                               (recur (drop (count run) ops) (+ i n) (+ j m)
                                      [(-> (outs 0) (into (map first) pairs) (into (map other) (subvec as (+ i k) (+ i n))))
                                       (-> (outs 1) (into (map second) pairs) (into (map other) (subvec bs (+ j k) (+ j m))))])))
                           outs)))]
    (told (or (diff/aligned (mapv meant as) (mapv meant bs) 200000)
              (concat (repeat (count as) [:del]) (repeat (count bs) [:add]))))))

(defn- both-of-map [as bs]
  (let [by-key (fn [items] (into {} (map (fn [[k v]] [(meant k) v])) items))
        [in-a in-b] (map by-key [as bs])
        more? #(or (contains? in-a ":clodolt/more") (contains? in-b ":clodolt/more") (left-out? %))
        entry (fn [side there] (fn [[k v]] (let [m (meant k)]
                                                  (assoc (cond (= ":clodolt/more" k) (same v)
                                                               (contains? there m) (nth (if (= 0 side) (against v (there m)) (against (there m) v)) side)
                                                               ;; it may be among those left out
                                                               (more? k) (same v)
                                                               :else {:form v :state :other :alone? true})
                                                         :key k))))
        ;; the second in the order of the first, those only in it at the end
        place (into {} (map-indexed (fn [i [k]] [(meant k) i])) as)]
    [(mapv (entry 0 in-b) as)
     (mapv (entry 1 in-a) (sort-by (fn [[k]] (place (meant k) (count as))) bs))]))

(defn- against
  "Nodes `a` and `b` as items: [a b]."
  [a b]
  (let [[ma mb] (map meant [a b])]
    (cond
      (= ma mb) [(same a) (same b)]
      (or (string? a) (string? b) (not= (take 2 ma) (take 2 mb))) (if (or (left-out? a) (left-out? b)) [(same a) (same b)] [(other a) (other b)])
      :else (let [[as bs] (case (:kind a)
                            :map (both-of-map (:items a) (:items b))
                            :set (let [[sa sb] (map #(set (map meant (:items %))) [a b])
                                       told (fn [items there] (mapv #(if (there (meant %)) (same %) (other %)) items))]
                                   [(told (:items a) sb) (told (:items b) sa)])
                            (both-of-seq (:items a) (:items b)))]
              [{:form (assoc a :items as) :state :within} {:form (assoc b :items bs) :state :within}]))))

;; ---------------------------------------------------------------------------
;; Laid out: a sequence of strings and [:mark …], [:span.same …] around them

(def ^:private width 88)

(defn- wide [{:keys [key form state]}]
  (+ (if key (inc (count (flat key))) 0)
     (if (= :within state)
       (+ (count (:open form)) (count (:close form)) (transduce (map #(+ 2 (wide %))) + 0 (:items form)))
       (count (flat form)))))

(defn- broken
  "Node `x` over lines, starting at column `at`: a string."
  [x at]
  (if (or (string? x) (<= (+ at (count (flat x))) width))
    (flat x)
    (let [in (+ at (count (:open x))), gap (str "\n" (str/join (repeat in " ")))]
      (str (:open x)
           (str/join gap (map (fn [i] (if (vector? i)
                                        (let [k (flat (first i))] (str k " " (broken (second i) (+ in (count k) 1))))
                                        (broken i in)))
                              (:items x)))
           (:close x)))))

(defn- laid
  "Item `i` from column `at` on; `mark` is around what differs."
  [mark at {:keys [key form state alone?] :as i}]
  (let [k (some-> key flat (str " ")), in (+ at (count k))
        ;; not the space a line starts with
        marked (fn [s] (map #(if (str/starts-with? % "\n") % (conj mark %)) (re-seq #"\n *|[^\n]+" s)))]
    (case state
      :same [(str k (broken form in))]
      :other (if (and k (not alone?)) (cons k (marked (broken form in))) (marked (str k (broken form in))))
      (let [{:keys [open close items kind]} form
            whole? (<= (+ at (wide i)) width)
            in (+ in (count open))
            gap (if whole? (if (= :map kind) ", " " ") (str "\n" (str/join (repeat in " "))))
            told (fn [[{:keys [state]} :as run]]
                   (if (and (not whole?) (= :same state) (or (< 2 (count run)) (< width (+ in (transduce (map wide) + 0 run)))))
                     [[[:span.same "… " (str (count run)) " the same"]]]
                     (map #(laid mark in %) run)))]
        (-> [(str k open)]
            (into (comp (interpose [gap]) cat) (mapcat told (partition-by #(= :same (:state %)) items)))
            (conj close))))))

(defn shown
  "Texts `expected` and `actual`, two values printed, as they are to be shown:
  each a sequence of strings and hiccup, with `[:mark.gone …]` around what is
  only in the first and `[:mark.came …]` around what is only in the second. Nil
  where nothing is to be told apart within them: they are no collections of one
  kind."
  {:examples {["{:a 1, :b [1 2.0]}" "{:b (1 2) :a 1}"]
              [["{" ":a 1" ", " ":b [" "1" " " [:mark.gone "2.0"] "]" "}"] ["{" ":a 1" ", " ":b (" "1" " " [:mark.came "2"] ")" "}"]]
              ["{:a 1}" "{:a 1 :c 2}"] [["{" ":a 1" "}"] ["{" ":a 1" ", " [:mark.came ":c 2"] "}"]]
              ["[1 2 3]" "[0 1 2 3]"] [["[" "1" " " "2" " " "3" "]"] ["[" [:mark.came "0"] " " "1" " " "2" " " "3" "]"]]
              ["#{1 2}" "#{2 3}"] [["#{" [:mark.gone "1"] " " "2" "}"] ["#{" "2" " " [:mark.came "3"] "}"]]
              ["[1 #clodolt/more {:of 9}]" "[1 2]"] [["[" "1" " " "#clodolt/more {:of 9}" "]"] ["[" "1" " " "2" "]"]]
              ["6" "7"] nil, ["{:a 1}" "nil"] nil, ["[1]" "#{1}"] nil, ["[1" "[2]"] nil, ["[1]" "[1]"] nil}}
  [expected actual]
  (let [[a b] (map node [expected actual])]
    (when (and a b)
      (let [[a b] (against a b)]
        (when (= :within (:state a) (:state b)) [(laid [:mark.gone] 0 a) (laid [:mark.came] 0 b)])))))

(defn shortened? "Whether what `shown` answers leaves out what is the same." [xs]
  (boolean (some #(and (vector? %) (= :span.same (first %))) xs)))

(defn whole "`text`, a printed value, all of it over as many lines as it takes." [text]
  (if-let [x (node text)] (broken x 0) text))

(defn sides
  "What `expected`, a check of a test, and what it came to, `actual`, say as two
  values: {:checked text :values [text text] :known? bool}. Where one side of
  the check is the value itself, it is the first of the two and `:checked` is
  the other side; or else `:checked` is all of it. Nil where it is no check by =
  of two."
  {:examples {["(= 6 (f [1]))" "(not (= 6 7))"] {:checked "(f [1])" :values ["6" "7"] :known? true}
              ["(= (f) {:a 1.0})" "(not (= nil {:a 1.0}))"] {:checked "(f)" :values ["{:a 1.0}" "nil"] :known? true}
              ["(= (f) (g))" "(not (= 1 2))"] {:checked "(= (f) (g))" :values ["1" "2"] :known? false}
              ["(= 1 (f))" "(not (= 1 #object[x]))"] {:checked "(f)" :values ["1" "#object[x]"] :known? true}
              ["(= 1 (f) 2)" "(not (= 1 1 2))"] nil
              ["(pos? (f))" "(not (pos? 0))"] nil
              ["2" "3"] nil, ["(= 1" ""] nil, [nil nil] nil}}
  [expected actual]
  (let [two (fn [x] (let [[f & more] (when (= "(" (:open x)) (:items x))] (when (and (= "=" f) (= 2 (count more))) more)))
        [a b :as asked] (two (node expected))
        [no x] (let [x (node actual)] (when (= "(" (:open x)) (:items x)))
        [a* b* :as seen] (when (= "not" no) (two x))]
    (when (and asked seen)
      (cond (= (meant a) (meant a*)) {:checked (flat b) :values [(flat a*) (flat b*)] :known? true}
            (= (meant b) (meant b*)) {:checked (flat a) :values [(flat b*) (flat a*)] :known? true}
            :else {:checked (flat (node expected)) :values [(flat a*) (flat b*)] :known? false}))))
