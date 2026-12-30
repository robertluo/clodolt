(ns robertluo.clodolt.prose
  "Text that names code (docs/data-model.md, Kinds; docs/formats.md): strings and links,

    [\"Crashes in `\" {:var/id id :short 1} \"` on nil\"]

  a link standing between backticks for the name of what it is to, so that a rename
  reaches the text. `:short` says that only so many of the last parts of the namespace's
  name are written, `util/helper`; without it that is `a.b.util/helper`, or `a.b.util`."
  (:require [clojure.string :as str]
            [robertluo.clodolt.paragraphs :as paragraphs]))

;; ---------------------------------------------------------------------------
;; Values

(defn- link? [x]
  (boolean (and (map? x)
                (every? #{:var/id :ns/id :short :name} (keys x))
                (= 1 (count (select-keys x [:var/id :ns/id])))
                (uuid? (or (:var/id x) (:ns/id x)))
                (or (nil? (:short x)) (and (:var/id x) (pos-int? (:short x))))
                (or (nil? (:name x)) (string? (:name x))))))

(defn text?
  "Whether `x` may be text: a string, or strings with links between backticks."
  {:examples '{["a"] true, ["\u0000"] false, [["a"]] true, [[]] true, [1] false, [nil] false, [["a" 1]] false
               [["`" {:var/id #uuid "0000000a-0000-0000-0000-000000000000"} "`"]] true
               [["`" {:var/id #uuid "0000000a-0000-0000-0000-000000000000" :short 1 :name "util/f"} "`"]] true
               [["`" {:ns/id #uuid "0000000a-0000-0000-0000-000000000000" :short 1} "`"]] false
               [["see " {:var/id #uuid "0000000a-0000-0000-0000-000000000000"}]] false}}
  [x]
  (or (and (string? x) (not (str/includes? x "\u0000")))
      (and (sequential? x)
           (every? #(if (string? %) (text? %) (link? %)) x)
           (every? (fn [[a b c]] (or (string? b) (and (string? a) (string? c) (str/ends-with? a "`") (str/starts-with? c "`"))))
                   (partition 3 1 (concat [nil] x [nil]))))))

(defn made
  "Text `x` as it is kept: no two strings in a row, no name of a link."
  {:examples '{["a"] ["a"], [[]] [""], [["a" "" "b"]] ["ab"]
               [["`" {:var/id 1 :short 1 :name "util/f"} "`" " x"]] ["`" {:var/id 1 :short 1} "` x"]}}
  [x]
  (if (string? x)
    [x]
    (or (not-empty (into [] (mapcat (fn [[p :as ps]] (if (string? p) (some-> (not-empty (apply str ps)) list) (map #(dissoc % :name) ps))))
                         (partition-by string? x)))
        [""])))

(defn links "What text `t` links to: {:var/id id} or {:ns/id id} each." [t]
  (into [] (comp (filter map?) (map #(dissoc % :short :name)) (distinct)) t))

;; ---------------------------------------------------------------------------
;; Names

(defn- own-names
  "Of the namespaces that are graph `g`'s own: {name [id]}."
  [g]
  (reduce (fn [m {:keys [id name external?]}] (cond-> m (not external?) (update name (fnil conj []) id))) {} (vals (:namespaces g))))

(defn- endings
  "What each name of `names` may be called for short, itself aside, and those that end so."
  {:examples '{[["a.b.util" "c.util"]] {"b.util" ["a.b.util"], "util" ["a.b.util" "c.util"]}
               [["util" "a.util"]] {"util" ["util" "a.util"]}}}
  [names]
  (let [ends (fn [n] (take-while some? (rest (iterate #(some-> % (str/index-of ".") inc (->> (subs %))) n))))
        all (reduce (fn [m [e n]] (update m e (fnil conj []) n)) {} (for [n names, e (ends n)] [e n]))]
    (into {} (for [[e ns] all] [e (cond->> ns (some #{e} names) (into [e]))]))))

(defn- last-parts
  {:examples {[1 "a.b.util"] "util", [2 "a.b.util"] "b.util", [3 "a.b.util"] "a.b.util", [9 "util"] "util"}}
  [n s]
  (str/join "." (take-last n (str/split s #"\."))))

(defn namer
  "`(fn [link])`: how a text of graph `g` writes the name of what `link` is to: as short as
  the link says, or as it takes to name one namespace only. What is not in `g` has the
  name it had in the first of `befores` that has it."
  [g & befores]
  (let [short (delay (endings (keys (own-names g))))
        among (fn [k id] (some (fn [g] (when-let [x (get-in g [k id])] [g x])) (cons g befores)))]
    (fn [{var-id :var/id ns-id :ns/id n :short}]
      (if ns-id
        (or (:name (second (among :namespaces ns-id))) "?")
        (if-let [[in {:keys [ns name]}] (among :vars var-id)]
          (let [full (str (get-in in [:namespaces ns :name]))]
            (str (or (when n (first (filter #(= [full] (@short %)) (map #(last-parts % full) (range n (inc (count (str/split full #"\."))))))))
                     full)
                 "/" name))
          "?")))))

(defn finder
  "`(fn [name])`: the link that `name` in a text of graph `g` is, nil for none: a var by the
  whole name of its namespace, or by the end of it where no other ends so, or a
  namespace by its whole name, of more than one part. What is a library's is none."
  [g]
  (let [names (delay (own-names g))
        short (delay (endings (keys @names)))
        vars (delay (into {} (map (juxt (juxt :ns :name) :id)) (vals (:vars g))))
        only (fn [xs] (when (= 1 (count xs)) (first xs)))]
    (fn [s]
      (let [at (str/index-of s "/")]
        (if (and at (pos? at) (< (inc at) (count s)))
          (let [n (subs s 0 at)
                var-in (fn [full] (only (keep #(@vars [% (subs s (inc at))]) (@names full))))]
            (if (@names n)
              (some->> (var-in n) (hash-map :var/id))
              (when-let [id (some-> (only (@short n)) var-in)]
                {:var/id id :short (count (str/split n #"\."))})))
          (when (str/includes? s ".") (some->> (only (@names s)) (hash-map :ns/id))))))))

;; ---------------------------------------------------------------------------
;; Between backticks

(defn- blocks
  "Where in string `s` text is that may have code between backticks: [[start end]],
  up to an empty line each, what is fenced aside."
  {:examples {["a\nb\n\nc"] [[0 4] [5 6]]
              ["a\n```x\nb\n```\nc"] [[0 2] [13 14]]
              ["~~~~\n~~~\n```\n~~~~\nc"] [[18 19]]
              ["```\nnever closed"] [], [""] []}}
  [s]
  (let [lines (re-seq #"[^\n]*\n|[^\n]+$" s)
        [out from _ end]
        (reduce (fn [[out from fence at] line]
                  (let [to (+ at (count line))
                        [_ mark more] (re-find #"^ {0,3}(`{3,}|~{3,})([^\n]*)" line)
                        mark (when-not (and mark (str/starts-with? mark "`") (str/includes? more "`")) mark)
                        close (fn [] (cond-> out from (conj [from at])))]
                    (cond fence [out nil (when-not (and mark (str/blank? more) (= (first mark) (first fence)) (<= (count fence) (count mark))) fence) to]
                          mark [(close) nil mark to]
                          (str/blank? line) [(close) nil nil to]
                          :else [out (or from at) nil to])))
                [[] nil nil 0] lines)]
    (cond-> out from (conj [from end]))))

(defn- spans
  "What stands between two single backticks in string `s`: [[start end]]."
  {:examples {["a `b` c `d`"] [[3 4] [9 10]]
              ["``a `b` c`` `d`"] [[13 14]]
              ["\\`a `b`"] [[5 6]]
              ["one ` only\n\n`b`"] [[13 14]]
              ["```\n`a`\n```\n"] []}}
  [s]
  (vec (for [[from to] (blocks s)
             :let [m (re-matcher #"(?s)(?<![`\\])(`+)(?!`)(.+?)(?<!`)\1(?!`)" (subs s from to))]
             [a b] (take-while some? (repeatedly #(when (.find m) (if (= 1 (count (.group m 1))) [(.start m 2) (.end m 2)] []))))
             :when a]
         [(+ from a) (+ from b)])))

(defn named "What stands between backticks in string `s`, in order, not what is fenced."
  {:examples {["`a` b `c/d`\n\n```\n`e`\n```\n"] ["a" "c/d"]}}
  [s]
  (mapv (fn [[from to]] (subs s from to)) (spans s)))

(defn linked
  "Text `t` with the names in it that are links by `find`, `(fn [name])`; the links it has
  stay."
  {:examples '{[{"u/f" {:var/id 1}} "a `u/f` `g`"] ["a `" {:var/id 1} "` `g`"]
               [{"u/f" {:var/id 1}} ["`" {:var/id 2} "`, u/f, `u/f`"]] ["`" {:var/id 2} "`, u/f, `" {:var/id 1} "`"]
               [{} "`u/f`"] ["`u/f`"]
               [{} ["```\n`" {:var/id 2} "`\n```"]] ["```\n`" {:var/id 2} "`\n```"]}}
  [find t]
  (let [t (made t)
        there (vec (remove string? t))
        ;; those it has, as something no text has
        s (first (reduce (fn [[s n] p] (if (string? p) [(str s p) n] [(str s "\u0000" n "\u0000") (inc n)])) ["" 0] t))
        [out at] (reduce (fn [[out at] [from to]]
                           (if-let [l (find (subs s from to))] [(conj out (subs s at from) l) to] [out at]))
                         [[] 0] (spans s))
        apart (fn [p] (if (string? p)
                        (map-indexed (fn [i x] (if (even? i) x (there (parse-long x)))) (str/split p #"\u0000" -1))
                        [p]))]
    (made (mapcat apart (conj out (subs s at))))))

;; ---------------------------------------------------------------------------
;; Merging

(defn merged
  "Text `b` as sides `o` and `t` made it, block by block, nil where both wrote one."
  {:examples '{[["a"] ["b"] ["c"]] nil
               [["`" {:var/id 1} "`\n\nb"] ["`" {:var/id 1} "` a\n\nb"] ["`" {:var/id 1} "`\n\nb `" {:var/id 2} "`"]] ["`" {:var/id 1} "` a\n\nb `" {:var/id 2} "`"]
               [["`" {:var/id 1} "`"] ["`" {:var/id 2} "`"] ["`" {:var/id 3} "`"]] nil}}
  [b o t]
  (let [there (into [] (comp cat (remove string?) (distinct)) [b o t])
        at (zipmap there (range))
        ;; a link, as something no text has
        flat (fn [t] (apply str (map #(if (string? %) % (str "\u0000" (at %) "\u0000")) t)))]
    (when-let [s (apply paragraphs/merged (map flat [b o t]))]
      (made (map-indexed (fn [i x] (if (even? i) x (there (parse-long x)))) (str/split s #"\u0000" -1))))))

;; ---------------------------------------------------------------------------
;; Telling

(defn spelled
  "Text `t` as a string, `name-of` naming what a link is to."
  {:examples '{[{{:var/id 1} "u/f"} ["a `" {:var/id 1} "`"]] "a `u/f`"}}
  [name-of t]
  (apply str (map #(if (string? %) % (name-of %)) t)))

(defn told
  "Text `t` as the API tells it: a string, or, with links, those having their `:name`."
  {:examples '{[{} ["a"]] "a", [{{:var/id 1} "u/f"} ["`" {:var/id 1} "`"]] ["`" {:var/id 1 :name "u/f"} "`"]}}
  [name-of t]
  (if (every? string? t) (apply str t) (mapv #(if (string? %) % (assoc % :name (name-of %))) t)))

(defn pruned
  "Text `t` with the name, by `name-of`, in place of each link to what is not `there?`."
  {:examples '{[#{{:var/id 1}} {{:var/id 2} "u/g"} ["`" {:var/id 1} "` `" {:var/id 2} "`"]] ["`" {:var/id 1} "` `u/g`"]}}
  [there? name-of t]
  (if (every? there? (links t))
    t
    (made (map #(if (or (string? %) (there? (dissoc % :short))) % (name-of %)) t))))
