(ns robertluo.clodolt.formats
  "Files that are no code as entities (docs/formats.md): a kind with a
  `:format` has the files its globs say, `{:name :pages :format {:markdown
  [\"docs/*.md\"]} …}`, each an entity with its parts, of another kind
  (`:part-of`), in order. A graph holds these; what reads and writes
  directories knows them as assets, so they are made that before it
  (`as-files`) and entities again after it (`as-entities`). `formats`, by
  name, are maps of data and pure functions, given to
  `robertluo.clodolt/connect`."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.prose :as prose])
  (:import (java.nio ByteBuffer)
           (java.nio.charset CharacterCodingException StandardCharsets)))

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

(defn by-name "Formats, a list of them, as they are looked up." [formats] (into {} (map (juxt :format/name identity)) formats))

;; ---------------------------------------------------------------------------
;; Which files

(defn- pattern
  "What paths `glob` stands for: `*` and `?` are of one name, `**/` any
  directories."
  [glob]
  (re-pattern (str/replace glob #"\*\*/|\*|\?|[^*?]+"
                           #(case % "**/" "(?:[^/]+/)*" "*" "[^/]*" "?" "[^/]" (java.util.regex.Pattern/quote %)))))

(defn- in?
  "Whether the file at `path` is one that `globs` say."
  {:examples {[["docs/*.md" "README.md"] "docs/a.md"] true, [["docs/*.md"] "docs/b/a.md"] false, [["**/*.md"] "a.md"] true, [["**/*.md"] "x/y/a.md"] true
              [["docs/**/a?.md"] "docs/x/ab.md"] true, [["docs/*.md"] "docs/axmd"] false, [["a+.md"] "aa.md"] false, [nil "a"] false}}
  [globs path]
  (boolean (some #(re-matches (pattern %) path) globs)))

(defn- of-kind
  "The format of kind `k`, and its globs: [format globs]."
  [formats {:keys [name format]}]
  (let [[f globs] (first format)]
    [(or (get formats f) (refuse :invalid-mutation "The files of " name " are in format " f ", which is not here: connect with it (:formats)")) globs]))

(defn- formatted "The kinds of graph `g` that are files." [g] (filter :format (vals (:kinds g))))

;; ---------------------------------------------------------------------------
;; Entities to files

(defn- said-by
  "`(fn [part])`: a part of kind `n` as its format has it: a text is a string,
  and no id."
  [g n]
  (let [name-of (prose/namer g), {:keys [attributes] :as k} (get-in g [:kinds n])]
    (fn [part] (into {} (for [[a v] (dissoc part (kinds/id-key k))] [a (if (= :text (:type (attributes a))) (prose/spelled name-of v) v)])))))

(defn- parts-of
  "The parts of file entity `e` of kind `k`, in order."
  [g {:format/keys [file]} e]
  (keep (fn [link] (let [[a id] (first link), n (some (fn [[n k]] (when (and (:attributes k) (= a (kinds/id-key k))) n)) (:kinds g))]
                     (get-in g [:entities n id])))
        (get e (:parts file))))

(defn- part-kind "The kind of the parts of the files of format `f`." [{:format/keys [kinds file]}] (first (remove #{(:kind file)} (keys kinds))))

(defn texts
  "The files of graph `g` that are entities, of those whose path is `wanted?`:
  {path text}. Refused when the format of one is not among `formats`."
  ([formats g] (texts formats g any?))
  ([formats g wanted?]
   (into {} (for [k (formatted g)
                  :let [es (when (:attributes k) (filter #(wanted? (get % (kinds/path-key k))) (vals (get-in g [:entities (:name k)]))))]
                  :when (seq es)
                  :let [[{:format/keys [file write] :as f}] (of-kind formats k), said (said-by g (part-kind f))]
                  e es]
              [(get e (:path file)) (write (mapv said (parts-of g f e)))]))))

(defn as-files
  "Graph `g` with the files that are entities in it as assets too, those
  `wanted?`."
  [formats g & [wanted?]]
  (let [ts (texts formats g (or wanted? any?))]
    (cond-> g (seq ts) (update :assets merge (into {} (for [[path ^String t] ts] [path {:path path :content (.getBytes t "UTF-8") :executable? false}]))))))

;; ---------------------------------------------------------------------------
;; Which part is which

(defn- pairs
  "Which of `olds` each of `news` is, both {key value}, where one on each side
  has that value: {new-key old-key}."
  {:examples {[{1 "a" 2 "b" 3 "b" 4 nil} {:x "a" :y "b" :z nil}] {:x 1}}}
  [olds news]
  (let [lone (fn [m] (into {} (for [[v ks] (group-by val m) :when (and (some? v) (nil? (next ks)))] [v (key (first ks))])))
        there (lone olds)]
    (into {} (for [[v k] (lone news) :when (there v)] [k (there v)]))))

(defn- matched
  "Which of parts `olds` the parts `news` are, by their places: {new old}: by
  what `alike`, lists of attributes, says, in turn, then by standing between
  two that are."
  {:examples {[[[:t] [:x]] [{:t "A" :x "1"} {:t "B" :x "2"}] [{:t "B" :x "3"} {:t "A" :x "1"}]] {0 1, 1 0}
              [[[:t] [:x]] [{:t "A" :x "1"}] [{:t "Z" :x "1"}]] {0 0}
              [[[:t] [:x]] [{:t "A"} {:t "B" :x "2"} {:t "C"}] [{:t "A"} {:t "Z" :x "3"} {:t "C"}]] {0 0, 1 1, 2 2}
              [[[:t] [:x]] [{:t "A"} {:t "B" :x "2"} {:t "C"}] [{:t "A"} {:t "Z" :x "3"} {:t "Y" :x "4"} {:t "C"}]] {0 0, 3 2}
              [[[:t]] [{:t "A"} {:t "A"}] [{:t "A"}]] {}}}
  [alike olds news]
  (let [value (fn [ks part] (let [v (map part ks)] (when (every? #(and (some? %) (not= "" %)) v) v)))
        left (fn [parts taken ks] (into {} (for [[i p] (map-indexed vector parts) :when (not (taken i))] [i (value ks p)])))
        by (reduce (fn [m ks] (merge m (pairs (left olds (set (vals m)) ks) (left news (set (keys m)) ks)))) {} alike)
        by (assoc by -1 -1 (count news) (count olds))
        taken (set (vals by))]
    (dissoc (into by (for [i (range (count news))
                           :let [before (by (dec i)), after (by (inc i))]
                           :when (and (not (contains? by i)) before after (= after (+ 2 before)) (not (taken (inc before))))]
                       [i (inc before)]))
            -1 (count news))))

(defn- moved
  "Of files `gone`, {path parts}, those that are now at a path of `new`:
  {new-path gone-path}, where more than half of the parts of both are the
  same, for no other as well."
  {:examples {[{"a" [1 2 3] "b" [7 8]} {"c" [1 2 4] "d" [9]}] {"c" "a"}, [{"a" [1 2]} {"c" [1 2] "d" [1 2]}] {}}}
  [gone new]
  (let [like (for [[p xs] new, [q ys] gone
                   :when (< (max (count xs) (count ys)) (* 2 (count (set/intersection (set xs) (set ys)))))]
               [p q])
        once (fn [f] (into #{} (keep (fn [[k n]] (when (= 1 n) k))) (frequencies (map f like))))
        [new-once gone-once] (map once [first second])]
    (into {} (filter (fn [[p q]] (and (new-once p) (gone-once q)))) like)))

;; ---------------------------------------------------------------------------
;; Files to entities

(defn- text-in
  "The text of asset `a`; nil when it is none that a file of a format has."
  [{:keys [^bytes content executable?]}]
  (when-not executable?
    (try (let [s (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap content)))]
           (when-not (str/includes? s "\u0000") s))
         (catch CharacterCodingException _ nil))))

(defn- with-format-kinds
  "Graph `g`, kind `k` of it having `format`, with the kinds that has."
  [g k {:format/keys [name kinds file] :as format}]
  (when (not= (:name k) (:kind file)) (refuse :invalid-mutation "The files of format " name " are " (:kind file) ", not " (:name k)))
  (reduce (fn [g [n attributes]]
            (let [whole? (= n (:kind file))
                  there (get-in g [:kinds n])]
              (when (and there (not whole?) (not= (:name k) (:part-of there)))
                (refuse :invalid-mutation "Format " name " has a kind " n ", and so has the project"))
              (assoc-in g [:kinds n] (merge (kinds/made n attributes nil) (if whole? (select-keys k [:format]) {:part-of (:name k)})))))
          g (:format/kinds format kinds)))

(defn- file-entities
  "Graph `g` with the files at the globs of its kind `k` as entities, what they
  are being as in `as-entities`."
  [formats old g k]
  (let [[{:format/keys [file alike read] :as f} globs] (of-kind formats k)
        g (with-format-kinds g k f)
        whole (:name k), part (part-kind f)
        [whole-id part-id] (map #(kinds/id-key (get-in g [:kinds %])) [whole part])
        was-globs (first (vals (get-in old [:kinds whole :format])))
        there (into {} (map (juxt (:path file) identity)) (vals (get-in old [:entities whole])))
        was (when (seq there) (texts formats old))
        said (when (seq there) (said-by old part))
        old-parts (update-vals there #(vec (parts-of old f %)))
        now (into {} (for [[path a] (:assets g)
                           :when (and (in? globs path)
                                      ;; it was left alone, and is what it was
                                      (not (and (in? was-globs path) (when-let [o (get-in old [:assets path])] (java.util.Arrays/equals ^bytes (:content o) ^bytes (:content a))))))
                           :let [text (text-in a), same? (and text (= text (get was path))), parts (when (and text (not same?)) (read text))]
                           :when (or same? parts)]
                       [path (if same? :same (vec parts))]))
        edited (into {} (remove (comp #{:same} val)) now)
        from (merge (into {} (for [p (keys edited) :when (there p)] [p p]))
                    (moved (into {} (for [[p ps] old-parts :when (not (now p))] [p (map said ps)])) (into {} (remove (comp there key)) edited)))
        ;; [path place] -> the old part it is
        in-file (into {} (for [[p parts] edited :let [olds (old-parts (from p))], [i j] (matched alike (mapv #(said %) olds) parts)] [[p i] (olds j)]))
        kept (into #{} (map #(get % part-id)) (concat (vals in-file) (mapcat old-parts (keep (fn [[p x]] (when (= :same x) p)) now))))
        elsewhere (pairs (into {} (for [ps (vals old-parts), o ps :when (not (kept (get o part-id)))] [o (let [s (said o)] (when (< 1 (count s)) s))]))
                         (into {} (for [[p parts] edited, [i x] (map-indexed vector parts) :when (not (in-file [p i]))] [[p i] x])))
        part-of (merge elsewhere in-file)
        text (kinds/text-reader old g)
        attributes (get-in g [:kinds part :attributes])
        made (into {} (for [[p parts] edited]
                        [p (vec (for [[i x] (map-indexed vector parts), :let [o (part-of [p i])]]
                                  (kinds/fitting (get-in g [:kinds part])
                                                 (into {part-id (or (get o part-id) (random-uuid))}
                                                       (for [[a v] x] [a (if (= :text (:type (attributes a))) (text (get o a) v) v)])))))]))
        wholes (for [[p x] now, :let [o (there (from p p)), id (or (get o whole-id) (random-uuid))]]
                 (if (= :same x)
                   (get-in g [:entities whole id] o)
                   (cond-> {whole-id id (:path file) p} (seq x) (assoc (:parts file) (mapv #(select-keys % [part-id]) (made p))))))
        ;; one of no file stays
        in-files (into #{} (mapcat (fn [ps] (map #(get % part-id) ps))) (vals old-parts))
        parts (into {} (remove (fn [[id]] (and (in-files id) (not (kept id))))) (get-in g [:entities part]))]
    (-> g
        (update :assets #(apply dissoc % (keys now)))
        (kinds/with-kinds (:kinds g)
          (assoc (:entities g)
                 whole (into {} (map (juxt whole-id identity)) wholes)
                 part (into parts (map (juxt part-id identity)) (mapcat val made)))))))

(defn as-entities
  "Graph `g`, whose files that are no code are assets, with those its kinds are
  the files of as entities. `old` is the graph the files were written from,
  in which they are entities ({} for none): a file that says what it said
  there is what it was, in another each part is the one it is most alike,
  and an asset that was one there, at a path of theirs, stays one. So does
  what the format does not read."
  [formats old g]
  (if-let [ks (seq (formatted g))]
    (kinds/pruned (reduce (partial file-entities formats old) g ks) old)
    g))

;; ---------------------------------------------------------------------------
;; Writing

(defn- undeclared
  "Graph `g` without kind `n`, which is files, and its parts: they are plain
  files again."
  [formats g n]
  (let [gone (into [n] (for [[m k] (:kinds g) :when (= n (:part-of k))] m)), g* (as-files formats g)]
    (kinds/pruned (kinds/with-kinds (kinds/settled g* #(contains? (set gone) (:of %))) (apply dissoc (:kinds g) gone) (apply dissoc (:entities g) gone)) g)))

(defn- declared
  "Graph `g` with kind `n` having the files `format` says."
  [formats g create? n format]
  (when (and create? (get-in g [:kinds n])) (refuse :invalid-mutation "Kind " n " is declared"))
  (when-not (kinds/format? format) (refuse :invalid-mutation "A :kind/format is one format and where its files are, {:markdown [\"docs/*.md\"]}: " (pr-str format)))
  (as-entities formats g (assoc-in (as-files formats g) [:kinds n] (assoc (get-in g [:kinds n] {:name n}) :format format))))

(defn- bare
  "Parts as they are compared: the end of a file may have no newline, and
  nothing is said by \"\"."
  {:examples {[[{:t "a\n"} {:t "" :l 1}]] [{:t "a"} {:l 1}]}}
  [parts]
  (mapv (fn [p] (into {} (for [[a v] p, :let [v (if (string? v) (str/replace v #"\n\z" "") v)] :when (not= "" v)] [a v]))) parts))

(defn- readable
  "Graph `g`, `before` it an edit of a kind that files are or are made of;
  refused when a file it changed would not be read as what it is: a heading
  in a text, say, is a section."
  [formats before g n]
  (let [k (get-in g [:kinds n]), k (if-let [whole (:part-of k)] (get-in g [:kinds whole]) k)
        [{:format/keys [file read write] :as f}] (of-kind formats k), said (said-by g (part-kind f))]
    (doseq [[id e] (get-in g [:entities (:name k)])
            :let [parts (vec (parts-of g f e)), there (get-in before [:entities (:name k) id])]
            :when (not (and (= e there) (= parts (vec (parts-of before f there)))))
            :let [parts (mapv said parts)]]
      (when (not= (bare parts) (some-> (read (write parts)) bare))
        (refuse :invalid-mutation (get e (:path file)) " would not read as its " (name (part-kind f)) " say: a text of one holds what begins another, or what is never closed")))
    g))

(defn editing
  "`edit`, `(fn [collection graph query value id])`, a write on the code of a
  change, where files may be entities."
  [formats edit]
  (fn [k g q v id]
    (let [there (when (= :kinds k) (get-in g [:kinds id]))]
      (cond
        (:part-of there) (refuse :invalid-mutation "Kind " id " is what those of " (:part-of there) " are made of: write that one")
        (and (= :kinds k) (or (:format there) (:kind/format v)))
        (cond (nil? v) (undeclared formats g id)
              (or (:kind/attributes v) (:kind/merge v)) (refuse :invalid-mutation "A kind with a :kind/format has the attributes of that")
              (and there (not (:format there))) (refuse :invalid-mutation "Kind " id " is declared, and is no files")
              :else (declared formats g (nil? q) id (:kind/format v)))
        (and (= :assets k) v (every? #(contains? formats (key (first (:format %)))) (formatted g)))
        (do (when (some #{id} (kinds/file-paths g)) (refuse :invalid-mutation id " is there, as an entity: write that"))
            (as-entities formats g (edit k (as-files formats g) q v id)))
        (some #(get-in g [:kinds k %]) [:format :part-of]) (readable formats g (edit k g q v id) k)
        :else (edit k g q v id)))))
