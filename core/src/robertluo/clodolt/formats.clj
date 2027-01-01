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
            [robertluo.clodolt.prose :as prose]
            [robertluo.clodolt.clojure.view :as view])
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

(defn- files-with
  "The files of graph `g` that are entities, of those `wanted?`, each as `(say
  format kind parts entity)` has it, its parts as its format has them:
  {path text}."
  [formats g wanted? say]
  (into {} (for [k (formatted g)
                 :let [es (when (:attributes k) (filter #(wanted? (get % (kinds/path-key k))) (vals (get-in g [:entities (:name k)]))))]
                 :when (seq es)
                 :let [[{:format/keys [file] :as f}] (of-kind formats k), said (said-by g (part-kind f))]
                 e es]
             [(get e (:path file)) (say f k (mapv (juxt identity said) (parts-of g f e)) e)])))

(defn texts
  "The files of graph `g` that are entities, of those whose path is `wanted?`:
  {path text}. Refused when the format of one is not among `formats`."
  ([formats g] (texts formats g any?))
  ([formats g wanted?]
   (files-with formats g wanted? (fn [{:format/keys [write]} _ parts _] (write (mapv second parts))))))

(defn- asset [path ^String text] {:path path :content (.getBytes text "UTF-8") :executable? false})

(defn- with-assets [g texts]
  (cond-> g (seq texts) (update :assets merge (into {} (for [[path t] texts] [path (asset path t)])))))

(defn as-files
  "Graph `g` with the files that are entities in it as assets too."
  [formats g]
  (with-assets g (texts formats g)))

;; ---------------------------------------------------------------------------
;; Conflicts in a file

(defn- lined "`text`, ended as a line is." [text] (if (or (= "" text) (str/ends-with? text "\n")) text (str text "\n")))

(defn- side-of
  "Part `e` as `side` of conflict `c` has it, nil where it has none."
  [{:keys [attributes detail]} e side]
  (when-let [there (get detail side)]
    (reduce (fn [e a] (if-some [v (get there a)] (assoc e a v) (dissoc e a))) e attributes)))

(defn- marked-text
  "The text of a file, `parts` being [part as-said], where the parts that
  `conflicts`, by id, are about have both sides between markers; before it a
  line for each conflict of the file itself, `e` of kind `k`."
  [g conflicts said {:format/keys [write comment file alike]} k parts e]
  (let [line (fn [& s] (str (first comment) (apply str s) (second comment) "\n"))
        text (fn [part] (if part (lined (write [(said part)])) ""))
        in-words (fn [a v] (if (= a (:parts file))
                             (str "the order " (str/join ", " (for [p (parts-of g {:format/file file} {a v})] (pr-str (get (said p) (ffirst alike) "")))))
                             (pr-str v)))
        block (fn [[part _]]
                (let [{:keys [id labels] :as c} (conflicts (get part (kinds/id-in part)))]
                  (str (line "<<<<<<< " (view/conflict-tag id) ": " (:ours labels)) (text part)
                       (line "||||||| base") (text (side-of c part :base))
                       (line "======= " (:theirs labels)) (text (side-of c part :theirs))
                       (line ">>>>>>> " (view/conflict-tag id)))))
        in? (fn [[part]] (contains? conflicts (get part (kinds/id-in part))))]
    (reduce (fn [out more] (str (lined out) (if (in? (first more)) (str/join (map block more)) (write (mapv second more)))))
            (if-let [{:keys [id labels detail attributes]} (conflicts (get e (kinds/id-key k)))]
              (line (view/conflict-tag id) ": "
                    (str/join "; " (for [a attributes] (str a " written on both sides, this is as on " (:ours labels) "; on " (:theirs labels) ": " (in-words a (get-in detail [:theirs a])))))
                    "; delete this line once resolved")
              "")
            (partition-by in? parts))))

(defn- open-by-entity [g] (into {} (for [c (vals (:conflicts g)) :when (= :entity (:kind c))] [(:entity c) c])))

(defn as-shown
  "Graph `g` as `as-files` has it, those files `wanted?`, with the conflicts in
  them between markers."
  ([formats g] (as-shown formats g any?))
  ([formats g wanted?]
   (let [conflicts (open-by-entity g)]
     (with-assets g (files-with formats g wanted?
                                (fn [f k parts e]
                                  (if (some conflicts (cons (get e (kinds/id-key k)) (map (fn [[p]] (get p (kinds/id-in p))) parts)))
                                    (marked-text g conflicts (said-by g (part-kind f)) f k parts e)
                                    ((:format/write f) (mapv second parts)))))))))

(defn- cut
  "`text` without the markers of the conflict that `tag` names, `ours` in the place of
  what is between them; nil when it has none. `open` is what begins a comment."
  {:examples {["a\n<!-- <<<<<<< c 1: main -->\nx\n<!-- >>>>>>> c 1 -->\nb\n" "<!-- " "c 1" "y"] "a\ny\nb\n"
              ["<!-- <<<<<<< c 1: main -->\nx\n<!-- >>>>>>> c 1 -->\n" "<!-- " "c 1" "y"] "y"
              ["<!-- c 1: said -->\nb" "<!-- " "c 1" nil] "b", ["b\n" "<!-- " "c 1" "y"] nil}}
  [text open tag ours]
  (let [lines (str/split text #"(?<=\n)")
        at (fn [mark] (first (keep-indexed (fn [i l] (when (str/starts-with? l (str open mark)) i)) lines)))
        [one from to] (map at [(str tag ":") (str "<<<<<<< " tag) (str ">>>>>>> " tag)])
        without (fn [i j more] (str (str/join (take i lines)) (when more (if (< (inc j) (count lines)) (lined more) more)) (str/join (drop (inc j) lines))))]
    (cond one (without one one nil)
          (and from to (< from to)) (without from to ours)
          (or from to) (refuse :invalid-mutation "The markers of " tag " are broken: " (if from "no end marker" "no start marker")))))

(defn- text-in
  "The text of asset `a`; nil when it is none that a file of a format has."
  [{:keys [^bytes content executable?]}]
  (when (and content (not executable?))
    (try (let [s (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap content)))]
           (when-not (str/includes? s "\u0000") s))
         (catch CharacterCodingException _ nil))))

(defn unmarked
  "`files` of a view of graph `old`, {path file}, where those that are entities
  have no markers of conflicts: {:files :resolved}. What is between markers is as
  it was: it is not edited until they are gone, which `resolved`, ids, are."
  [formats old files]
  (let [conflicts (open-by-entity old)
        shown (when (seq conflicts)
                (for [k (formatted old)
                      :let [[f globs] (of-kind formats k), said (said-by old (part-kind f))]
                      e (vals (get-in old [:entities (:name k)]))
                      [entity ours] (cons [(get e (kinds/id-key k)) nil]
                                          (for [p (parts-of old f e)] [(get p (kinds/id-in p)) ((:format/write f) [(said p)])]))
                      :let [c (conflicts entity)] :when c]
                  {:id (:id c) :ours ours :open (first (:format/comment f)) :at? #(or (in? globs %) (= % (get e (kinds/path-key k))))}))]
    (reduce (fn [r {:keys [id ours open at?]}]
              (if-let [[path text] (some (fn [[path file]] (when (at? path) (when-let [t (some-> (text-in file) (cut open (view/conflict-tag id) ours))] [path t]))) (:files r))]
                (assoc-in r [:files path :content] (.getBytes ^String text "UTF-8"))
                (update r :resolved conj id)))
            {:files files :resolved #{}} shown)))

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
  [formats id-fn old g k]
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
                                                 (into {part-id (or (get o part-id) (id-fn))}
                                                       (for [[a v] x] [a (if (= :text (:type (attributes a))) (text (get o a) v) v)])))))]))
        wholes (for [[p x] now, :let [o (there (from p p)), id (or (get o whole-id) (id-fn))]]
                 (if (= :same x)
                   (get-in g [:entities whole id] o)
                   (cond-> {whole-id id (:path file) p} (seq x) (assoc (:parts file) (mapv #(select-keys % [part-id]) (made p))))))
        ;; one of no file stays
        in-files (into #{} (mapcat (fn [ps] (map #(get % part-id) ps))) (vals old-parts))
        ;; what is as it was is that, also where `g` is not made from `old`
        same (into {} (for [[p x] now :when (= :same x), o (old-parts p)] [(get o part-id) o]))
        parts (into same (remove (fn [[id]] (and (in-files id) (not (kept id))))) (get-in g [:entities part]))]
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
  what the format does not read. `id-fn` makes the ids of what is new."
  ([formats old g] (as-entities formats old g random-uuid))
  ([formats old g id-fn]
   (if-let [ks (seq (formatted g))]
     (kinds/pruned (reduce (partial file-entities formats id-fn old) g ks) old)
     g)))

(defn report
  "What is to be told of graph `g`, made of the files of a view of `old`: `:parts`,
  the files at another path, and parts that have another title or are in
  another file, [[was is]] in words;
  `:left`, the files at a path of a kind that its format does not read, those
  edited; no key for none."
  [formats old g]
  (let [told (for [k (formatted g)
                   :let [[{:format/keys [file alike] :as f} globs] (of-kind formats k), a (ffirst alike)
                         in-words (fn [g] (let [said (said-by g (part-kind f))]
                                            (into {} (for [[id e] (get-in g [:entities (:name k)]), p (parts-of g f e)]
                                                       [(get p (kinds/id-in p)) [[id (get p a)] (str (get e (:path file)) ": " (get (said p) a "the beginning"))]]))))
                         [was is] (map in-words [old g])
                         files (fn [g] (update-vals (get-in g [:entities (:name k)]) (:path file)))
                         told (fn [was is] (for [[id [what words]] is, :let [[what* words*] (was id)] :when (and words* (not= what what*))] [words* words]))]]
               {:parts (sort (concat (told (update-vals (files old) (juxt identity identity)) (update-vals (files g) (juxt identity identity))) (told was is)))
                :left (sort (for [[path a] (:assets g) :when (and (in? globs path) (not= (some-> (get-in old [:assets path :content]) vec) (vec (:content a))))] path))})
        {:keys [parts left]} (apply merge-with into {:parts [] :left []} told)]
    (cond-> {} (seq parts) (assoc :parts parts) (seq left) (assoc :left left))))

;; ---------------------------------------------------------------------------
;; Merging

(defn- undeclared
  "Graph `g` without kind `n`, which is files, and its parts: they are plain
  files again."
  [formats g n]
  (let [gone (into [n] (for [[m k] (:kinds g) :when (= n (:part-of k))] m)), g* (as-files formats g)]
    (kinds/pruned (kinds/with-kinds (kinds/settled g* #(contains? (set gone) (:of %))) (apply dissoc (:kinds g) gone) (apply dissoc (:entities g) gone)) g)))

(defn- plain
  "Graph `g` with those of its files that are entities whose path is `gone?` plain
  files again, their kinds staying."
  [formats g gone?]
  (let [g* (with-assets g (texts formats g gone?))]
    (reduce (fn [g* k]
              (let [[f] (of-kind formats k), part (part-kind f)
                    es (filter #(gone? (get % (kinds/path-key k))) (vals (get-in g [:entities (:name k)])))
                    drop-all (fn [m xs] (apply dissoc m (map #(get % (kinds/id-in %)) xs)))]
                (kinds/with-kinds g* (:kinds g*) (-> (:entities g*) (update (:name k) drop-all es) (update part drop-all (mapcat #(parts-of g f %) es))))))
            g* (formatted g))))

(defn- by-path [g k] (into {} (for [e (vals (get-in g [:entities (:name k)]))] [(get e (kinds/path-key k)) e])))

(defn- filled
  "Graph `g` with the files at the paths of kind `k` as entities, where they are
  that in one of `others`, with the ids they have there; and where `k` says
  they are and `g` had them elsewhere."
  [formats id-fn g others k]
  (let [n (:name k), mine (get-in g [:kinds n]), [f globs] (of-kind formats k), part (part-kind f)
        there (into {} (map #(by-path % k)) (reverse others))]
    (if (and mine (= (:format mine) (:format k)) (not-any? #(and (in? globs %) (there %)) (keys (:assets g))))
      g
      (let [own (get-in g [:entities n] {}), by-id (kinds/id-key k), here (by-path g k)
            pages (into {} (for [o (reverse others), e (vals (get-in o [:entities n]))
                                 :when (not (or (own (get e by-id)) (here (get e (kinds/path-key k)))))]
                             [(get e (kinds/path-key k)) e]))
            lent (fn [at] (apply merge (map at (reverse (cons g others)))))
            old (-> g
                    (assoc :vars (lent :vars) :namespaces (lent :namespaces))
                    (kinds/with-kinds (assoc (lent :kinds) n (assoc k :format {(ffirst (:format k)) []}))
                      (assoc (lent :entities)
                             n (into own (map (juxt by-id identity)) (vals pages))
                             part (lent #(get-in % [:entities part])))))]
        (as-entities formats old (assoc-in (as-files formats g) [:kinds n] (assoc (or mine {:name n}) :format (:format k))) id-fn)))))

(defn- alike
  "Graphs `[base ours theirs]`, to be merged, with the same files as entities in each.
  A file that is one on one side and plain on another becomes one, by what it is
  there; one that some side cannot have so is plain in all; all are where a
  side took the kind out. Pages that both made at one path are one."
  [formats id-fn gs]
  (reduce
   (fn [[base ours theirs :as gs] n]
     (let [of (fn [g] (get-in g [:kinds n])), [b o t] (map of gs)]
       (cond
         ;; another kind of that name: for the merge to say
         (some #(and % (not (:format %))) [b o t]) gs
         (not (or o t)) gs
         (and b (not (and o t))) (mapv #(if (of %) (undeclared formats % n) %) gs)
         :else
         (let [k (assoc (or o t) :format (apply kinds/merged-format (map :format [b o t])))
               id-at (fn [g] (update-vals (by-path g k) #(get % (kinds/id-key k))))
               [ours-at theirs-at] (map id-at [ours theirs])
               twice (set (for [[path id] theirs-at :let [o (ours-at path)] :when (and o (not= o id) (not (contains? (get-in theirs [:entities n]) o)))] path))
               ;; what is as it should be needs no format, which may not be here
               theirs (cond->> theirs (seq twice) (#(plain formats % twice)))
               paths (into #{} (mapcat #(keys (by-path % k))) [base ours theirs])
               plain-there? (fn [g] (some paths (keys (:assets g))))]
           (if (and (apply = (:format k) (map :format [b o t])) (not-any? plain-there? [base ours theirs]))
             [base ours theirs]
             (let [ours (filled formats id-fn ours [theirs base] k)
                   base (filled formats id-fn base [ours theirs] k)
                   theirs (filled formats id-fn theirs [ours base] k)
                   gs [base ours theirs]
                   pages (into #{} (mapcat #(keys (by-path % k))) gs)
                   mixed (into #{} (mapcat #(filter pages (keys (:assets %)))) gs)]
               (if (seq mixed) (mapv #(plain formats % mixed) gs) gs)))))))
   gs (distinct (for [g gs, k (formatted g)] (:name k)))))

(defn- parts-key
  "The attribute of kind `k`, which is files, that has their parts, in graph `g`."
  [g k]
  (when-let [part (first (filter #(= (:name k) (:part-of %)) (vals (:kinds g))))]
    (first (sort (for [[a {:keys [type ordered?]}] (:attributes k) :when (and ordered? (= [:ref (kinds/id-key part)] type))] a)))))

(defn- other-path
  "`path` with `label` in it, and as often as it takes for it not to be `taken?`."
  {:examples {["docs/a.md" "x/y" #{}] "docs/a-x-y.md", ["LICENSE" "x" #{"LICENSE-x"}] "LICENSE-x-x"}}
  [path label taken?]
  (let [[_ start end] (re-matches #"(.*?)(\.[^./]*)?" path)
        label (str/replace (str label) #"[^A-Za-z0-9]+" "-")]
    (first (remove taken? (rest (map #(str % end) (iterate #(str % "-" label) start)))))))

(defn- whole
  "Graph `g`, a merge of `sides`, ours and theirs, where files are entities, with each
  part in one file, and each file at a path of its own:

  - a part that one side took out and the other wrote is in its file, after what it
    stood after; a file with such a part is there whole;
  - one that both moved is where ours has it;
  - of two at one path theirs has another, and a plain file has."
  [g [ours :as sides] {:keys [theirs]}]
  (reduce
   (fn [g {n :name :as k}]
     (let [pk (parts-key g k), by-id (kinds/id-key k), part (:name (first (filter #(= n (:part-of %)) (vals (:kinds g)))))
           ids (fn [e] (map (comp val first) (get e pk)))
           pages (fn [g] (sort-by key (get-in g [:entities n])))
           there? (fn [g id] (contains? (get-in g [:entities part]) id))
           homes (fn [g] (into {} (for [[id e] (pages g), p (ids e)] [p id])))
           link (fn [id] {(kinds/id-key (get-in g [:kinds part])) id})
           ;; files that lost all but a part
           g (reduce (fn [g [side [id e]]]
                       (let [in (homes g)]
                         (if (and (not (get-in g [:entities n id])) (some #(and (there? g %) (not (in %))) (ids e)))
                           (let [its (remove in (ids e))]
                             (-> g
                                 (assoc-in [:entities n id] (assoc e pk (mapv link its)))
                                 (update-in [:entities part] #(merge (select-keys (get-in side [:entities part]) its) %))))
                           g)))
                     g (for [side sides, e (pages side)] [side e]))
           our-homes (homes ours)
           ;; in two files
           g (reduce (fn [g [p in]]
                       (let [stays (or (some #{(our-homes p)} in) (first in))]
                         (reduce (fn [g id] (update-in g [:entities n id] (fn [e] (let [left (filterv #(not= p (val (first %))) (get e pk))] (if (seq left) (assoc e pk left) (dissoc e pk))))))
                                 g (remove #{stays} in))))
                     g (sort-by key (filter #(next (val %)) (update-vals (group-by first (for [[id e] (pages g), p (ids e)] [p id])) #(mapv second %)))))
           ;; in none
           g (reduce (fn [g [id e p]]
                       (if (and (there? g p) (not ((homes g) p)) (get-in g [:entities n id]))
                         (update-in g [:entities n id pk]
                                    (fn [links]
                                      (let [now (mapv (comp val first) links)
                                            before (last (filter (set now) (take-while #(not= p %) (ids e))))
                                            [a b] (split-at (if before (inc (.indexOf ^java.util.List now before)) 0) now)]
                                        (mapv link (concat a [p] b)))))
                         g))
                     g (let [in (homes g)] (for [side sides, [id e] (pages side), p (ids e) :when (and (there? g p) (not (in p)))] [id e p])))
           at (kinds/path-key k)
           ;; at one path
           g (reduce (fn [g [_ es]]
                       (reduce (fn [g e] (update-in g [:entities n (get e by-id) at] other-path theirs (set (concat (kinds/file-paths g) (keys (:assets g))))))
                               g (rest (sort-by (fn [e] [(if (= (get e at) (get-in ours [:entities n (get e by-id) at])) 0 1) (get e by-id)]) es))))
                     g (sort-by key (group-by at (vals (get-in g [:entities n])))))]
       (reduce (fn [g path] (let [now (other-path path theirs (set (concat (kinds/file-paths g) (keys (:assets g)))))]
                              (-> g (update :assets dissoc path) (assoc-in [:assets now] (assoc (get-in g [:assets path]) :path now)))))
               g (sort (filter #(contains? (:assets g) %) (map at (vals (get-in g [:entities n]))))))))
   g (formatted g)))

(defn merging
  "`merge`, `(fn [base ours theirs opts])`, a merge of graphs, where files may be
  entities."
  [formats merge]
  (fn [base ours theirs {:keys [id-fn labels] :or {id-fn random-uuid} :as opts}]
    (if (not-any? #(seq (formatted %)) [base ours theirs])
      (merge base ours theirs opts)
      (let [[base ours theirs] (alike formats id-fn [base ours theirs])]
        (update (merge base ours theirs opts) :graph #(kinds/pruned (whole % [ours theirs] labels) ours theirs))))))

;; ---------------------------------------------------------------------------
;; Writing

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
            :let [parts (mapv said parts), reads? (fn [parts] (= (bare parts) (some-> (read (write parts)) bare)))]]
      ;; a merge may have left it so
      (when (and (not (reads? parts)) (or (nil? there) (reads? (mapv (said-by before (part-kind f)) (parts-of before f there)))))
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
