(ns robertluo.clodolt.layout
  "What the files of a project say, and how its code is laid out in them. Pure:
  files are values, {path {:text} or {:content :executable?}} (a `disk` here),
  and what only a machine can tell of code comes from a function, `known`:

    (fn [sources expand?]) {:externals :expansion}, as `robertluo.clodolt.graph/build` takes them

  `robertluo.clodolt.project` reads and writes them, and has such functions."
  (:require [clojure.string :as str]
            [rewrite-clj.node :as rn]
            [rewrite-clj.parser :as rp]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.merge :as merge]
            [robertluo.clodolt.platforms :as platforms]
            [robertluo.clodolt.sync :as sync]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.view :as view])
  (:import (java.security MessageDigest)
           (java.util HexFormat)))

;; ---------------------------------------------------------------------------
;; Which files are a project's

(def ^:private source-pattern #".*\.(clj|cljc|cljs|edn)$")

(defn graph-file?
  "Whether the file at `path` goes into the graph: every Clojure file, where
  ever it is, so a Clojure file's one record is its code."
  [path]
  (boolean (re-matches source-pattern path)))

(defn outside?
  "Whether `path` is not one a project may hold: it leads out of a view's
  directory, or into what a tool keeps there and may run."
  [path]
  (let [parts (str/split path #"[/\\\\]" -1)]
    (or (some #{"" "." ".."} parts)
        (re-find #"^[A-Za-z]:|\p{Cntrl}" path)
        (some #{".git" ".jj" ".clodolt"} (map str/lower-case parts)))))

(def ^:private never-project
  "What tools leave in a project, never part of it, whatever is ignored: a
  view's own records, and the Clojure CLI's cache."
  [".clodolt/" ".cpcache/"])

(defn projects
  "Those of `paths` that are a project's, sorted."
  [paths]
  (->> paths (remove (fn [p] (some #(str/starts-with? p %) never-project))) distinct sort vec))

(defn shown?
  "A predicate on paths of files and directories: whether one is looked at where
  nothing tells what is the project's. Not when its name is hidden, unless it is
  one of `keep-hidden` or on the way there."
  [keep-hidden]
  (let [kept (into (set keep-hidden)
                   (for [p keep-hidden, :let [parts (str/split p #"/")], i (range 1 (count parts))]
                     (str/join "/" (take i parts))))]
    (fn [path] (or (contains? kept path) (not (str/starts-with? (peek (str/split path #"/")) "."))))))

(defn classpath-command
  "What tells the classpath of a project whose deps.edn says `deps`: with the
  aliases that add paths or dependencies, not those replacing the project's own."
  [deps]
  (let [aliases (sort (for [[k a] (:aliases deps)
                            :when (and (map? a) (or (:extra-paths a) (:extra-deps a))
                                       (not (or (:replace-paths a) (:replace-deps a)))
                                       (every? string? (:extra-paths a)))]
                        k))]
    (cond-> ["clojure" "-Spath"] (seq aliases) (conj (str "-A" (str/join aliases))))))

;; ---------------------------------------------------------------------------
;; Files as values

(defn file-hash
  "What file `{:text}` or `{:content :executable?}` holds, as a hash."
  [{:keys [^String text ^bytes content executable?]}]
  (.formatHex (HexFormat/of)
              (.digest (doto (MessageDigest/getInstance "SHA-256") (.update (byte (if executable? 1 0))))
                       (if text (.getBytes text "UTF-8") content))))

(defn sources-and-assets
  "`disk` as {:sources [{:path :text}] :assets {path {:path :content :executable?}}}."
  [files]
  {:sources (vec (for [[path {:keys [text]}] (sort-by key files) :when text] {:path path :text text}))
   :assets (into (sorted-map) (for [[path {:keys [content] :as f}] files :when content] [path (assoc f :path path)]))})

;; ---------------------------------------------------------------------------
;; What is kept beside the code

(def ^:private beside
  "What a graph has of a project that is no code of its, each a file of its own:
  its key, the file, its text, whether two texts say the same, and what a text
  says, given the graph the view was of and the one its code makes."
  [{:key :decisions :path decisions/path :text #(decisions/text % view/conflict-tag)
    :same? decisions/same-text? :read decisions/read-back}
   {:key :platforms :path platforms/path :text platforms/text
    :same? platforms/same-text? :read (fn [text _ _] (platforms/read-back text))}])

(defn texts-beside
  "The files of what graph `g` has beside its code: {path text}."
  [g]
  (into {} (for [{:keys [path text]} beside :let [t (text g)] :when t] [path t])))

(defn- apart
  "`sources` ({:path :text}) without those files, and their {path text}."
  [sources]
  (let [ours? (comp (set (map :path beside)) :path)]
    [(vec (remove ours? sources)) (into {} (map (juxt :path :text)) (filter ours? sources))]))

(defn- with-beside
  "Graph `g` with what `texts`, {path text}, of a view of graph `old` say."
  [g old texts]
  (reduce (fn [g {:keys [key path read]}]
            (let [x (read (texts path) old g)] (if (seq x) (assoc g key x) (dissoc g key))))
          g beside))

;; ---------------------------------------------------------------------------
;; Code to files

(defn files-of
  "The files graph `g` says there are, of those whose path is `wanted?`: {path
  {:text} or {:content :executable?}}, code laid out with zprint `options`."
  [g wanted? options]
  (into {}
        (concat
         (for [[id {:keys [path]}] (:files g) :when (wanted? path)] [path {:text (view/render g id options)}])
         (for [[path text] (texts-beside g) :when (wanted? path)] [path {:text text}])
         (for [[path a] (:assets g) :when (wanted? path)] [path (select-keys a [:content :executable?])]))))

(defn paths-of
  "The paths of the files and assets of graph `g`."
  [g]
  (-> (into (set (keys (:assets g))) (map :path (vals (:files g))))
      (into (for [{:keys [key path]} beside :when (seq (key g))] path))))

(defn- keep-layout
  "Text `theirs` with each top-level form that text `ours` holds too, the
  same code, written as `ours` writes it: what the forms that did not change
  look like in the directory. Nil when `ours` does not read."
  [ours theirs]
  (try
    (let [nodes #(rn/children (rp/parse-string-all %))
          code? #(not (#{:whitespace :newline :comma :comment} (rn/tag %)))
          pool (reduce (fn [m node]
                         (let [t (rn/string node)]
                           (update m (syntax/parse t) (fnil conj []) t)))
                       {} (filter code? (nodes ours)))]
      (->> (nodes theirs)
           (reduce (fn [[out pool] node]
                     (let [t (rn/string node)
                           k (when (code? node) (syntax/parse t))
                           [hit & more] (get pool k)]
                       (if hit
                         [(conj out hit) (assoc pool k more)]
                         [(conj out t) pool])))
                   [[] pool])
           first
           (apply str)))
    (catch Exception _ nil)))

(defn view-writes
  "What is to be written for a directory holding `disk`, {path {:text} or
  {:content :executable?}}, to say what graph `g` says: {path file}, as
  `disk` has them, nil for one to be removed (`previous`, the graph the
  directory showed, had it and `g` has not). A file whose code says it
  already is left as written; one that does not is written as `g` prints it
  with zprint `options`. With `keep-layout?`, for a directory CloDolt did not
  write, its top-level forms that the file held already keep their text."
  [disk previous g {:keys [keep-layout? options] :or {options view/default-options}}]
  (let [files (for [[id {:keys [path]}] (:files g)
                    :let [here (:text (disk path))
                          text (view/render g id options)
                          says (when here (syntax/parse text))]
                    :when (or (nil? here) (not= (syntax/parse here) says))]
                (let [merged (when (and here keep-layout?) (keep-layout here text))]
                  [path {:text (if (and merged (= says (syntax/parse merged))) merged text)}]))
        assets (for [[path {:keys [content executable?]}] (:assets g)
                     :let [here (disk path)]
                     :when (not (and (:content here)
                                     (java.util.Arrays/equals ^bytes (:content here) ^bytes content)
                                     (= (boolean executable?) (boolean (:executable? here)))))]
                 [path {:content content :executable? (boolean executable?)}])
        said (texts-beside g)
        kept (for [{:keys [path same?]} beside
                   :let [text (said path), here (:text (disk path))]
                   :when (and text (not (and here (same? here text))))]
               [path {:text text}])
        now (paths-of g)]
    (-> (into {} (for [path (paths-of previous) :when (and (not (now path)) (disk path))] [path nil]))
        (into files)
        (into kept)
        (into assets))))

;; ---------------------------------------------------------------------------
;; Files to code

(defn- expanded?
  "Whether graph `g` was built with macro expansion."
  [g]
  (some (fn [u] (or (:macros u)
                    (some :resolved-by (mapcat #(tree-seq :children :children %) (:items u)))))
        (vals (:units g))))

(defn- strip-conflicts
  "The text of a view file with the conflicts of `conflicts` still marked in
  it left out (a unit conflict's whole region, a rename's or clash's marker
  line), and the ids of those conflicts."
  [text conflicts]
  (let [trailing (if (str/ends-with? text "\n") "\n" "")
        starts? (fn [line prefix] (str/starts-with? (str/triml line) prefix))]
    (update
     (reduce
      (fn [{:keys [lines open] :as acc} c]
        (let [tag (view/conflict-tag (:id c))]
          (case (:kind c)
            :unit (if-let [i (first (keep-indexed #(when (starts? %2 (str ";; <<<<<<< " tag)) %1) lines))]
                    (let [j (first (keep-indexed #(when (and (> %1 i) (starts? %2 (str ";; >>>>>>> " tag))) %1) lines))]
                      (when-not j
                        (throw (ex-info (str "The markers of " tag " are broken: no end marker") {})))
                      {:lines (vec (concat (subvec lines 0 i) (subvec lines (inc j)))) :open (conj open (:id c))})
                    acc)
            (:rename :name-clash) (let [kept (vec (remove #(starts? % (str ";; " tag ":")) lines))]
                                    (if (= (count kept) (count lines)) acc {:lines kept :open (conj open (:id c))}))
            acc)))
      {:lines (vec (str/split-lines text)) :open #{}}
      (vals conflicts))
     :lines #(str (str/join "\n" %) trailing))))

(defn- marked
  "What was read of a view of graph `old`, with what conflicts are still marked:
  {:sources :assets :open}."
  [{:keys [sources assets]} old]
  (let [decided (get (second (apart sources)) decisions/path)
        stripped (mapv #(strip-conflicts (:text %) (:conflicts old)) sources)
        open-assets (for [c (vals (:conflicts old)) :when (= :asset (:kind c))
                          :let [a (get assets (:path c))]
                          :when (and a (str/includes? (String. ^bytes (:content a) "UTF-8")
                                                      (str "<<<<<<< " (view/conflict-tag (:id c)))))]
                      (:id c))]
    {:sources (mapv (fn [src {:keys [lines]}] (assoc src :text lines)) sources stripped)
     :assets assets
     :open (-> (set open-assets)
               (into (mapcat :open stripped))
               (into (for [c (vals (:conflicts old))
                           :when (and decided (= :decision (:kind c)) (str/includes? decided (str (view/conflict-tag (:id c)) ":")))]
                       (:id c))))}))

(defn expansion-errors
  "What went wrong in `expansion`, in words."
  [expansion]
  (vec (for [[path {:keys [errors]}] expansion, e errors] (str path ": " e))))

(defn read-in
  "What `disk` says, as a project of its own: {:graph :sources :assets :expansion}."
  [known disk {:keys [expand?]}]
  (let [{:keys [sources assets]} (sources-and-assets disk)
        [code texts] (apart sources)
        {:keys [expansion] :as k} (known code expand?)
        g (assoc (graph/build code k) :assets assets)]
    {:graph (with-beside g {} texts) :sources sources :assets assets :expansion expansion}))

(defn rebuilt
  "Reconciles graph `old` with `disk`, the files of a view of it, edited:
  `sync/reconcile`'s answer, with :expansion-errors."
  [known disk old {:keys [expand? re-resolve again?]}]
  (let [{:keys [sources assets open]} (marked (sources-and-assets disk) old)
        [sources texts] (apart sources)
        {:keys [expansion] :as k} (known sources (boolean (or expand? (expanded? old))))
        new (assoc (graph/build sources k) :assets assets)
        r (sync/reconcile old new {:open open :re-resolve (or re-resolve #{}) :again? again?})]
    (assoc (update r :graph with-beside old texts)
           :expansion-errors (expansion-errors expansion))))

(defn reread
  "Graph `g` with what its files say as they are read now: the same code, ids and
  all, with what was not understood when it was written. `known-of` as `merged`
  has it."
  [known-of g]
  (let [disk (files-of g any? view/default-options)
        ;; what is not read from code stays as it is
        stays (cons :assets (map :key beside))]
    (merge (apply dissoc (:graph (rebuilt (known-of disk) disk g {:again? true})) stays)
           (select-keys g stays))))

(defn merged
  "Three-way merge of graphs, with units resolved again from their own view where
  the merge needs it: `merge/merge3`'s answer. `known-of` makes the `known` of
  files that are on no disk."
  [known-of base ours theirs opts]
  (let [{:keys [graph report] :as r} (merge/merge3 base ours theirs opts)
        ids (:re-resolve report)]
    (if (empty? ids)
      r
      (let [disk (files-of graph any? view/default-options)]
        (assoc r :graph (:graph (rebuilt (known-of disk) disk graph {:re-resolve ids})))))))
