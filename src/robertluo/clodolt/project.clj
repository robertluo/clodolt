(ns robertluo.clodolt.project
  "Project directories and file views: reading a project's files, writing a
  graph as a view, and reading an edited view back (used by
  `robertluo.clodolt/import!` and `robertluo.clodolt.working-copy`).

  What is imported: the project's files, those git tracks or would track
  (`git ls-files`, .gitignore respected), or without git every file outside
  hidden directories. Every Clojure file (.clj .cljc .cljs .edn), where ever
  it is, goes into the graph; every other file is stored whole, as an asset.
  Paths are stored relative to the root.

  What is known about dependencies (which of their vars are macros) comes from
  analyzing the project's classpath, `clojure -Spath`, when it has a deps.edn."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [robertluo.clodolt.analysis :as analysis]
            [robertluo.clodolt.expansion :as expansion]
            [robertluo.clodolt.graph :as graph]
            [robertluo.clodolt.sync :as sync]
            [robertluo.clodolt.syntax :as syntax]
            [robertluo.clodolt.view :as view]
            [rewrite-clj.node :as rn]
            [rewrite-clj.parser :as rp])
  (:import (java.io File)
           (java.nio.file Files)))

;; ---------------------------------------------------------------------------
;; Reading a directory

(def ^:private source-pattern #".*\.(clj|cljc|cljs|edn)$")

(defn- deps-edn [root]
  (let [f (io/file root "deps.edn")]
    (when (.isFile f) (edn/read-string (slurp f)))))

(defn- usable-aliases
  "Aliases adding paths or dependencies, without replacing the project's own."
  [deps]
  (sort (for [[k a] (:aliases deps)
              :when (and (map? a) (or (:extra-paths a) (:extra-deps a))
                         (not (or (:replace-paths a) (:replace-deps a)))
                         (every? string? (:extra-paths a)))]
          k)))

(defn source-paths
  "Directories under `root` whose Clojure files belong to the project."
  [root]
  (let [deps (deps-edn root)
        paths (if deps
                (concat (:paths deps ["src"])
                        (mapcat #(get-in deps [:aliases % :extra-paths]) (usable-aliases deps)))
                ["src"])]
    (->> paths (filter string?) distinct (filter #(.isDirectory (io/file root %))) sort vec)))

(defn- relative [^File root ^File f]
  (str/replace (str (.relativize (.toPath (.getCanonicalFile root)) (.toPath (.getCanonicalFile f))))
               File/separatorChar \/))

(defn- git-files
  "Paths under `root` that git tracks or would track, or nil outside git."
  [root]
  (let [{:keys [exit out]} (shell/sh "git" "ls-files" "-z" "--cached" "--others" "--exclude-standard"
                                     :dir (str root))]
    (when (zero? exit)
      (remove str/blank? (str/split out #"\x00")))))

(defn- walked-files
  "Paths of the files under `root`, hidden files and directories left out
  unless their path is in `keep-hidden`."
  [^File root keep-hidden]
  (let [hidden-dirs (set (for [p keep-hidden
                               :let [parts (str/split p #"/")]
                               i (range 1 (count parts))]
                           (str/join "/" (take i parts))))]
    (letfn [(walk [^File dir]
              (mapcat (fn [^File f]
                        (let [path (relative root f)]
                          (cond
                            (and (str/starts-with? (.getName f) ".")
                                 (not (contains? keep-hidden path))
                                 (not (contains? hidden-dirs path))) nil
                            (.isDirectory f) (walk f)
                            (.isFile f) [path])))
                      (sort (.listFiles dir))))]
      (walk root))))

(def ^:private never-project
  "What tools leave in a project, never part of it, ignored by git or not: a
  view's own records, and the Clojure CLI's cache (written by
  `classpath`, in the very directory it reads)."
  [".clodolt/" ".cpcache/"])

(defn project-files
  "Paths of the project's files under `root`, sorted. A view's own records
  (.clodolt/) and the Clojure CLI's cache (.cpcache/) are not among them.
  Without git, hidden files are left out, but for those in `keep-hidden` (a
  view keeps the hidden files of its branch)."
  ([root] (project-files root #{}))
  ([root keep-hidden]
  (let [root (io/file root)]
    (->> (or (git-files root) (walked-files root keep-hidden))
         (remove (fn [p] (some #(str/starts-with? p %) never-project)))
         (filter #(.isFile (io/file root %)))
         distinct sort vec))))

(defn- graph-file?
  "Whether the file at `path` goes into the graph: every Clojure file, where
  ever it is, so a Clojure file's one record is its code."
  [path]
  (boolean (re-matches source-pattern path)))

(defn read-project
  "The files of the project at `root`: {:sources [{:path :text}] :assets
  {path {:path :content :executable?}}}. `keep-hidden` as in `project-files`."
  ([root] (read-project root #{}))
  ([root keep-hidden]
  (let [paths (project-files root keep-hidden)
        {graph-paths true asset-paths false} (group-by graph-file? paths)]
    {:sources (mapv (fn [p] {:path p :text (slurp (io/file root p))}) graph-paths)
     :assets (into (sorted-map)
                   (for [p asset-paths :let [f (io/file root p)]]
                     [p {:path p
                         :content (Files/readAllBytes (.toPath f))
                         :executable? (.canExecute f)}]))})))

(defn sources
  "The project's Clojure files that go into the graph, as [{:path :text}]
  sorted by path."
  [root]
  (:sources (read-project root)))

(defn classpath
  "The project's classpath entries, from `clojure -Spath` with its usable
  aliases; nil without a deps.edn."
  [root]
  (when-let [deps (deps-edn root)]
    (let [aliases (usable-aliases deps)
          args (cond-> ["clojure" "-Spath"] (seq aliases) (conj (str "-A" (str/join aliases))))
          {:keys [exit out err]} (apply shell/sh (concat args [:dir (str root)]))]
      (when-not (zero? exit)
        (throw (ex-info (str "clojure -Spath failed: " err) {:root (str root) :exit exit})))
      (str/split (str/trim out) (re-pattern File/pathSeparator)))))

(defn externals
  "What is known about code outside the project at `root`: clojure.core and
  clojure.test, and the vars defined on its `classpath` outside its own files."
  ([root] (externals root (classpath root)))
  ([root classpath]
  (let [resolve (fn [p] (let [f (io/file p)] (.getCanonicalFile (if (.isAbsolute f) f (io/file root p)))))
        own (set (map resolve (source-paths root)))
        outside (->> classpath (map resolve) (remove own) (filter #(.exists ^File %)))]
    (merge @graph/default-externals
           (when (seq outside)
             (analysis/external-vars (map str outside)))))))

(defn expansion
  "What macro expansion finds in the project's `sources`, run in an ephemeral
  JVM on its `classpath`. This loads the project's namespaces: it runs its
  code."
  [root classpath sources]
  (when (empty? classpath)
    (throw (ex-info "Macro expansion needs the project's classpath (a deps.edn)" {:root (str root)})))
  (expansion/expand root classpath sources
                    (into {} (keep (fn [src] (when-let [n (graph/source-ns src)] [(:path src) n]))) sources)))

;; ---------------------------------------------------------------------------
;; Views

(defn write-view!
  "Writes the files of graph `g`, and its assets, under `dir`, laid out with
  zprint `options`. Answers the paths written."
  [dir g options]
  (let [write (fn [path f]
                (let [file (io/file dir path)]
                  (io/make-parents file)
                  (f file)
                  path))]
    (vec (sort (concat
                (for [[id {:keys [path]}] (:files g)]
                  (write path #(spit % (view/render g id options))))
                (for [{:keys [path content executable?]} (vals (:assets g))]
                  (write path #(do (io/copy ^bytes content ^File %)
                                   (when executable? (.setExecutable ^File % true))))))))))

;; ---------------------------------------------------------------------------
;; Reading a view back

(defn expanded?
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

(defn- read-view
  "The sources and assets of the view in `dir`, exported from graph `old`,
  with what conflicts are still marked: {:sources :assets :open}."
  [dir old]
  (let [{:keys [sources assets]} (read-project dir (into (set (keys (:assets old)))
                                                         (map :path (vals (:files old)))))
        stripped (mapv #(strip-conflicts (:text %) (:conflicts old)) sources)
        open-assets (for [c (vals (:conflicts old)) :when (= :asset (:kind c))
                          :let [a (get assets (:path c))]
                          :when (and a (str/includes? (String. ^bytes (:content a) "UTF-8")
                                                      (str "<<<<<<< " (view/conflict-tag (:id c)))))]
                      (:id c))]
    {:sources (mapv (fn [src {:keys [lines]}] (assoc src :text lines)) sources stripped)
     :assets assets
     :open (into (set open-assets) (mapcat :open stripped))}))

(defn rebuild
  "Reconciles graph `old` with the view of it in `dir`: reconcile's answer,
  with :expansion-errors."
  [dir old {:keys [expand? re-resolve]}]
  (let [{:keys [sources assets open]} (read-view dir old)
        cp (classpath dir)
        ex (when (or expand? (expanded? old)) (expansion dir cp sources))
        new (assoc (graph/build sources {:externals (externals dir cp) :expansion ex}) :assets assets)]
    (assoc (sync/reconcile old new {:open open :re-resolve (or re-resolve #{})})
           :expansion-errors (vec (for [[path {:keys [errors]}] ex, e errors] (str path ": " e))))))

(defn refresh-view!
  "Rewrites what in `dir` no longer says what graph `g` says, and removes what
  `previous` (the graph the view showed) had and `g` has not. Answers the
  paths rewritten or removed."
  [dir previous g]
  (let [files (for [[id {:keys [path]}] (:files g)
                    :let [f (io/file dir path)
                          text (view/render g id)]
                    :when (or (not (.isFile f)) (not= (syntax/parse (slurp f)) (syntax/parse text)))]
                (do (io/make-parents f) (spit f text) path))
        assets (for [{:keys [path content executable?]} (vals (:assets g))
                     :let [f (io/file dir path)]
                     :when (or (not (.isFile f))
                               (not (java.util.Arrays/equals ^bytes content (Files/readAllBytes (.toPath f)))))]
                 (do (io/make-parents f) (io/copy ^bytes content f)
                     (when executable? (.setExecutable f true))
                     path))
        now (into (set (keys (:assets g))) (map :path (vals (:files g))))
        gone (for [path (concat (keys (:assets previous)) (map :path (vals (:files previous))))
                   :when (not (now path))
                   :let [f (io/file dir path)]
                   :when (.isFile f)]
               (do (.delete f) path))]
    (vec (sort (distinct (concat files assets gone))))))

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

(defn refresh-linked-view!
  "Rewrites in `dir`, a directory the project lives in (not one CloDolt
  wrote), what does not say what graph `g` says, keeping the directory's own
  layout: a file whose code says it already is left as written; one that
  does not is written as `g` prints it, but for its top-level forms the
  file held already, which keep their text (`previous`, the graph the
  directory showed, says what was removed). Assets are written when their
  bytes changed, and what `previous` had and `g` has not is removed.
  Answers the paths rewritten or removed."
  [dir previous g]
  (let [text-at (fn [graph] (into {} (for [[id {:keys [path]}] (:files graph)] [path (delay (view/render graph id))])))
        files (for [[path text] (text-at g)
                    :let [f (io/file dir path)
                          disk (when (.isFile f) (slurp f))
                          says (syntax/parse @text)]
                    :when (or (nil? disk) (not= (syntax/parse disk) says))]
                (let [merged (when disk (keep-layout disk @text))]
                  (io/make-parents f)
                  (spit f (if (and merged (= says (syntax/parse merged))) merged @text))
                  path))
        assets (for [[path {:keys [content executable?]}] (:assets g)
                     :let [f (io/file dir path)
                           was (get-in previous [:assets path :content])]
                     :when (or (nil? was) (not (.isFile f)) (not (java.util.Arrays/equals ^bytes was ^bytes content)))]
                 (do (io/make-parents f) (io/copy ^bytes content f)
                     (when executable? (.setExecutable f true))
                     path))
        now (into (set (keys (:assets g))) (map :path (vals (:files g))))
        gone (for [path (concat (keys (:assets previous)) (map :path (vals (:files previous))))
                   :when (not (now path))
                   :let [f (io/file dir path)]
                   :when (.isFile f)]
               (do (.delete f) path))]
    (vec (sort (distinct (concat files assets gone))))))

(defn re-resolve
  "Graph `g` with units `ids` resolved again from its own view."
  [g ids]
  (let [dir (.toFile (Files/createTempDirectory "clodolt-merge" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (write-view! dir g view/default-options)
    (:graph (rebuild dir g {:re-resolve ids}))))
