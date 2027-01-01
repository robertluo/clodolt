(ns robertluo.clodolt.merge
  "Three-way merge of all that graphs have: their code, which the clojure component
  merges (`robertluo.clodolt.clojure/merged`, which has its conflicts), and what
  core keeps beside it, each by its own. What both sides changed, differently, is a
  conflict in the graph, and the result is always a valid graph.

  A conflict: {:id :kind :labels {:ours :theirs} ...}
    :entity      one of a kind the project declares, and
    :kind        a kind, written on both sides, ours standing (kinds.clj)
    :decision    :decision written on both sides, ours standing; :detail
                 {:base :ours :theirs}, each whole
    :asset       :path, a text file holding both versions between markers"
  (:require [clojure.string :as str]
            [robertluo.clodolt.clojure :as clj]
            [robertluo.clodolt.decisions :as decisions]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.platforms :as platforms])
  (:import (java.nio ByteBuffer)
           (java.nio.charset CharacterCodingException CodingErrorAction StandardCharsets)))

;; ---------------------------------------------------------------------------
;; Other files

(defn- text-of
  "Bytes as UTF-8 text, or nil when they are not."
  [^bytes bs]
  (when bs
    (try (str (.decode (doto (.newDecoder StandardCharsets/UTF_8)
                         (.onMalformedInput CodingErrorAction/REPORT)
                         (.onUnmappableCharacter CodingErrorAction/REPORT))
                       (ByteBuffer/wrap bs)))
         (catch CharacterCodingException _ nil))))

(defn- line-block [s] (cond (empty? s) "" (str/ends-with? s "\n") s :else (str s "\n")))

(defn- marked
  "The texts of a file changed on both sides, nil for none, in one, between
  the markers of conflict `id`."
  {:examples {[1 {:ours "o" :theirs "t"} nil "a" "b\n"]
              "<<<<<<< conflict 1: o\na\n||||||| base\n======= t\nb\n>>>>>>> conflict 1\n"}}
  [id labels base ours theirs]
  (let [tag (subs (str id) 0 (min 8 (count (str id))))]
    (str "<<<<<<< conflict " tag ": " (:ours labels) "\n" (line-block ours)
         "||||||| base\n" (line-block base)
         "======= " (:theirs labels) "\n" (line-block theirs)
         ">>>>>>> conflict " tag "\n")))

(defn- merged-asset
  "The file at `path` of a merge, from what each graph has there, nil for
  none: {:asset}, with its :conflict where both changed a text, or a :repair,
  what is said of it, where both changed what is none."
  [id-fn labels path b o t]
  (let [said (fn [a] (some-> a (update :content vec)))
        [b* o* t*] (map said [b o t])
        texts (map #(text-of (:content %)) [b o t])
        plain (fn [a] (some-> a (update :content byte-array)))]
    (cond
      (= o* t*) {:asset (plain o)}
      (= o* b*) {:asset (plain t)}
      (= t* b*) {:asset (plain o)}
      (every? true? (map #(or (some? %1) (nil? %2)) texts [b o t]))
      (let [id (id-fn)]
        {:asset (assoc (or o t) :content (.getBytes ^String (apply marked id labels texts) StandardCharsets/UTF_8))
         :conflict {:id id :kind :asset :path path :labels labels}})
      :else {:asset o :repair (str path ": binary, changed on both sides; kept as on " (:ours labels))})))

(defn- merged-assets
  "The other files of a merge: {:assets :conflicts :repairs}."
  [id-fn labels base ours theirs]
  (let [made (for [path (distinct (mapcat (comp keys :assets) [ours theirs]))]
               [path (apply merged-asset id-fn labels path (map #(get-in % [:assets path]) [base ours theirs]))])]
    {:assets (into {} (for [[path {:keys [asset]}] made :when asset] [path asset]))
     :conflicts (keep (comp :conflict second) made)
     :repairs (keep (comp :repair second) made)}))

;; ---------------------------------------------------------------------------
;; The merge

(defn- subject
  "What conflict `c` of graph `g`, of none of code, is about, in words."
  [g c]
  (case (:kind c)
    :decision (get-in g [:decisions (:decision c) :name])
    :asset (:path c)
    (:entity :kind) (kinds/subject c)))

(defn merge3
  "Merges graph `theirs` into `ours`, from their merge base `base`. Options:
  :labels {:ours :theirs} (branch names), :id-fn for new ids. Answers
  {:graph :report}; the report lists conflicts, repairs, and the units to
  re-resolve because they were resolved against what the other side changed."
  [base ours theirs {:keys [labels id-fn] :or {id-fn random-uuid}}]
  (let [{:keys [graph theirs report]} (clj/merged base ours theirs {:labels labels :id-fn id-fn})
        {:keys [assets repairs] asset-conflicts :conflicts} (merged-assets id-fn labels base ours theirs)
        {:keys [decisions] decision-conflicts :conflicts} (decisions/merged base ours theirs labels id-fn)
        declared (platforms/merged base ours theirs)
        {:keys [kinds entities] kind-conflicts :conflicts} (kinds/merged base ours theirs labels id-fn)
        conflicts (into (or (:conflicts graph) {}) (map (juxt :id identity)) (concat asset-conflicts decision-conflicts kind-conflicts))
        result (-> (assoc graph :assets assets)
                   (cond-> (seq decisions) (assoc :decisions decisions)
                           (seq declared) (assoc :platforms declared))
                   (kinds/with-kinds kinds entities)
                   (cond-> (seq conflicts) (assoc :conflicts conflicts))
                   decisions/pruned
                   (kinds/pruned ours theirs base))
        of-code (into {} (map (juxt :id identity)) (:conflicts report))]
    {:graph result
     :report (-> report
                 (assoc :conflicts (vec (for [{:keys [id kind] :as c} (vals (:conflicts result))]
                                          (or (of-code id) {:id id :kind kind :subject (subject result c)}))))
                 (update :repairs into repairs))}))
