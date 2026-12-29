(ns robertluo.clodolt.formats-test
  "Files that are entities: declared, written back, and plain files again."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.edits :as edits]
            [robertluo.clodolt.api.shape :as shape]
            [robertluo.clodolt.api.unshape :as unshape]
            [robertluo.clodolt.checkout :as checkout]
            [robertluo.clodolt.formats :as formats]
            [robertluo.clodolt.graphs :as graphs]
            [robertluo.clodolt.kinds :as kinds]
            [robertluo.clodolt.layout :as layout]
            [robertluo.clodolt.things :as things]))

(def notes
  "A format of its own: a line `= title` begins a part; what holds `???` is not read."
  {:format/name :notes
   :format/kinds {:pages {:page/path {:type :string :required? true}
                          :page/parts {:type [:ref :part/id] :many? true :ordered? true}}
                  :parts {:part/title {:type :text} :part/text {:type :text}}}
   :format/file {:kind :pages :path :page/path :parts :page/parts}
   :format/alike [[:part/title] [:part/text]]
   :format/read (fn [text]
                  (when-not (str/includes? text "???")
                    (vec (for [s (re-seq #"(?m)(?:\A|^= )(?:(?!^= )[\s\S])+" text)
                               :let [[_ title more] (re-matches #"= ([^\n]*)\n?([\s\S]*)" s)]]
                           (if title (cond-> {:part/title title} (seq more) (assoc :part/text more)) {:part/text s})))))
   :format/write (fn [parts]
                   (reduce (fn [out {:part/keys [title text]}]
                             (str out (when-not (or (= "" out) (str/ends-with? out "\n")) "\n") (when title (str "= " title "\n")) text))
                           "" parts))})

(def ^:private known (formats/by-name [notes]))
(def ^:private env (assoc graphs/env :edit (formats/editing known edits/edited)))

(def ^:private page "Before\n= Use\nCalls `a.util/helper`.\n= More\nText\n")
(def ^:private files
  {"src/a/util.clj" "(ns a.util)\n\n(defn helper [] 1)\n"
   "docs/a.txt" page, "docs/open.txt" "= T\n???\n", "docs/deep/b.txt" "= B\nb\n", "NOTES" "= N\n"})

(defn- effect [c globs] [:kinds nil {:change/id c :kind/name :pages :kind/format {:notes globs}}])
(defn- change
  "[state change] of `files` with the pages at `globs` declared, and `more` effects done, functions of its id."
  [globs & more]
  (let [[s ids] (graphs/does env (graphs/start files) [[:changes nil {:change/id :x :change/parents ["main"]}] (effect :x globs)])
        c (:x ids)]
    [(reduce (fn [s f] (first (graphs/does env s [(f s c)]))) s more) c]))

(defn- pages [g] (into {} (for [e (vals (get-in g [:entities :pages]))] [(:page/path e) e])))
(defn- parts "The parts of the page at `path`, in order." [g path] (map #(get-in g [:entities :parts (:part/id %)]) (:page/parts (get (pages g) path))))
(defn- text-of [g path] (get (formats/texts known g) path))
(defn- asset-text [g path] (some-> (get-in g [:assets path :content]) (String. "UTF-8")))
(defn- shown [s c] (graphs/shown (assoc graphs/empty-directory :formats known) s c))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.formats)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest files-become-entities-where-a-kind-says-so
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c)]
    (is (= ["docs/a.txt"] (keys (pages g))))
    (is (= #{"NOTES" "docs/open.txt" "docs/deep/b.txt"} (set (keys (:assets g)))) "the format does not read one; others are not where it says")
    (is (= [nil "Use" "More"] (map (comp first :part/title) (parts g "docs/a.txt"))))
    (is (= page (text-of g "docs/a.txt")) "it is the same file")
    (is (= [{:var/id (graphs/var-id g "a.util" "helper")}] (filter map? (:part/text (second (parts g "docs/a.txt"))))) "what it names is a reference")
    (is (= (select-keys g [:kinds :entities])
           (select-keys (unshape/graph (update-vals (shape/entities c g) (fn [es] (mapv #(dissoc % :change/id) es)))) [:kinds :entities])) "the API tells all of it")
    (is (nil? (things/check g nil)))
    (testing "what is refused"
      (let [does (fn [& effects] #(graphs/does env s effects))]
        (graphs/refused #"declared" (does (effect c ["NOTES"])))
        (graphs/refused #"made of" (does [:kinds {:change/id c :kind/name :parts} nil]))
        (graphs/refused #"attributes of that" (does [:kinds {:change/id c :kind/name :pages} {:kind/attributes {:page/x {:type :string}}}]))
        (graphs/refused #"there, as an entity" (does [:assets nil {:change/id c :asset/path "docs/a.txt" :asset/content (.getBytes "x")}]))
        (graphs/refused #"format :other, which is not here"
                        #(graphs/does env (graphs/start files) [[:changes nil {:change/id :x :change/parents ["main"]}]
                                                                [:kinds nil {:change/id :x :kind/name :pages :kind/format {:other ["*"]}}]]))))))

(deftest which-files-they-are-may-change
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c)
        to (fn [globs] (graphs/at (first (graphs/does env s [[:kinds {:change/id c :kind/name :pages} {:kind/format {:notes globs}}]])) c))]
    (let [more (to ["docs/**/*.txt" "NOTES"])]
      (is (= #{"docs/a.txt" "docs/deep/b.txt" "NOTES"} (set (keys (pages more)))))
      (is (= (get (pages g) "docs/a.txt") (get (pages more) "docs/a.txt")) "one that was is as it was"))
    (let [other (to ["NOTES"])]
      (is (= ["NOTES"] (keys (pages other))))
      (is (= page (asset-text other "docs/a.txt")) "a plain file again")
      (is (= 1 (count (get-in other [:entities :parts])))))))

(deftest without-the-kind-they-are-plain-files
  (let [[s c] (change ["docs/*.txt"]), before (graphs/at s "main")
        g (graphs/at (first (graphs/does env s [[:kinds {:change/id c :kind/name :pages} nil]])) c)]
    (is (= [nil nil] [(:kinds g) (:entities g)]))
    (is (= (keys (:assets before)) (sort (keys (:assets g)))))
    (is (= page (asset-text g "docs/a.txt")))))

(deftest a-file-written-where-they-are-is-one
  (let [write (fn [path text] (fn [_ c] [:assets nil {:change/id c :asset/path path :asset/content (.getBytes ^String text)}]))
        [s c] (change ["docs/*.txt"] (write "docs/new.txt" "= New\n") (write "docs/no.txt" "= ???") (write "new.txt" "= New\n")), g (graphs/at s c)]
    (is (= #{"docs/a.txt" "docs/new.txt"} (set (keys (pages g)))))
    (is (= #{"NOTES" "docs/open.txt" "docs/no.txt" "docs/deep/b.txt" "new.txt"} (set (keys (:assets g)))))
    (let [[s] (graphs/does env s [[:assets {:change/id c :asset/path "docs/open.txt"} {:asset/content (.getBytes "= T\nclosed\n")}]])]
      (is (contains? (pages (graphs/at s c)) "docs/open.txt") "one that is read now"))))

(deftest a-page-stays-one-its-format-reads
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c), id (:part/id (last (parts g "docs/a.txt")))
        put (fn [env v] (graphs/at (first (graphs/does env s [[:parts {:change/id c :part/id id} v]])) c))]
    (is (= (str/replace page "Text" "Other") (text-of (put env {:part/text "Other\n"}) "docs/a.txt")))
    (is (= (str/replace page "Text\n" "Other") (text-of (put env {:part/text "Other"}) "docs/a.txt")) "a last line may be without its end")
    (graphs/refused #"docs/a.txt would not read" #(put env {:part/text "a\n= Another\n"}))
    (graphs/refused #"docs/a.txt would not read" #(put env {:part/text "???"}))
    (graphs/refused #"which is not here" #(put (assoc env :edit (formats/editing {} edits/edited)) {:part/text "a"}))))

(deftest a-directory-has-them-as-files
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c), d (shown s c)]
    (is (= page (String. ^bytes (get-in d [:files "docs/a.txt" :content]) "UTF-8")))
    (is (str/ends-with? (get-in d [:files "clodolt/pages.edn" :text]) "{:kind/name :pages\n :kind/format {:notes [\"docs/*.txt\"]}}\n") "what is declared, and no more")
    (is (not (contains? (:files d) "clodolt/parts.edn")))
    (is (= [] (graphs/typed d)) "it says what the change does")
    (testing "a rename is in the text too"
      (let [[s] (graphs/does env s [[:vars {:change/id c :var/id (graphs/var-id g "a.util" "helper")} {:var/name "aid"}]])]
        (is (= (str/replace page "helper" "aid") (String. ^bytes (get-in (graphs/shown d s c {:edits-taken? true}) [:files "docs/a.txt" :content]) "UTF-8")))))
    (testing "where its format is not"
      (graphs/refused #"in format :notes, which is not here" #(graphs/shown graphs/empty-directory s c))
      (is (= g (graphs/at s c))))
    (testing "read as a project of its own"
      (let [there (formats/as-entities known {} (:graph (layout/read-in graphs/known (:files d) {})))]
        (is (= page (text-of there "docs/a.txt")))
        (is (= (update-vals (:kinds g) #(dissoc % :merge)) (:kinds there)))
        (is (nil? (things/check there nil)))))
    (testing "imported"
      (let [r (checkout/imported graphs/known (assoc d :view nil :base nil) {:name "t" :heads {"main" "c"} :graph-at (constantly {})} {})
            es (:op/entities (peek (second (:tx-data r))))]
        (is (= ["docs/a.txt"] (map :page/path (filter :page/path (map #(or (:entity/value %) %) (:entities es))))))))))

(deftest what-a-kind-of-files-is-kept-as
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c)
        [id] (keys (get-in g [:entities :pages]))]
    (graphs/refused #"beside them" #(things/check (assoc-in g [:assets "docs/a.txt"] {:path "docs/a.txt" :content (byte-array 0)}) nil))
    (graphs/refused #"Not a path" #(things/check (assoc-in g [:entities :pages id :page/path] "../a.txt") nil))
    (graphs/refused #"as kinds are kept" #(kinds/check (assoc-in g [:kinds :pages :format] {:notes []}) nil))
    (graphs/refused #"as kinds are kept" #(kinds/check (update g :kinds dissoc :pages) nil))))
