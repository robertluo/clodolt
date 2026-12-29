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
   :format/comment ["<!-- " " -->"]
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
(def ^:private env (assoc graphs/env :edit (formats/editing known edits/edited) :merge (formats/merging known (:merge graphs/env))))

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

;; ---------------------------------------------------------------------------
;; Merging

(defn- bytes-of [^String s] (.getBytes s "UTF-8"))
(defn- wrote [path text] (fn [c] [:assets nil {:change/id c :asset/path path :asset/content (bytes-of text)}]))
(defn- rewrote [path text] (fn [c] [:assets {:change/id c :asset/path path} {:asset/content (bytes-of text)}]))
(defn- part-named [g path title] (first (filter #(= [title] (:part/title %)) (parts g path))))
(defn- put-part [id v] (fn [c] [:parts {:change/id c :part/id id} v]))
(defn- put-page [id v] (fn [c] [:pages {:change/id c :page/id id} v]))

(defn- merged
  "[state change] of the merge, in state `s`, of two changes on `rev`, by `ours` and
  `theirs`, effects as functions of their change."
  [s rev ours theirs]
  (let [on (fn [temp fs] (into [[:changes nil {:change/id temp :change/parents [rev]}]] (map #(% temp)) fs))
        [s ids] (graphs/does env s (concat (on :o ours) (on :t theirs) [[:changes nil {:change/id :m :change/parents [:o :t]}]]))]
    (is (nil? (things/check (graphs/at s (:m ids)) nil)) "it can be kept")
    [s (:m ids)]))
(defn- merges [& args] (apply graphs/at (apply merged args)))
(defn- declares [globs] #(effect % globs))
(defn- conflicts [g] (map (juxt :kind :of :attributes) (vals (:conflicts g))))

(deftest a-merge-with-files-that-were-plain
  (let [s (graphs/start files), more (str page "= End\n"), edited (str/replace page "Text" "Other")]
    (testing "one side declares, the other writes"
      (doseq [[ours theirs] [[[(declares ["docs/*.txt"])] [(rewrote "docs/a.txt" more) (wrote "docs/new.txt" "= New\n")]]
                             [[(rewrote "docs/a.txt" more) (wrote "docs/new.txt" "= New\n")] [(declares ["docs/*.txt"])]]]
              :let [g (merges s "main" ours theirs)]]
        (is (= {"docs/a.txt" more "docs/new.txt" "= New\n"} (formats/texts known g)))
        (is (= 5 (count (get-in g [:entities :parts]))))
        (is (empty? (:conflicts g)))))
    (testing "both declare, and write"
      (let [g (merges s "main" [(declares ["docs/*.txt"])] [(rewrote "docs/a.txt" edited) (declares ["docs/**/*.txt"])])]
        (is (= {"docs/a.txt" edited "docs/deep/b.txt" "= B\nb\n"} (formats/texts known g)))
        (is (= {:notes ["docs/*.txt" "docs/**/*.txt"]} (get-in g [:kinds :pages :format])))))
    (testing "one that cannot be read on a side is plain"
      (let [g (merges s "main" [(declares ["docs/*.txt"])] [(rewrote "docs/a.txt" "???\n")])]
        (is (nil? (text-of g "docs/a.txt")))
        (is (= "???\n" (asset-text g "docs/a.txt")))))
    (testing "the kind is gone on a side: so are its entities, and no text"
      (let [[s c] (change ["docs/*.txt"]), id (:part/id (part-named (graphs/at s c) "docs/a.txt" "More"))
            g (merges s c [(fn [c] [:kinds {:change/id c :kind/name :pages} nil])] [(put-part id {:part/text "Other\n"})])]
        (is (= [nil nil edited] [(:kinds g) (:entities g) (asset-text g "docs/a.txt")]))))
    (testing "where no file is another on a side, no format is needed"
      (let [[s c] (change ["docs/*.txt"])
            [s ids] (graphs/does (assoc env :merge (formats/merging {} (:merge graphs/env))) s
                                 [[:changes nil {:change/id :o :change/parents [c]}] ((rewrote "NOTES" "n") :o) [:changes nil {:change/id :t :change/parents [c]}]
                                  [:changes nil {:change/id :m :change/parents [:o :t]}]])]
        (is (= page (text-of (graphs/at s (:m ids)) "docs/a.txt")))))))

(deftest a-merge-of-pages
  (let [[s c] (change ["docs/*.txt"] (fn [_ c] ((wrote "docs/z.txt" "= Z\nz\n= Y\ny\n") c))), g (graphs/at s c)
        id (fn [path title] (:part/id (part-named g path title)))
        page-id (fn [path] (:page/id (get (pages g) path)))
        links (fn [& ids] (mapv #(hash-map :part/id %) ids))
        intro (:part/id (first (parts g "docs/a.txt")))]
    (testing "a part each"
      (is (= (-> page (str/replace "Calls" "Asks") (str/replace "Text" "Other"))
             (text-of (merges s c [(put-part (id "docs/a.txt" "Use") {:part/text "Asks `a.util/helper`.\n"})] [(put-part (id "docs/a.txt" "More") {:part/text "Other\n"})]) "docs/a.txt"))))
    (testing "taken out on one side, written on the other"
      (let [out (fn [c] [:parts {:change/id c :part/id (id "docs/a.txt" "Use")} nil]), write (put-part (id "docs/a.txt" "Use") {:part/text "New\n"})]
        (doseq [[ours theirs] [[[out] [write]] [[write] [out]]]]
          (is (= "Before\n= Use\nNew\n= More\nText\n" (text-of (merges s c ours theirs) "docs/a.txt"))))))
    (testing "a file taken out, in which the other wrote"
      (is (= "Before\n= Use\nCalls `a.util/helper`.\n= More\nOther\n"
             (text-of (merges s c (into [(fn [c] [:pages {:change/id c :page/id (page-id "docs/a.txt")} nil])]
                                        (for [p (parts g "docs/a.txt")] (fn [c] [:parts {:change/id c :part/id (:part/id p)} nil])))
                              [(put-part (id "docs/a.txt" "More") {:part/text "Other\n"})]) "docs/a.txt"))))
    (testing "one part to two files"
      (let [use-id (id "docs/a.txt" "Use"), more (id "docs/a.txt" "More")
            g (merges s c [(put-page (page-id "docs/a.txt") {:page/parts (links intro more)}) (put-page (page-id "docs/z.txt") {:page/parts (links (id "docs/z.txt" "Z") (id "docs/z.txt" "Y") use-id)})]
                      [(put-page (page-id "docs/a.txt") {:page/parts (links intro more)}) (wrote "docs/n.txt" "= N\n")
                       (fn [c] [:pages nil {:change/id c :page/path "docs/o.txt" :page/parts (links use-id)}])])]
        (is (= "= Z\nz\n= Y\ny\n= Use\nCalls `a.util/helper`.\n" (text-of g "docs/z.txt")))
        (is (= "" (text-of g "docs/o.txt")))))
    (testing "two files at one path"
      (let [g (merges s c [(wrote "docs/n.txt" "= A\na\n= B\nb\n")] [(wrote "docs/n.txt" "= A\na\n= C\nc\n= D\nd\n")])]
        (is (= "= A\na\n= B\nb\n= C\nc\n= D\nd\n" (text-of g "docs/n.txt")) "made on both sides, they are one"))
      (let [g (merges s c [(put-page (page-id "docs/a.txt") {:page/path "docs/n.txt"})] [(put-page (page-id "docs/z.txt") {:page/path "docs/n.txt"})])]
        (is (= [page "= Z\nz\n= Y\ny\n"] (map val (sort-by (comp count key) (formats/texts known g)))) "each is there")))))

(deftest a-conflict-is-in-the-file
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c), id (:part/id (part-named g "docs/a.txt" "Use")), page-id (:page/id (get (pages g) "docs/a.txt"))
        [s m] (merged s c [(put-part id {:part/text "Ours\n"})] [(put-part id {:part/text "Theirs `a.util/helper`\n"}) (put-part (:part/id (part-named g "docs/a.txt" "More")) {:part/text "Other"})])
        g (graphs/at s m), d (shown s m)
        text (fn [d] (String. ^bytes (get-in d [:files "docs/a.txt" :content]) "UTF-8"))
        typed (fn [d f] (assoc-in d [:files "docs/a.txt" :content] (bytes-of (f (text d)))))
        brought (fn [s d] (graphs/at (first (graphs/does env s (graphs/typed d))) m))
        without-marks (fn [t] (-> t (str/replace #"(?s)<!-- \|\|\|.*?<!-- >>>>>>>[^\n]*\n" "") (str/replace #"<!-- <<<<<<<[^\n]*\n" "")))]
    (is (= [[:entity :parts [:part/text]]] (conflicts g)))
    (is (re-matches #"(?s)Before
<!-- <<<<<<< conflict \w{8}: [^\n]+ -->
= Use
Ours
<!-- \|\|\|\|\|\|\| base -->
= Use
Calls `a.util/helper`\.
<!-- ======= [^\n]+ -->
= Use
Theirs `a.util/helper`
<!-- >>>>>>> conflict \w{8} -->
= More
Other" (text d)))
    (is (= [] (graphs/typed d)) "it says what the change does")
    (let [g (brought s (typed d #(str/replace % "Other" "Another")))]
      (is (= 1 (count (:conflicts g))) "it is open while the markers are there")
      (is (= "Before\n= Use\nOurs\n= More\nAnother" (text-of g "docs/a.txt"))))
    (let [g (brought s (typed d without-marks))]
      (is (= [nil "Before\n= Use\nOurs\n= More\nOther"] [(:conflicts g) (text-of g "docs/a.txt")])))
    (let [g (brought s (typed d #(str/replace (without-marks %) "Ours" "Both")))]
      (is (= [nil id] [(:conflicts g) (:part/id (part-named g "docs/a.txt" "Use"))]))
      (is (= "Before\n= Use\nBoth\n= More\nOther" (text-of g "docs/a.txt"))))
    (graphs/refused #"are broken: no end marker" #(brought s (typed d (fn [t] (str/replace t #"<!-- >>>>[^\n]*\n" "")))))
    (testing "read again, it is as open"
      (is (= (:conflicts g) (:conflicts (layout/reread (constantly graphs/known) g)))))
    (testing "one of the file itself"
      (let [[s m] (merged s c [(put-page page-id {:page/path "docs/x.txt"})] [(put-page page-id {:page/path "docs/y.txt"})])
            d (shown s m), t (String. ^bytes (get-in d [:files "docs/x.txt" :content]) "UTF-8"), [line rest] (str/split t #"\n" 2)
            back (fn [t] (graphs/at (first (graphs/does env s (graphs/typed (assoc-in d [:files "docs/x.txt" :content] (bytes-of t))))) m))]
        (is (re-matches #"<!-- conflict \w{8}: :page/path written on both sides, this is as on [^;]+; on [^:]+: \"docs/y.txt\"; delete this line once resolved -->" line))
        (is (= page rest))
        (is (= [] (graphs/typed d)))
        (is (= [nil page] ((juxt :conflicts #(text-of % "docs/x.txt")) (back rest))))))))

(deftest what-a-view-says-of-its-files
  (let [[s c] (change ["docs/*.txt"]), g (graphs/at s c), d (shown s c)
        typed (fn [files] (:report (checkout/synced graphs/known (update d :files #(reduce-kv (fn [m p t] (if t (assoc m p {:content (bytes-of t) :executable? false}) (dissoc m p))) % files)) {})))
        said (fn [files] (select-keys (typed files) [:parts :left]))]
    (is (= {} (said {})))
    (is (= {} (said {"docs/a.txt" (str/replace page "Text" "Other")})) "a part known by its title is as expected")
    (is (= {:parts [["docs/a.txt: Use" "docs/a.txt: Uses"]]} (said {"docs/a.txt" (str/replace page "= Use" "= Uses")})))
    (is (= {:parts [["docs/a.txt" "docs/b.txt"]]} (said {"docs/a.txt" nil "docs/b.txt" page})))
    (is (= {:parts [["docs/a.txt: More" "docs/c.txt: More"]]} (said {"docs/a.txt" (str/replace page "= More\nText\n" "") "docs/c.txt" "= C\n= More\nText\n"})))
    (is (= {:left ["docs/a.txt"]} (said {"docs/a.txt" "???"})))
    (is (= {:left ["docs/open.txt"]} (formats/report known {} g)))))

(deftest any-merge-can-be-kept-and-shown
  (let [r (java.util.Random. 5), pick (fn [xs] (nth xs (.nextInt r (count xs))))
        [s c] (change ["docs/*.txt"] (fn [_ c] ((wrote "docs/z.txt" "= Z\nz\n= Y\ny\n") c)))
        some-text #(str (pick ["" "Intro\n"]) (apply str (for [t (distinct (repeatedly (.nextInt r 5) (fn [] (pick ["Use" "More" "Z" "Y" "N"]))))] (str "= " t "\n" (pick ["" "x\n" "y\n" "`a.util/helper`\n"])))))
        side (fn [s temp]
               (let [d (shown s c)
                     files (reduce (fn [m _] (let [p (pick ["docs/a.txt" "docs/z.txt" "docs/n.txt" "docs/m.txt"])]
                                               (if (zero? (.nextInt r 4)) (dissoc m p) (assoc m p {:content (bytes-of (some-text)) :executable? false}))))
                                   (:files d) (range (inc (.nextInt r 3))))
                     [[_ _ op]] (graphs/typed (assoc d :files files))]
                 (when op [temp op])))]
    (dotimes [_ 60]
      (let [[s ids] (graphs/does env s (for [t [:o :t]] [:changes nil {:change/id t :change/parents [c]}]))
            write (fn [s t] (if-let [[_ op] (side s t)]
                              (let [id (ids t)]
                                (first (graphs/does env s [[:operations nil (-> op (dissoc :op/branch) (assoc :op/change id :op/base (graphs/commit-of s id))
                                                                                (update :op/entities update-vals (fn [es] (mapv #(assoc % :change/id id) es))))]])))
                              s))
            s (reduce write s [:o :t])
            [s {:keys [m]}] (graphs/does env s [[:changes nil {:change/id :m :change/parents [(ids :o) (ids :t)]}]])
            g (graphs/at s m), d (shown s m)
            in-pages (mapcat #(map :part/id (:page/parts %)) (vals (pages g)))]
        (is (nil? (things/check g nil)))
        (is (= (set in-pages) (set (keys (get-in g [:entities :parts])))) "each part is in a file")
        (let [parts-in (fn [rev] (get-in (graphs/at s rev) [:entities :parts])), was (parts-in c), now (get-in g [:entities :parts])
              open (set (keep :entity (vals (:conflicts g))))]
          (is (= [] (for [t [:o :t], [id p] (parts-in (ids t)), a [:part/title :part/text]
                          :when (and (was id) (not= (get p a) (get-in was [id a])) (not (open id)) (not= (get p a) (get-in now [id a])))]
                      [t p (now id)])) "what a side wrote is there, or in conflict"))
        (is (= [] (graphs/typed d)) "it is shown as it is")))))
