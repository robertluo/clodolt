(ns robertluo.clodolt.web.files-test
  "The tree of a change's files."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.code :as code]
            robertluo.clodolt.web.colours
            robertluo.clodolt.web.content
            [robertluo.clodolt.web.files :as files]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]))

(deftest the-examples-hold
  (doseq [v (mapcat (comp vals ns-interns) '[robertluo.clodolt.web.files robertluo.clodolt.web.content robertluo.clodolt.web.colours]), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest what-is-listed
  (let [ix (code/index {:namespaces [{:ns/id 1 :ns/name "a.core"} {:ns/id 2 :ns/name "b"} {:ns/id 3 :ns/name "clojure.core" :ns/external? true}]
                        :files [{:file/path "src/a/core.clj" :file/dialect :clj :file/ns 1} {:file/path "deps.edn" :file/dialect :edn}]})]
    (is (= [["deps.edn" {:page :file :path "deps.edn"}] ["src/a/core.clj" {:page :ns :ns "a.core"}] ["b" {:page :ns :ns "b"}] ["x.png" {:page :asset :path "x.png"}]]
           (map (juxt :path :route) (files/listed ix [{:asset/path "x.png"}] nil))))))

(deftest files-that-are-entities
  (let [on (fn [kinds] (-> (assoc state/initial :route {:page :ns :project "t" :rev "main" :ns "a"})
                           (state/arrived [:schema] {:schema [:map [:projects [:map [:t [:map [:changes :any]]]]]]})
                           (state/arrived [:change "t" "main"] {'b {:change/id "c1"}})
                           (state/arrived [:kinds "t" "c1"] {'ks kinds})))
        s (on [{:kind/name :pages :kind/format {:markdown ["*.md"]} :kind/attributes {:page/path {:type :string}}}])
        k [:pages "t" "c1" [:pages]]]
    (testing "are asked for whatever the page, where there are such"
      (is (= k (state/pages-key s)))
      (is (contains? (state/to-fetch s) k))
      (is (nil? (state/pages-key (on [{:kind/name :tickets :kind/attributes {:ticket/title {:type :string}}}]))))
      (is (= [:sub {:projects {:t {:pages {{:change/id "c1"} '?pages}}}}] (state/request k))))
    (is (= {:pages [{:page/id 1 :page/path "a.md"}]} (get-in (state/arrived s k {'pages [{:page/id 1 :page/path "a.md"}]}) [:data k])))))

(defn- on
  "The state with the page at `path` of a change that has `texts`, by path, all here."
  [texts path]
  (let [s (-> (assoc state/initial :route (route/parse path))
              (state/arrived [:schema] {:schema [:map [:projects [:map [:t [:map [:changes :any]]]]]]})
              (state/arrived [:change "t" "main"] {'b {:change/id "c1"}})
              (state/arrived [:code "t" "c1"] {'ns [{:ns/id 1 :ns/name "a.b"}] 'vs [] 'fs [{:file/path "src/a/b.clj" :file/dialect :clj :file/ns 1}]})
              (state/arrived [:assets "t" "c1"] {'ai (for [p (keys texts)] {:asset/path p :asset/size 1})}))
        come (fn [s] (reduce (fn [s [_ _ _ p :as k]] (state/arrived s k {'a {:asset/path p :asset/content (.getBytes ^String (texts p))}}))
                             s (filter #(= :asset (first %)) (state/to-fetch s))))]
    (come (come s))))

(defn- parts [s] (tree-seq coll? seq (views/page s)))
(defn- hrefs [s] (into #{} (keep #(when (map? %) (:href %))) (parts s)))
(defn- press [s label]
  (actions/act s (some #(when (and (vector? %) (= :button (first %)) (= label (last %))) (-> % second :on :click first)) (parts s))))

(deftest a-file-as-it-reads
  (let [texts {"docs/a.md" "# On `a`\n[code](../src/a/b.clj) [dir](../x) [gone](no.md) [here](#on-a)\n![pic](p.svg) ![no](q.png) ![ci](https://e.f/g.svg)\n"
               "docs/p.svg" "<svg/>" "x/README.md" "x" "c.json" "{\"a\": 1,\n \"b\": 2}\n"}
        at (fn [p] (on texts (str "/p/t/c/main/a/" p)))]
    (testing "Markdown is formatted; what it links to are pages of the change"
      (let [s (at "docs/a.md")]
        (is (some #{[:h2 {:id "on-a"} "On " [:code "a"]]} (parts s)))
        (is (every? (hrefs s) ["/p/t/c/main/ns/a.b" "/p/t/c/main/a/x/README.md" "/p/t/c/main/a/docs/a.md#on-a" "https://e.f/g.svg"]))
        (is (some #{[:span "gone"]} (parts s)))
        (testing "a picture of the change is asked for and shown, one from elsewhere is not"
          (is (= [[:asset "t" "c1" "docs/p.svg"]] (state/picture-keys s)))
          (is (= [{:src "data:image/svg+xml;base64,PHN2Zy8+" :alt "pic"}] (keep #(when (and (map? %) (:src %)) %) (parts s)))))
        (testing "or its text, when asked for"
          (is (some #{(texts "docs/a.md")} (parts (first (press s "Source")))))
          (is (some #{[:h2 {:id "on-a"} "On " [:code "a"]]} (parts (first (press (first (press s "Source")) "Preview")))))
          (is (some #{(texts "docs/a.md")} (parts (at "docs/a.md#L2"))) "or a line of it is"))
        (is (some #(= [[:page/at "on-a"]] (:replicant/on-mount %)) (filter map? (parts (at "docs/a.md#on-a")))) "shown from where the link leads")))
    (testing "text has its lines numbered, each a link"
      (let [s (at "c.json#L2")]
        (is (every? (hrefs s) ["/p/t/c/main/a/c.json#L1" "/p/t/c/main/a/c.json#L2"]))
        (is (not (contains? (hrefs s) "/p/t/c/main/a/c.json#L3")))
        (is (some #{:span.line-at} (parts s)))
        (is (not (some #{:span.line-at} (parts (at "c.json")))))
        (is (= [[:copy (texts "c.json")]] (second (press s "Copy"))))
        (is (= [:download "c.json"] (take 2 (first (second (press s "Download"))))))
        (is (not-any? #{"Source"} (parts s)))))
    (testing "a picture that is text is one or the other"
      (is (some #{:div.picture} (parts (at "docs/p.svg"))))
      (is (some #{"<svg/>"} (parts (first (press (at "docs/p.svg") "Source"))))))
    (is (= [[:scroll-to "L2"]] (second (actions/act state/initial [:page/at "L2"]))))
    (is (= ["Copied"] (map :message (:toasts (first (actions/act state/initial [:copied true]))))))
    (is (str/includes? (:message (first (:toasts (first (actions/act state/initial [:copied false]))))) "did not"))))

(deftest texts-by-their-syntax
  (let [md "```clojure\n(f)\n```\n```\nplain\n```\n", texts {"a.json" "{}" "b.md" md "LICENSE" "x"}
        at (fn [p] (on texts (str "/p/t/c/main/a/" p)))
        k ["json" "{}"], s (at "a.json"), found [["c-x" "{}"]]
        asked (state/coloured s {k nil})]
    (is (= [k] (state/to-colour s)))
    (is (some #{"{}"} (parts s)) "as it is until then")
    (is (nil? (state/to-colour asked)) "asked about once")
    (is (some #{[:span {:class "c-x"} "{}"]} (parts (state/coloured asked {k found}))))
    (is (= {["b" "c"] found} (:colours (state/coloured (assoc asked :route (route/parse "/p/t")) {["b" "c"] found}))) "those of another page go")
    (is (nil? (state/to-colour (at "LICENSE"))))
    (testing "Markdown: the code in it, or all of it as its text"
      (let [s (at "b.md")]
        (is (= [["clojure" "(f)"]] (state/to-colour s)))
        (is (some #{[:pre.code ["(" [:span {:class "c-x"} "f"] ")"]]} (parts (state/coloured s {["clojure" "(f)"] [[nil "("] ["c-x" "f"] [nil ")"]]}))))
        (is (= [["md" md]] (state/to-colour (at "b.md#L1"))))))))

(deftest what-a-change-did-to-files
  (let [asset (fn [p x] {:asset/path p :asset/content (if (string? x) (.getBytes ^String x) (byte-array x)) :asset/executable? false})
        entry (fn [status old new] (cond-> {:diff/collection :assets :diff/status status} old (assoc :diff/old old) new (assoc :diff/new new)))
        edn {:file/path "deps.edn" :file/dialect :edn}
        es [(entry :changed (asset "a.json" "[1,\n2]") (asset "a.json" "[1,\n3]")) (entry :changed (asset "p.png" [1]) (asset "p.png" [2]))
            (entry :changed (asset "x.bin" [0]) (asset "x.bin" [0 1])) (entry :added nil (asset "n.txt" "new")) (entry :removed (asset "o.txt" "old") nil)
            {:diff/collection :files :diff/status :changed :diff/old edn :diff/new edn}]
        s (-> (on {} "/p/t/c/main") (state/arrived [:diff "t" "c1"] {'d {:diff/change "c1" :diff/base "b1" :diff/entries es}}))
        text (fn [s] (apply str (filter string? (parts s))))
        lines (fn [s] (for [x (parts s) :when (and (vector? x) (= :div.compared (first x))), l (second x)] (apply str (filter string? (tree-seq sequential? seq (drop 2 l))))))
        fold (fn [s p] (first (actions/act s (some #(when (and (vector? %) (= :button.twisty (first %)) (= p (get-in % [1 :on :click 0 1 2]))) (get-in % [1 :on :click 0])) (parts s)))))]
    (testing "a text by its lines, numbered, those there now links"
      (is (= ["11 [1," "2-2]" "2+3]"] (lines s)))
      (is (contains? (hrefs s) "/p/t/c/main/a/a.json#L2")))
    (testing "coloured, each side by its own text"
      (is (= #{["json" "[1,\n2]"] ["json" "[1,\n3]"]} (set (state/to-colour s))))
      (is (some #{[:mark {:class "c-n"} "2"]} (parts (state/coloured s {["json" "[1,\n2]"] [[nil "[1,\n"] ["c-n" "2"] [nil "]"]]})))))
    (testing "the words that differ in a line marked"
      (is (= [[:mark "2"] [:mark "3"]] (filter #(and (vector? %) (= :mark (first %))) (parts s)))))
    (testing "a picture before and after; of others how big they are"
      (is (= ["data:image/png;base64,AQ==" "data:image/png;base64,Ag=="] (keep #(when (map? %) (:src %)) (parts s))))
      (is (str/includes? (text s) "Not text: 1 B → 2 B")))
    (testing "one added or removed is folded, and can be opened; one changed the other way"
      (is (not (str/includes? (text s) "1+new")))
      (is (= ["1+new"] (remove (set (lines s)) (lines (fold s "n.txt")))))
      (is (= ["1-old"] (remove (set (lines s)) (lines (fold s "o.txt")))))
      (is (= [] (lines (fold s "a.json"))))
      (is (= #{["txt" "new"]} (into #{} (filter #(= "txt" (first %))) (state/to-colour (fold s "n.txt"))))))
    (testing "data: its texts are asked for, of this change and the one before"
      (let [ks [[:text "t" "b1" "deps.edn"] [:text "t" "c1" "deps.edn"]], here (reduce (fn [s [k t]] (state/arrived s k {'t t})) s (map vector ks ["{:a 1}\n" "{:a 2}\n"]))]
        (is (every? (state/needs s) ks))
        (is (not-any? (state/needs (fold s "deps.edn")) ks) "not when folded")
        (is (= ["1-{:a 1}" "1+{:a 2}"] (remove (set (lines s)) (lines here))))))))

(deftest the-rest-of-a-changed-file
  (let [text (fn [x] (str (str/join "\n" (map #(if (= 60 %) x (str "l" %)) (range 1 101))) "\n"))
        a (fn [x] {:asset/path "a.txt" :asset/content (.getBytes ^String (text x)) :asset/executable? false})
        s (-> (on {} "/p/t/c/main")
              (state/arrived [:diff "t" "c1"] {'d {:diff/change "c1" :diff/entries [{:diff/collection :assets :diff/status :changed :diff/old (a "x") :diff/new (a "y")}]}}))
        said (fn [s] (filter string? (tree-seq sequential? seq (views/page s))))
        has? (fn [s & xs] (mapv #(boolean (some #{%} (said s))) xs))]
    (is (= [true true false true] (has? s "56 lines" "37 lines" "l1" "l57")))
    (let [s (first (press s "20 more"))]
      (is (= [true false true true] (has? s "36 lines" "l36" "l37" "37 lines")) "those next to what differs come first")
      (is (= [true true false] (has? (first (press s "Show all")) "l1" "l36" "36 lines"))))))
