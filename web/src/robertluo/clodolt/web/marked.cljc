(ns robertluo.clodolt.web.marked
  "Markdown as hiccup, as much of it as people write in the message of a change
  and in a project's files: paragraphs, headings, lists, quotes, code, tables,
  emphasis, links and pictures. Anything else is shown as it was written, HTML
  too. Pure."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; In a line

(def ^:private inline-pattern
  "What comes before the first mark in a line, and what is marked: an escaped
  character, code, strong, emphasis by * or _, a link or
  a picture, one as HTML has it, a bare address. A * or _ in
  a word or next to a sign, as in ?_* or snake_case, marks nothing."
  (re-pattern (str "^(.*?)(?:"
                   "\\\\([\\\\`*_\\[\\]#<>|-])"
                   "|(?<!`)(`+)(?!`)(.+?)(?<!`)\\3(?!`)"
                   "|(?<![\\w*])\\*\\*(?=[\\w`\"'(\\[])(.+?)(?<=\\S)\\*\\*(?![\\w*])"
                   "|(?<![\\w*])\\*(?=[\\w`\"'(\\[])([^*]*[^*\\s])\\*(?![\\w*])"
                   "|(?<![^\\s(\\[\"'])_(?=[\\w`\"'(\\[])([^_]*[^_\\s])_(?![^\\s.,;:!?)\\]\"'])"
                   ;; its text may hold a picture
                   "|(!?)\\[([^\\]!]*(?:!\\[[^\\]]*\\]\\([^)\\s]*\\)[^\\]!]*|![^\\]!]*)*)\\]\\(([^\\s)]+)(?: +\"[^\"]*\")?\\)"
                   "|(<img\\s[^>]*>)"
                   "|(?<!\\w)<?(https?://[^\\s<>]*[^\\s<>.,;:!?)\\]'\"])>?"
                   ")")))

(defn- address [url & body]
  (into [:a {:href url :target "_blank" :rel "noopener noreferrer"}] body))

(defn- picture
  "A picture at `url`: what `:image` has for it; of one elsewhere, which is not
  loaded, a link."
  [{:keys [image links?]} url alt]
  (cond (re-find #"^https?://" url) (if links? (address url (if (seq alt) alt url)) [:span alt])
        image (image url alt)))

(defn- linked
  "A link to `url`: one to elsewhere, or what `:to` has for it."
  [{:keys [to links?]} url text]
  (cond (re-find #"^https?://" url) (if links? (into (address url) text) (into [:span] text))
        (and to (not (re-find #"^(?:[a-zA-Z][a-zA-Z0-9+.-]*:|//)" url)))
        (let [href (when links? (to url))] (into (if href [:a {:href href}] [:span]) text))))

(defn- attribute [tag nm] (second (re-find (re-pattern (str "\\s" nm "=[\"']([^\"']*)[\"']")) tag)))

(defn- tag-picture
  "What `tag`, a picture as HTML has it, is: as `picture`, of the size it says."
  [opts tag]
  (when-let [src (attribute tag "src")]
    (let [[_ attrs :as x] (picture opts src (or (attribute tag "alt") ""))]
      (reduce (fn [x k] (if-let [n (and (map? attrs) (:src attrs) (attribute tag (name k)))] (assoc-in x [1 k] n) x))
              x [:width :height]))))

(defn inline
  "The hiccup of line `s`, a sequence. With `:links? false`, for where a click
  means something else, a link is its text. `:to` gives where a link within the
  project leads, `:image` the hiccup of a picture in it, both nil for what is
  not there."
  {:examples {["a `b*c*` d"] ["a " [:code "b*c*"] " d"]
              ["``a ` b``"] [[:code "a ` b"]]
              ["**A** and *b*, _c d_."] [[:strong "A"] " and " [:em "b"] ", " [:em "c d"] "."]
              ["**a `b`**"] [[:strong "a " [:code "b"]]]
              ["?_?, ?_* and ?_*! a_b_c 2 * 3 * 4 *x"] ["?_?, ?_* and ?_*! a_b_c 2 * 3 * 4 *x"]
              ["\\*a\\*"] ["*" "a" "*"]
              ["<b>x</b>"] ["<b>x</b>"]
              ["[a](javascript:b)"] ["[a](javascript:b)"]
              ["see [it](https://x.y/z)." {:links? false}] ["see " [:span "it"] "."]
              ["![a](b.png) [c](d.md) <img src=\"e\">"] ["![a](b.png)" " " "[c](d.md)" " " "<img src=\"e\">"]
              ["[c `d`](d.md) [e](//f)" {:to #(str "/" %)}] [[:a {:href "/d.md"} "c " [:code "d"]] " " "[e](//f)"]
              ["[c](d.md)" {:to (constantly nil)}] [[:span "c"]]
              ["![a](b.png)<img alt='x' src='c'>" {:image vector}] [["b.png" "a"] ["c" "x"]]
              ["<img src='c' width=\"9\">" {:image (fn [u _] [:img {:src u}])}] [[:img {:src "c" :width "9"}]]
              ["[![a](https://b/c)](https://d)"] [[:a {:href "https://d" :target "_blank" :rel "noopener noreferrer"} [:span "a"]]]
              ["at https://x.y/z."] ["at " [:a {:href "https://x.y/z" :target "_blank" :rel "noopener noreferrer"} "https://x.y/z"] "."]
              [""] []}}
  ([s] (inline s {}))
  ([s {:keys [links?] :or {links? true} :as opts}]
   (loop [s s, out []]
     (if-let [[all before escaped _ code strong em em2 bang text url img bare] (re-find inline-pattern s)]
       (let [opts (assoc opts :links? links?)
             within (fn [tag x] (into [tag] (inline x opts)))
             written (subs all (count before))]
         (recur (subs s (count all))
                (cond-> out
                  (seq before) (conj before)
                  true (conj (cond escaped escaped
                                   code [:code (str/trim code)]
                                   strong (within :strong strong)
                                   (or em em2) (within :em (or em em2))
                                   img (or (tag-picture opts img) written)
                                   (seq bang) (or (picture opts url text) written)
                                   url (or (when (seq text) (linked opts url (inline text (assoc opts :links? false)))) written)
                                   (not links?) [:span bare]
                                   :else (address bare bare))))))
       (cond-> out (seq s) (conj s))))))

;; ---------------------------------------------------------------------------
;; Blocks

(defn- fence [line] (second (re-find #"^ {0,3}(`{3,}|~{3,})[^`]*$" line)))
(defn- heading [line] (when-let [[_ marks title] (re-find #"^ {0,3}(#{1,6}) +(.*?)(?: +#+)? *$" line)] [(count marks) title]))
(defn- rule? [line] (some? (re-find #"^ {0,3}(?:(?:- *){3,}|(?:\* *){3,}|(?:_ *){3,})$" line)))
(defn- item
  "The item of a list that `line` begins: [mark-and-space first-line]."
  {:examples {["- a"] ["- " "a"], [" 12. b c"] [" 12. " "b c"], ["-a"] nil, ["- "] nil, ["1.5 x"] nil}}
  [line]
  (when-not (rule? line) (some-> (re-find #"^( {0,3}(?:[-*+]|\d{1,9}[.)]) {1,4})(\S.*)$" line) rest vec)))
(defn- numbered [mark] (some-> (re-find #"\d+" mark) parse-long))
(defn- quoted [line] (second (re-find #"^ {0,3}> ?(.*)$" line)))
(defn- cells [line] (mapv str/trim (str/split (str/replace (str/trim line) #"^\||\|$" "") #"(?<!\\)\|")))
(defn- table? [[a b]]
  (boolean (and a b (str/includes? a "|") (re-find #"^ *\|?(?: *:?-+:? *\|)+ *(?::?-+:?)? *$" b) (= (count (cells a)) (count (cells b))))))

(defn- begins?
  "Whether `line` ends the paragraph before it. A number does so only where it
  is 1: a year at the start of a line is no list."
  [line]
  (or (str/blank? line) (fence line) (heading line) (quoted line) (rule? line)
      (when-let [[mark] (item line)] (contains? #{nil 1} (numbered mark)))))

(defn- item-lines
  "[lines more]: what of `lines`, after the first of an item whose text starts at
  column `n`, goes on with it, no longer indented; and what comes after it."
  [n lines]
  (let [deep? #(str/starts-with? % (apply str (repeat n " ")))]
    (loop [out [], [line & more :as lines] lines]
      (cond (nil? line) [out nil]
            (deep? line) (recur (conj out (subs line n)) more)
            (str/blank? line) (if (some-> (first (drop-while str/blank? more)) deep?) (recur (conj out "") more) [out lines])
            (or (begins? line) (item line) (some-> (peek out) str/blank?)) [out lines]
            :else (recur (conj out (str/triml line)) more)))))

(declare blocks-of)

(defn- list-of
  "[hiccup more]: the list that `lines` begin with, and what comes after it."
  [opts lines]
  (let [start (numbered (first (item (first lines))))]
    (loop [out [], lines lines]
      (let [ahead (drop-while str/blank? lines), [mark text] (some-> (first ahead) item)]
        (if (and mark (= (nil? start) (nil? (numbered mark))))
          (let [[own more] (item-lines (count mark) (rest ahead))
                [[tag & body] & others :as bs] (blocks-of opts (into [text] own))]
            ;; text alone needs no paragraph around it
            (recur (conj out (into [:li] (if (= :p tag) (concat body others) bs))) more))
          [(into (cond (nil? start) [:ul] (= 1 start) [:ol] :else [:ol {:start start}]) out) lines])))))

(defn- blocks-of [{:keys [titled coded] :or {coded (fn [_ code] [:pre.code code])} :as opts} lines]
  (loop [out [], [line & more :as lines] (seq lines)]
    (cond
      (nil? line) out
      (str/blank? line) (recur out more)
      (fence line) (let [end (re-pattern (str "^ {0,3}" (first (fence line)) "{" (count (fence line)) ",} *$"))
                         [code after] (split-with #(not (re-find end %)) more)]
                     (recur (conj out (coded (second (re-find #"^[ `~]*([^\s`~{]+)" line)) (str/join "\n" code))) (next after)))
      (str/starts-with? line "    ") (let [[code after] (split-with #(or (str/blank? %) (str/starts-with? % "    ")) lines)]
                                       (recur (conj out [:pre.code (str/trimr (str/join "\n" (map #(subs % (min 4 (count %))) code)))]) (seq after)))
      (heading line) (let [[n title] (heading line)] (recur (conj out (if titled (titled n title) (into [(if (< n 3) :h3 :h4)] (inline title opts)))) more))
      (rule? line) (recur (conj out [:hr]) more)
      (quoted line) (let [[own after] (split-with quoted lines)] (recur (conj out (into [:blockquote] (blocks-of opts (map quoted own)))) (seq after)))
      (item line) (let [[l after] (list-of opts lines)] (recur (conj out l) (seq after)))
      (table? lines) (let [[own after] (split-with #(and (str/includes? % "|") (not (str/blank? %))) (next more))
                           row (fn [tag l] (into [:tr] (map #(into [tag] (inline % opts))) (cells l)))]
                       (recur (conj out [:table.marked [:thead (row :th line)] (into [:tbody] (map #(row :td %)) own)]) (seq after)))
      :else (let [[own after] (split-with (complement begins?) more)]
              (recur (conj out (into [:p] (inline (str/join " " (map str/trim (cons line own))) opts))) (seq after))))))

(defn blocks
  "The hiccup of `text`, a block each; `opts` as `inline` has them, and `:coded`,
  that of code in a language, nil where none is said."
  {:examples {["a\nb\n\nc"] [[:p "a b"] [:p "c"]]
              ["Why:\n- a\n  b\n- `c`\n\n  d\n\nend"] [[:p "Why:"] [:ul [:li "a b"] [:li [:code "c"] [:p "d"]]] [:p "end"]]
              ["1. a\n   - b\n2. c"] [[:ol [:li "a" [:ul [:li "b"]]] [:li "c"]]]
              ["3. a\n- b"] [[:ol {:start 3} [:li "a"]] [:ul [:li "b"]]]
              ["in\n2026. A year"] [[:p "in 2026. A year"]]
              ["# A\nb\n#### C"] [[:h3 "A"] [:p "b"] [:h4 "C"]]
              ["```clojure\n(f)\n\n; *x*\n```\na"] [[:pre.code "(f)\n\n; *x*"] [:p "a"]]
              ["```\nopen"] [[:pre.code "open"]]
              ["a\n\n    (f\n      x)\n"] [[:p "a"] [:pre.code "(f\n  x)"]]
              ["> a\n> b\nc"] [[:blockquote [:p "a b"]] [:p "c"]]
              ["|a|b|\n|-|-|\n|1|`2`|"] [[:table.marked [:thead [:tr [:th "a"] [:th "b"]]] [:tbody [:tr [:td "1"] [:td [:code "2"]]]]]]
              ["---"] [[:hr]]
              [""] []}}
  ([text] (blocks text {}))
  ([text opts] (blocks-of opts (str/split-lines text))))

;; ---------------------------------------------------------------------------
;; A file

(defn anchor
  "What a link names heading `title` by, as GitHub has it."
  {:examples {["Check a `schema`, now!"] "check-a-schema-now", ["A — b_c"] "a--b_c"}}
  [title]
  (-> (str/lower-case title) (str/replace #"[!-,./:-@\[-^`{-~—–‘’“”…]" "") str/trim (str/replace #"\s" "-")))

(defn document
  "The hiccup of file `text`: as `blocks`, but a heading is of its own level,
  one down as the page has a title, and has an `:id` for a link to lead to."
  {:examples {["# A\n## B\n## B\n> ### B"] [[:h2 {:id "a"} "A"] [:h3 {:id "b"} "B"] [:h3 {:id "b-1"} "B"] [:blockquote [:h4 {:id "b"} "B"]]]}}
  ([text] (document text {}))
  ([text opts]
   (let [titled (fn [n title] (into [(nth [:h2 :h3 :h4 :h5 :h6 :h6] (dec n)) {:id (anchor title)}] (inline title opts)))]
     (first (reduce (fn [[out seen] [tag attrs :as b]]
                      (if-not (#{:h2 :h3 :h4 :h5 :h6} tag)
                        [(conj out b) seen]
                        (let [id (:id attrs), n (get seen id 0)] [(conj out (cond-> b (pos? n) (assoc-in [1 :id] (str id "-" n)))) (assoc seen id (inc n))])))
                    [[] {}] (blocks text (assoc opts :titled titled)))))))

(defn codes
  "The code in Markdown `text` that says its language, [language code] each."
  {:examples {["```clojure\n(f)\n```\n- a\n  ```sh x\n  b\n  ```\n```\nc\n```\n~~~ {.x}\nd"] [["clojure" "(f)"] ["sh" "b"]]}}
  [text]
  (vec (for [x (tree-seq coll? seq (blocks text {:coded (fn [l code] (when l [::code l code]))})) :when (and (vector? x) (= ::code (first x)))]
         (subvec x 1))))

(defn pictures
  "Where the pictures of Markdown `text` are that are not elsewhere."
  {:examples {["![a](b.png) ![](https://c) <img src=\"d.svg\"> [e](f.png)"] ["b.png" "d.svg"]}}
  [text]
  (vec (remove #(re-find #"^https?://" %)
               (keep (fn [[_ a b]] (or a b)) (re-seq #"!\[[^\]]*\]\(([^\s)]+)|<img\s[^>]*?src=[\"']([^\"']+)" text)))))

;; ---------------------------------------------------------------------------
;; The message of a change

(defn- trailers?
  "Whether `lines` are what a message ends with for tools, as Git has them."
  [lines]
  (and (every? #(re-find #"^[A-Za-z][A-Za-z-]*: \S" %) lines) (boolean (some #(re-find #"^[A-Za-z]+-[A-Za-z-]+: " %) lines))))

(defn message
  "Message `text` in its parts: its first line, the `:subject`, no heading's
  mark before it; the text after it, the `:body`; and the `:trailers` it ends
  with, a line each. Nil for one that says nothing."
  {:examples {["A\n\nb\nc\n\nCo-Authored-By: D <d@e>\n"] {:subject "A" :body "b\nc" :trailers ["Co-Authored-By: D <d@e>"]}
              ["\n# A"] {:subject "A" :body "" :trailers []}
              ["A\nb"] {:subject "A" :body "b" :trailers []}
              ["A\n\nCause: b"] {:subject "A" :body "Cause: b" :trailers []}
              ["A-b: c"] {:subject "A-b: c" :body "" :trailers []}
              [" \n"] nil, [nil] nil}}
  [text]
  (when-not (str/blank? text)
    (let [[subject & more] (drop-while str/blank? (str/split-lines text))
          more (reverse (drop-while str/blank? (reverse more)))
          end (reverse (take-while (complement str/blank?) (reverse more)))
          tools? (and (seq end) (trailers? end))]
      {:subject (or (second (heading subject)) (str/trim subject))
       :body (str/replace (str/trimr (str/join "\n" (cond->> more tools? (drop-last (count end))))) #"^(?:[ \t]*\n)+" "")
       :trailers (if tools? (vec end) [])})))
