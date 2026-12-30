(ns robertluo.clodolt.web.marked
  "Markdown as hiccup, as much of it as people write in the message of a change:
  paragraphs, headings, lists, quotes, code, tables, emphasis and links. Anything
  else is shown as it was written, HTML too. Pure."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; In a line

(def ^:private inline-pattern
  "What comes before the first mark in a line, and what is marked: an escaped
  character, code, strong, emphasis by * or _, a link, a bare address. A * or _ in
  a word or next to a sign, as in ?_* or snake_case, marks nothing."
  (re-pattern (str "^(.*?)(?:"
                   "\\\\([\\\\`*_\\[\\]#<>|-])"
                   "|(?<!`)(`+)(?!`)(.+?)(?<!`)\\3(?!`)"
                   "|(?<![\\w*])\\*\\*(?=[\\w`\"'(\\[])(.+?)(?<=\\S)\\*\\*(?![\\w*])"
                   "|(?<![\\w*])\\*(?=[\\w`\"'(\\[])([^*]*[^*\\s])\\*(?![\\w*])"
                   "|(?<![^\\s(\\[\"'])_(?=[\\w`\"'(\\[])([^_]*[^_\\s])_(?![^\\s.,;:!?)\\]\"'])"
                   "|\\[([^\\]]+)\\]\\((https?://[^\\s)]+)\\)"
                   "|(?<!\\w)<?(https?://[^\\s<>]*[^\\s<>.,;:!?)\\]'\"])>?"
                   ")")))

(defn- address [url & body]
  (into [:a {:href url :target "_blank" :rel "noopener noreferrer"}] body))

(defn inline
  "The hiccup of line `s`, a sequence. With `:links? false`, for where a click means
  something else, a link is its text."
  {:examples {["a `b*c*` d"] ["a " [:code "b*c*"] " d"]
              ["``a ` b``"] [[:code "a ` b"]]
              ["**A** and *b*, _c d_."] [[:strong "A"] " and " [:em "b"] ", " [:em "c d"] "."]
              ["**a `b`**"] [[:strong "a " [:code "b"]]]
              ["?_?, ?_* and ?_*! a_b_c 2 * 3 * 4 *x"] ["?_?, ?_* and ?_*! a_b_c 2 * 3 * 4 *x"]
              ["\\*a\\*"] ["*" "a" "*"]
              ["<b>x</b>"] ["<b>x</b>"]
              ["[a](javascript:b)"] ["[a](javascript:b)"]
              ["see [it](https://x.y/z)." {:links? false}] ["see " [:span "it"] "."]
              ["at https://x.y/z."] ["at " [:a {:href "https://x.y/z" :target "_blank" :rel "noopener noreferrer"} "https://x.y/z"] "."]
              [""] []}}
  ([s] (inline s {}))
  ([s {:keys [links?] :or {links? true} :as opts}]
   (loop [s s, out []]
     (if-let [[all before escaped _ code strong em em2 text url bare] (re-find inline-pattern s)]
       (let [within (fn [tag x] (into [tag] (inline x opts)))]
         (recur (subs s (count all))
                (cond-> out
                  (seq before) (conj before)
                  true (conj (cond escaped escaped
                                   code [:code (str/trim code)]
                                   strong (within :strong strong)
                                   (or em em2) (within :em (or em em2))
                                   (not links?) [:span (or text bare)]
                                   text (into (address url) (inline text {:links? false}))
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
  "Whether `line` ends the paragraph before it. A number does so only where it is
  1: a year at the start of a line is no list."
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
  [lines]
  (let [start (numbered (first (item (first lines))))]
    (loop [out [], lines lines]
      (let [ahead (drop-while str/blank? lines), [mark text] (some-> (first ahead) item)]
        (if (and mark (= (nil? start) (nil? (numbered mark))))
          (let [[own more] (item-lines (count mark) (rest ahead))
                [[tag & body] & others :as bs] (blocks-of (into [text] own))]
            ;; text alone needs no paragraph around it
            (recur (conj out (into [:li] (if (= :p tag) (concat body others) bs))) more))
          [(into (cond (nil? start) [:ul] (= 1 start) [:ol] :else [:ol {:start start}]) out) lines])))))

(defn- blocks-of [lines]
  (loop [out [], [line & more :as lines] (seq lines)]
    (cond
      (nil? line) out
      (str/blank? line) (recur out more)
      (fence line) (let [end (re-pattern (str "^ {0,3}" (first (fence line)) "{" (count (fence line)) ",} *$"))
                         [code after] (split-with #(not (re-find end %)) more)]
                     (recur (conj out [:pre.code (str/join "\n" code)]) (next after)))
      (str/starts-with? line "    ") (let [[code after] (split-with #(or (str/blank? %) (str/starts-with? % "    ")) lines)]
                                       (recur (conj out [:pre.code (str/trimr (str/join "\n" (map #(subs % (min 4 (count %))) code)))]) (seq after)))
      (heading line) (let [[n title] (heading line)] (recur (conj out (into [(if (< n 3) :h3 :h4)] (inline title))) more))
      (rule? line) (recur (conj out [:hr]) more)
      (quoted line) (let [[own after] (split-with quoted lines)] (recur (conj out (into [:blockquote] (blocks-of (map quoted own)))) (seq after)))
      (item line) (let [[l after] (list-of lines)] (recur (conj out l) (seq after)))
      (table? lines) (let [[own after] (split-with #(and (str/includes? % "|") (not (str/blank? %))) (next more))
                           row (fn [tag l] (into [:tr] (map #(into [tag] (inline %))) (cells l)))]
                       (recur (conj out [:table.marked [:thead (row :th line)] (into [:tbody] (map #(row :td %)) own)]) (seq after)))
      :else (let [[own after] (split-with (complement begins?) more)]
              (recur (conj out (into [:p] (inline (str/join " " (map str/trim (cons line own)))))) (seq after))))))

(defn blocks
  "The hiccup of `text`, a block each."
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
  [text]
  (blocks-of (str/split-lines text)))

;; ---------------------------------------------------------------------------
;; The message of a change

(defn- trailers?
  "Whether `lines` are what a message ends with for tools, as Git has them."
  [lines]
  (and (every? #(re-find #"^[A-Za-z][A-Za-z-]*: \S" %) lines) (boolean (some #(re-find #"^[A-Za-z]+-[A-Za-z-]+: " %) lines))))

(defn message
  "Message `text` in its parts: its first line, the `:subject`, no heading's mark
  before it; the text after it, the `:body`; and the `:trailers` it ends with, a
  line each. Nil for one that says nothing."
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
