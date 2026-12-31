(ns robertluo.clodolt.web.colours
  "Texts by the syntax of their language, as highlight.js has it: which language
  one is in, and what it says of one, read. Pure; `web.core` asks it."
  (:require [clojure.string :as str]))

(def most "How many characters a text may have to be coloured." 200000)

(def ^:private by-name
  {"dockerfile" "dockerfile" "makefile" "makefile" ".envrc" "bash" ".bashrc" "bash"
   "devenv.lock" "json" "flake.lock" "json"})

(def ^:private by-ending {"cljc" "clojure" "cljs" "clojure" "bb" "clojure" "htm" "xml" "markdown" "markdown"})

(defn language
  "The language of the file at `path`, by its name: what highlight.js may know."
  {:examples {["a/b.TS"] "ts", ["x/Dockerfile"] "dockerfile", ["a.cljc"] "clojure", ["LICENSE"] nil, [".gitignore"] nil}}
  [path]
  (let [n (str/lower-case (last (str/split path #"/")))
        [_ ending] (re-find #"[^.]\.([^.]+)$" n)]
    (or (by-name n) (by-ending ending) ending)))

(defn colourable
  "What is asked of `text` in `language`, [language text]; nil where that is nothing."
  {:examples {["ts" "a"] ["ts" "a"], [nil "a"] nil, ["ts" nil] nil, ["ts" ""] nil}}
  [language text]
  (when (and language (seq text) (<= (count text) most)) [language text]))

(defn- written [s]
  (if (str/includes? s "&")
    (str/replace s #"&(?:amp|lt|gt|quot|#x27);" {"&amp;" "&" "&lt;" "<" "&gt;" ">" "&quot;" "\"" "&#x27;" "'"})
    s))

(defn parts
  "What the `html` of highlight.js says, as [class text], in order: the class of the
  innermost that holds the text, nil for none."
  {:examples {["a &lt; <span class=\"hljs-string\">&quot;b<span class=\"hljs-subst\">c</span>&#x27;</span>\n"]
              [[nil "a < "] ["c-string" "\"b"] ["c-subst" "c"] ["c-string" "'"] [nil "\n"]]
              ["<span class=\"hljs-title function_\">f</span>"] [["c-title" "f"]]
              [""] []}}
  [html]
  (loop [out (transient []), within (), more (re-seq #"<span class=\"([^\"]*)\">|</span>|[^<]+" html)]
    (if-let [[all cls] (first more)]
      (cond cls (recur out (conj within (str "c-" (str/replace (first (str/split cls #" ")) "hljs-" ""))) (next more))
            (= "</span>" all) (recur out (rest within) (next more))
            :else (recur (conj! out [(first within) (written all)]) within (next more)))
      (persistent! out))))

(defn by-line
  "`parts` a line of the text each, as many as it has."
  {:examples {[[[nil "a "] ["c-x" "b\n\nc"] [nil "\n"]]] [[[nil "a "] ["c-x" "b"]] [] [["c-x" "c"]] []], [nil] nil}}
  [parts]
  (when (seq parts)
    (reduce (fn [out [c t]]
              (let [[x & more] (str/split t #"\r?\n" -1), of #(if (seq %) [[c %]] [])]
                (into (update out (dec (count out)) into (of x)) (map of) more)))
            [[]] parts)))

(defn with-words
  "The `parts` of a line, or its `text` where there are none, cut where a word that
  changed begins or ends, by `words` (`diff/words`): [class text changed?] each."
  {:examples {["a: 12;" [["c-x" "a"] [nil ": "] ["c-n" "12"] [nil ";"]] [[false "a: 1"] [true "2;"]]]
              [["c-x" "a" false] [nil ": " false] ["c-n" "1" false] ["c-n" "2" true] [nil ";" true]]
              ["ab" nil [[true "a"] [false "b"]]] [[nil "a" true] [nil "b" false]]}}
  [text parts words]
  (loop [[[c t] & ps :as parts] (if (seq parts) (seq parts) [[nil text]]), [[new? w] & ws] (seq words), out []]
    (cond
      (or (nil? parts) (nil? t)) out
      (nil? w) (into out (map #(conj % false)) parts)
      :else (let [n (min (count t) (count w))]
              (recur (if (= n (count t)) ps (cons [c (subs t n)] ps))
                     (if (= n (count w)) ws (cons [new? (subs w n)] ws))
                     (cond-> out (pos? n) (conj [c (subs t 0 n) new?])))))))

(defn shown
  "Text `text` as hiccup, by its `parts`, where they are known; one that changed
  is marked."
  {:examples {["ab" nil] ["ab"], ["ab" [[nil "a"] ["c-x" "b"]]] ["a" [:span {:class "c-x"} "b"]]
              ["ab" [[nil "a" true] ["c-x" "b" true]]] [[:mark "a"] [:mark {:class "c-x"} "b"]]}}
  [text parts]
  (if (seq parts) (for [[c t new?] parts] (cond c [(if new? :mark :span) {:class c} t] new? [:mark t] :else t)) (list text)))
