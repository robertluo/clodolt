(ns robertluo.clodolt.markdown
  "Markdown files as pages of sections: a format (docs/formats.md, section 7). Pure, and
  no more of Markdown than headings and fences."
  (:refer-clojure :exclude [format])
  (:require [clojure.string :as str]))

(defn- fence
  "The fence that `line` opens, or that it closes where `open` is one: the characters
  after which the next line is in the block, nil when it is in none."
  {:examples {[nil "```clojure\n"] "```", [nil "  ~~~~\n"] "~~~~", [nil "a ```\n"] nil, [nil "``` a `b`\n"] nil
              ["```" "```\n"] nil, ["```" "`````  "] nil, ["```" "``` x\n"] "```", ["````" "```\n"] "````", ["```" "~~~\n"] "```", ["```" "text\n"] "```"}}
  [open line]
  (let [[_ mark more] (re-find #"^ {0,3}(`{3,}|~{3,})([^\n]*)" line)]
    (if open
      (when-not (and mark (str/blank? more) (= (first mark) (first open)) (<= (count open) (count mark))) open)
      (when-not (and mark (str/starts-with? mark "`") (str/includes? more "`")) mark))))

(defn- heading
  "What `line` is the heading of: a section with no text yet, or, where the line ends, an
  empty one. Nil for any other line, a heading written in another way among them."
  {:examples {["# A\n"] {:section/level 1 :section/title "A" :section/text ""}
              ["### On `f` #x"] {:section/level 3 :section/title "On `f` #x"}
              ["## C#\n"] {:section/level 2 :section/title "C#" :section/text ""}
              ["## A ##\n"] nil, ["##  A\n"] nil, ["## A \n"] nil, ["#A\n"] nil, [" # A\n"] nil, ["#\n"] nil, ["####### A\n"] nil, ["A\n"] nil, ["# A\r\n"] nil}}
  [line]
  (let [[_ marks title end] (re-matches #"(#{1,6}) (\S(?:.*\S)?)(\n?)" line)]
    (when (and marks (not (re-find #"(^| )#+$" title)))
      (cond-> {:section/level (count marks) :section/title title}
        (seq end) (assoc :section/text "")))))

(defn read-text
  "The sections of a Markdown file holding `text`, in order, a level 0 being what stands
  before the first heading; `write-text` of them is that text. Nil for one it leaves
  alone: a block in it is not closed, and would take in what comes to stand after it."
  {:examples {["Hi\n\n# A\na\n## B\n"] [{:section/level 0 :section/text "Hi\n\n"} {:section/level 1 :section/title "A" :section/text "a\n"}
                                          {:section/level 2 :section/title "B" :section/text ""}]
              ["# A\n```\n# b\n```\n# C"] [{:section/level 1 :section/title "A" :section/text "```\n# b\n```\n"} {:section/level 1 :section/title "C"}]
              [""] [], ["```\n"] nil}}
  [text]
  (let [[sections open]
        (reduce (fn [[sections open] line]
                  (let [now (fence open line), h (when-not (or open now) (heading line))]
                    [(cond h (conj sections [h])
                           (empty? sections) [[{:section/level 0 :section/text ""} line]]
                           :else (update sections (dec (count sections)) conj line))
                     now]))
                [[] nil] (re-seq #"[^\n]*\n|[^\n]+$" text))]
    (when-not open
      (mapv (fn [[s & lines]] (cond-> s lines (assoc :section/text (apply str lines)))) sections))))

(defn write-text
  "The text of a file of `sections`: each on lines of its own."
  {:examples {[[{:section/level 0 :section/text "Hi"} {:section/level 2 :section/title "B"} {:section/level 1 :section/title "C" :section/text "c"}]] "Hi\n## B\n# C\nc"
              [[]] ""}}
  [sections]
  (let [one (fn [{:section/keys [level title text]}]
              (str (when (pos? level) (str (apply str (repeat level "#")) " " title (when text "\n"))) text))
        ended (fn [s] (cond-> s (not (or (= "" s) (str/ends-with? s "\n"))) (str "\n")))
        texts (map one sections)]
    (apply str (concat (map ended (butlast texts)) (take-last 1 texts)))))

(def format
  "Markdown, as core takes a format: one of `:pages` is a file, known by its path, and
  has its sections in order. A section edited in the file is known by what it has in
  common with one that was there, tried in the order of `:format/alike`."
  {:format/name :markdown
   :format/kinds {:pages {:page/path {:type :string :required? true}
                          :page/sections {:type [:ref :section/id] :many? true :ordered? true}}
                  :sections {:section/level {:type :int :required? true}
                             :section/title {:type :text}
                             :section/text {:type :text}}}
   :format/file {:kind :pages :path :page/path :parts :page/sections}
   :format/comment ["<!-- " " -->"]
   :format/alike [[:section/title] [:section/text]]
   :format/read read-text
   :format/write write-text})
