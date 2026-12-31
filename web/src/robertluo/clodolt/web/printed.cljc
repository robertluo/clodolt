(ns robertluo.clodolt.web.printed
  "A value that is big, in parts to be opened one at a time: a long text is
  known by its first line, and one that is data printed by what that holds, as
  is a text within it. Taken as text with a structure, never read. Pure."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.compared :as compared]
            [robertluo.clodolt.web.own :as own]))

(def ^:private a-line "What is no longer than this is shown, whatever it is." 120)
(def ^:private a-page "What is written, not printed, is shown up to this." 2000)

(defn- unquoted
  "What the literal of a string, `leaf`, says; nil for any other."
  {:examples {["\"a\\n\\\"b\\\" \\\\\""] "a\n\"b\" \\", [":a"] nil, ["\""] nil}}
  [leaf]
  (when (and (< 1 (count leaf)) (str/starts-with? leaf "\"") (str/ends-with? leaf "\""))
    (str/replace (subs leaf 1 (dec (count leaf))) #"\\([\s\S])"
                 (fn [[_ c]] (get {"n" "\n" "t" "\t" "r" "\r"} c c)))))

(defn- brief
  "Node `x` by what it holds: a map by its keys, all else by how many."
  {:examples {[{:kind :map :open "{" :close "}" :items [[":a" "1"] [":b" "2"]]}] "{:a :b}"
              [{:kind :map :open "#m.P{" :close "}" :items (mapv (fn [i] [(str i) "x"]) (range 10))}] "#m.P{0 1 2 3 4 5 6 7 and 2 more}"
              [{:kind :seq :open "[" :close "]" :items ["1" "2"]}] "[2 items]"}}
  [{:keys [kind open close items]}]
  (let [[keys more] (split-at 8 (map (comp compared/flat first) (when (= :map kind) items)))]
    (str open
         (if (= :map kind) (str (str/join " " keys) (when (seq more) (str " and " (count more) " more"))) (str (count items) (if (next items) " items" " item")))
         close)))

(defn- of-node [{:keys [kind items] :as x}]
  (let [line (compared/flat x)]
    (if (<= (count line) a-line)
      {:code line}
      {:brief (brief x) :items (if (= :map kind) (mapv (fn [[k v]] [(compared/flat k) v]) items) (vec (map-indexed (fn [i v] [(str (inc i)) v]) items)))})))

(declare of-part)

(defn of-data
  "As `of-text`, of a value that is data."
  {:examples {[{:a 1}] {:code "{:a 1}"}, ["b"] {:text "b"}, [nil] {:code "nil"}}}
  [v]
  (let [text (binding [*print-length* nil, *print-level* nil, *print-namespace-maps* false] (pr-str v))]
    (of-part (or (compared/node text) text))))

(defn of-text
  "Text `text` as it is to be shown: {:text s}; {:code s} of code; or what is
  folded, {:brief s} with the `:text` or, of data printed, its `:items`,
  [[label part]], each for `of-part`."
  {:examples {["Short"] {:text "Short"}, ["{:a 1}"] {:text "{:a 1}"}}}
  [text]
  (if (<= (count text) a-line)
    {:text text}
    (let [{:keys [open] :as x} (compared/node text)]
      (cond (and open (not (str/ends-with? open "("))) (of-node x)
            (<= (count text) a-page) {(if open :code :text) text}
            :else {:brief (str (own/first-line text) " …") :text text}))))

(defn of-part
  "As `of-text`, of part `x` of a value printed."
  {:examples {[":a"] {:code ":a"}, ["\"b\\nc\""] {:text "b\nc"}, [{:kind :set :open "#{" :close "}" :items ["1"]}] {:code "#{1}"}}}
  [x]
  (cond (map? x) (of-node x)
        (unquoted x) (of-text (unquoted x))
        :else {:code x}))
