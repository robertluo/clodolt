(ns robertluo.clodolt.syntax
  "Syntax tree: rewrite-clj nodes with whitespace removed.

  A node is one of
    {:tag :list :children [...]}                   inner node
    {:tag :number :value \"0x10\"}                 leaf, raw text as written
    {:tag :symbol :value \"s/join\" :ns \"s\" :name \"join\"}
    {:tag :comment :value \"; why\" :trailing? true}

  Leaf tags: :symbol :keyword :string :number :char :boolean :nil :regex
  :map-qualifier. Symbols and keywords carry :name and, when qualified, :ns;
  auto-resolved keywords (::k, ::alias/k) and map qualifiers (#::{}, #::a{})
  carry :auto-resolved? true, with :ns being the alias as written.
  Optional keys are only present when they have a value."
  (:require [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p])
  (:import (rewrite_clj.node.keyword KeywordNode)
           (rewrite_clj.node.stringz StringNode)
           (rewrite_clj.node.token SymbolNode TokenNode)))

(def ^:private layout-tags #{:whitespace :newline :comma})

(defn- comment-node [rw-node trailing?]
  (cond-> {:tag :comment :value (str/trimr (n/string rw-node))}
    trailing? (assoc :trailing? true)))

(declare convert)

(defn- convert-children
  "Converts rewrite-clj children, dropping layout. A comment is trailing when it
  follows a non-comment sibling with no newline in between."
  [rw-children]
  (loop [[c & more :as cs] rw-children, prev nil, newline? false, out []]
    (if (empty? cs)
      out
      (let [tag (n/tag c)]
        (cond
          (= :newline tag) (recur more prev true out)
          (layout-tags tag) (recur more prev newline? out)
          (= :comment tag)
          (let [trailing? (and prev (not= :comment (n/tag prev)) (not newline?))]
            (recur more c false (conj out (comment-node c trailing?))))
          :else (recur more c false (conj out (convert c))))))))

(defn- with-parts
  "Adds :ns / :name / :auto-resolved? to a leaf, omitting empty parts."
  [leaf ns name auto-resolved?]
  (cond-> leaf
    name (assoc :name name)
    ns (assoc :ns ns)
    auto-resolved? (assoc :auto-resolved? true)))

(defn- token-tag [v]
  (cond (number? v) :number
        (char? v) :char
        (boolean? v) :boolean
        (nil? v) :nil
        :else (throw (ex-info "Unknown token value" {:value v :type (type v)}))))

(defn- map-qualifier-parts
  "#:a{} -> ns a; #::{} -> auto-resolved, current ns; #::a{} -> auto-resolved alias a."
  [text]
  (let [auto? (str/starts-with? text "::")
        ns (subs text (if auto? 2 1))]
    [(not-empty ns) auto?]))

(defn- leaf [rw-node]
  (let [text (n/string rw-node)
        node {:value text}]
    (condp instance? rw-node
      SymbolNode (let [sym (:value rw-node)]
                   (with-parts (assoc node :tag :symbol) (namespace sym) (name sym) false))
      KeywordNode (let [{:keys [k auto-resolved?]} rw-node]
                    (with-parts (assoc node :tag :keyword) (namespace k) (name k) auto-resolved?))
      StringNode (assoc node :tag :string)
      TokenNode (assoc node :tag (token-tag (:value rw-node)))
      (let [tag (n/tag rw-node)]
        (if (= :map-qualifier tag)
          (let [[ns auto?] (map-qualifier-parts text)]
            (with-parts (assoc node :tag tag) ns nil auto?))
          (assoc node :tag tag))))))

(defn convert
  "Converts one rewrite-clj node to a syntax tree node."
  [rw-node]
  (if (n/inner? rw-node)
    {:tag (n/tag rw-node) :children (convert-children (n/children rw-node))}
    (leaf rw-node)))

(defn parse
  "Parses source text into a vector of top-level syntax nodes."
  [source]
  (convert-children (n/children (p/parse-string-all source))))

;; ---------------------------------------------------------------------------
;; Printing: compact canonical text, layout left to the view.

(def ^:private delimiters
  {:list ["(" ")"] :vector ["[" "]"] :map ["{" "}"] :set ["#{" "}"]
   :fn ["#(" ")"]})

(def ^:private prefixes
  {:quote "'" :syntax-quote "`" :unquote "~" :unquote-splicing "~@"
   :var "#'" :deref "@" :eval "#=" :uneval "#_" :meta "^" :meta* "#^"})

(declare node->str)

(defn children->str
  "Joins nodes with single spaces. Line comments always end their line, and a
  comment that was not trailing starts on a new line."
  [nodes]
  (let [sb (StringBuilder.)]
    (doseq [[i {:keys [tag trailing?] :as node}] (map-indexed vector nodes)]
      (when (pos? i)
        (.append sb (if (and (= :comment tag) (not trailing?)) "\n" " ")))
      (.append sb (node->str node))
      (when (= :comment tag) (.append sb "\n")))
    (str sb)))

(defn node->str [{:keys [tag value children]}]
  (cond
    value value
    (delimiters tag) (let [[o c] (delimiters tag)] (str o (children->str children) c))
    (prefixes tag) (str (prefixes tag) (children->str children))
    (= :namespaced-map tag) (apply str "#" (map node->str children))
    ;; #?(...) / #?@(...) take no space; tagged literals #inst "..." need one
    (= :reader-macro tag) (let [[t & more] children
                                tname (node->str t)
                                sep (if (str/starts-with? tname "?") "" " ")]
                            (str "#" tname sep (children->str more)))
    :else (throw (ex-info "Unknown syntax node" {:tag tag}))))
