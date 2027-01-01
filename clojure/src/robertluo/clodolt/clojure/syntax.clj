(ns robertluo.clodolt.clojure.syntax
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
  Optional keys are only present when they have a value.

  What takes a fixed number of forms ('x, #_x, ^m x, #tag x) has just those as
  children: a comment or a discarded form written inside it stands before it.
  So #_#_ a b is #_a #_b, which reads the same.

  Every parsed node carries its source position as metadata ({:row :col}),
  which equality ignores."
  (:require [clojure.string :as str]
            [rewrite-clj.node :as n]
            [rewrite-clj.parser :as p])
  (:import (rewrite_clj.node.keyword KeywordNode)
           (rewrite_clj.node.stringz StringNode)
           (rewrite_clj.node.token SymbolNode TokenNode)))

(def ^:private layout-tags #{:whitespace :newline :comma})

(defn- positioned
  "Carries the source position of `rw-node` over to `node`, as metadata."
  [node rw-node]
  (with-meta node (select-keys (meta rw-node) [:row :col :end-row :end-col])))

(defn position
  "The source position of a parsed node, [row col], or nil."
  [node]
  (let [{:keys [row col]} (meta node)]
    (when (and row col) [row col])))

(defn- comment-node [rw-node trailing?]
  (positioned (cond-> {:tag :comment :value (str/trimr (n/string rw-node))}
                trailing? (assoc :trailing? true))
              rw-node))

(declare convert)

(def ^:private fixed-tags
  "Tags of nodes that take a fixed number of forms."
  #{:quote :syntax-quote :unquote :unquote-splicing :var :deref :eval :uneval
    :meta :meta* :reader-macro})

(defn- raise-asides
  "Node `node` as the nodes to put in its place: the comments and discarded
  forms among its children, where it takes a fixed number of them, and it."
  [{:keys [tag children] :as node}]
  (if (fixed-tags tag)
    (let [aside? (comp #{:comment :uneval} :tag)]
      (-> (mapv #(dissoc % :trailing?) (filter aside? children))
          (conj (assoc node :children (vec (remove aside? children))))))
    [node]))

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
          :else (recur more c false (into out (raise-asides (convert c)))))))))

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
  (positioned (if (n/inner? rw-node)
                {:tag (n/tag rw-node) :children (convert-children (n/children rw-node))}
                (leaf rw-node))
              rw-node))

(defn code-children
  "Children that are code, not comments."
  [node]
  (remove #(= :comment (:tag %)) (:children node)))

(def threaders
  "Heads that put what they thread first in the calls they hold."
  (into #{} (for [c ["clojure.core" "cljs.core"], n ["->" "some->" "cond->" "doto"]] (str c "/" n))))

(defn case-tests
  "The nodes among `children`, those of a call whose head names `head`, that are the
  tests of a case, data and no code: `a` and `(b c)` of `(case x a 1 (b c) 2 default)`.
  `threaded?`: x is not there, it is threaded in. What `#?@` splices in is no test."
  [head threaded? children]
  (when (contains? #{"clojure.core/case" "cljs.core/case"} head)
    (->> (code-children {:children children})
         (remove #(or (= :uneval (:tag %)) (and (= :reader-macro (:tag %)) (= "?@" (:value (first (:children %)))))))
         (drop (if threaded? 1 2))
         (partition 2)
         (map first))))

(defn strip-meta
  "The node a metadata form is attached to: `^:private x` gives x."
  [node]
  (if (#{:meta :meta*} (:tag node))
    (recur (last (code-children node)))
    node))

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
  comment that was not trailing starts on a new line. `hook` as in `node->str`."
  ([nodes] (children->str nodes nil))
  ([nodes hook]
   (let [sb (StringBuilder.)]
     (doseq [[i {:keys [tag trailing?] :as node}] (map-indexed vector nodes)]
       (when (pos? i)
         (.append sb (if (and (= :comment tag) (not trailing?)) "\n" " ")))
       (.append sb (node->str node hook))
       (when (= :comment tag) (.append sb "\n")))
     (str sb))))

(defn node->str
  "Prints a node compactly. `hook`, when given, is asked first for every node
  and prints it when it answers a string: that is how a view prints the nodes
  whose text comes from elsewhere, such as edges into a graph."
  ([node] (node->str node nil))
  ([{:keys [tag value children] :as node} hook]
   (let [kids #(children->str % hook)]
     (or (when hook (hook node))
         (cond
           value value
           (delimiters tag) (let [[o c] (delimiters tag)] (str o (kids children) c))
           (prefixes tag) (str (prefixes tag) (kids children))
           (= :namespaced-map tag) (apply str "#" (map #(node->str % hook) children))
           ;; #?(...) / #?@(...) take no space; tagged literals #inst "..." need one
           (= :reader-macro tag) (let [[t & more] children
                                       tname (node->str t hook)
                                       sep (if (str/starts-with? tname "?") "" " ")]
                                   (str "#" tname sep (kids more)))
           :else (throw (ex-info "Unknown syntax node" {:tag tag})))))))
