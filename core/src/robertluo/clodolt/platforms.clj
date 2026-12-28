(ns robertluo.clodolt.platforms
  "Which platforms a project is for, kept with its code (docs/platform-tests.md).
  In a graph, under :platforms, by name (no key when none is declared, which is
  the JVM alone):

    {:name :clj|:cljs|:bb :in #{\"web\"}}

  `:in`, which it may have, are the directories whose code the platform is for;
  without it, it is for all. In a directory they are the file at `path`."
  (:require [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]))

(def path "Where the platforms are in a directory." "clodolt/platforms.edn")

(def names "The platforms there are, in the order they are told." [:clj :cljs :bb])

(defn- refuse [type & s] (throw (ex-info (apply str s) {:type type})))

(defn with-platforms
  "Graph `g` for `platforms`, by name, and no key for none."
  [g platforms]
  (if (seq platforms) (assoc g :platforms platforms) (dissoc g :platforms)))

(defn listed
  "The platforms declared in graph `g`, in order."
  [g]
  (keep #(get-in g [:platforms %]) names))

(defn- place-in
  "Which of its directories the file at `path` is in, the innermost, as {:directory},
  or {} where the platform is for all code; nil when it is not for that."
  {:examples '{[{:name :clj} "a.clj"] {}
               [{:name :clj :in #{"web" "b"}} "web/a.clj"] {:directory "web"}
               [{:name :clj :in #{"web" "web/in"}} "web/in/a.clj"] {:directory "web/in"}
               [{:name :clj :in #{"web"}} "website/a.clj"] nil
               [{:name :clj :in #{"web"}} "a/web/a.clj"] nil}}
  [{:keys [in]} path]
  (if (empty? in)
    {}
    (when-let [dirs (seq (filter #(str/starts-with? path (str % "/")) in))] {:directory (last (sort-by count dirs))})))

(defn running
  "Where what is in the file at `path` of graph `g` runs, `on` being the platforms
  that read it: those of them that the project is for, [{:name :directory}], with the
  directory it says so of. It is for the JVM when it says nothing."
  [g path on]
  (for [{:keys [name] :as p} (or (seq (listed g)) [{:name :clj}])
        :let [place (place-in p path)]
        :when (and (some #{name} on) place)]
    (assoc place :name name)))

(defn made
  "Platform `name` for the code in directories `in`, checked. That they are in a
  project is for `robertluo.clodolt.things/check` to say."
  {:examples '{[:clj nil] {:name :clj}
               [:clj []] {:name :clj}
               [:cljs ["web/" "web" "a/b"]] {:name :cljs :in #{"web" "a/b"}}}}
  [name in]
  (when-not (some #{name} names) (refuse :invalid-mutation "No platform " (pr-str name) ": there are " (str/join ", " names)))
  (cond-> {:name name}
    (seq in) (assoc :in (into #{} (map #(str/replace % #"/$" "")) in))))

;; ---------------------------------------------------------------------------
;; Writing one

(defn put
  "Graph `g` with platform `name` declared, or changed, as `v` says, attributes of
  the API. Without `:platform/in`, or with none in it, it is for all code."
  [g name {:platform/keys [in] :as v}]
  (assoc-in g [:platforms name] (made name (if (contains? v :platform/in) in (get-in g [:platforms name :in])))))

(defn create [g name v]
  (when (get-in g [:platforms name]) (refuse :invalid-mutation "Platform " name " is declared"))
  (put g name v))

(defn change [g name v]
  (when-not (get-in g [:platforms name]) (refuse :not-found "Platform " name " is not declared"))
  (put g name v))

(defn delete [g name]
  (when-not (get-in g [:platforms name]) (refuse :not-found "Platform " name " is not declared"))
  (with-platforms g (dissoc (:platforms g) name)))

;; ---------------------------------------------------------------------------
;; Merging

(defn- merged-one
  "A platform of a merge, nil for none. Whatever leaves more code for it wins:
  what is for a platform by mistake is seen, what is left out is not."
  {:examples '{[nil nil {:name :bb}] {:name :bb}
               [{:name :bb} {:name :bb} nil] nil
               [{:name :bb} nil {:name :bb :in #{"a"}}] {:name :bb :in #{"a"}}
               [{:name :bb} {:name :bb :in #{"a"}} nil] {:name :bb :in #{"a"}}
               [{:name :bb} {:name :bb} {:name :bb :in #{"a"}}] {:name :bb :in #{"a"}}
               [{:name :bb :in #{"a"}} {:name :bb} {:name :bb :in #{"a" "b"}}] {:name :bb}
               [nil {:name :bb :in #{"a"}} {:name :bb :in #{"b"}}] {:name :bb :in #{"a" "b"}}
               [{:name :bb :in #{"a"}} {:name :bb :in #{"b"}} {:name :bb :in #{"a" "c"}}] {:name :bb :in #{"b" "c"}}
               [{:name :bb :in #{"a" "b"}} {:name :bb :in #{"a"}} {:name :bb :in #{"b"}}] {:name :bb :in #{"a" "b"}}}}
  [base ours theirs]
  (let [[b o t] (map :in [base ours theirs])]
    (cond
      (= ours base) theirs
      (= theirs base) ours
      (nil? ours) theirs
      (nil? theirs) ours
      (not (and o t)) (dissoc ours :in)
      :else (let [in (set/union (set/intersection o t) (set/difference o b) (set/difference t b))]
              ;; none left would be all code
              (assoc ours :in (if (seq in) in (set/union o t)))))))

(defn merged
  "The platforms of a merge, by name. There is no conflict in them."
  [base ours theirs]
  (into {} (for [n names
                 :let [p (apply merged-one (map #(get-in % [:platforms n]) [base ours theirs]))]
                 :when p]
             [n p])))

;; ---------------------------------------------------------------------------
;; In a file

(defn text
  "The file of the platforms of graph `g`, nil when none is declared."
  [g]
  (when-let [ps (seq (listed g))]
    (str ";; The platforms this project is for, kept by CloDolt with its code\n"
         ";; (docs/platform-tests.md).\n"
         "{" (str/join "\n " (for [{:keys [name in]} ps] (str name " {" (when in (str ":in " (pr-str (vec (sort in))))) "}"))) "}\n")))

(defn read-back
  "The platforms, by name, that file `text` (nil: there is none) declares."
  [text]
  (when text
    (let [bad (fn [& s] (apply refuse :invalid-mutation path ": " s))
          ps (try (edn/read-string text) (catch Exception e (bad "does not read: " (ex-message e))))]
      (when-not (map? ps) (bad "is a map from a platform to {:in [directory]}, or {}"))
      (into {} (for [[n {:keys [in] :as p}] ps]
                 (do (when-not (and (map? p) (every? #{:in} (keys p)) (or (nil? in) (and (vector? in) (every? string? in))))
                       (bad (pr-str n) " is {:in [directory]}, or {}"))
                     [n (made n in)]))))))

(defn same-text?
  "Whether files holding `a` and `b` say the same, layout and comments aside."
  [a b]
  (= (try (read-back a) (catch clojure.lang.ExceptionInfo _ nil)) (read-back b)))
