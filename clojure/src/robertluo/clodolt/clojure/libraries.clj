(ns robertluo.clodolt.clojure.libraries
  "Which libraries a project's code uses: what to ask for their classpaths, and which
  of what is there to look into. Pure; `robertluo.clodolt.project` asks and looks."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(defn- command [aliases] (cond-> ["clojure" "-Spath"] (seq aliases) (conj (str "-A" (str/join (sort aliases))))))

(defn- replacing? [alias] (boolean (or (:replace-deps alias) (:deps alias))))

(defn classpath-command
  "What tells the classpath of a project whose deps.edn says `deps`: with the
  aliases that add paths or dependencies, not those replacing the project's own."
  {:examples {[{}] ["clojure" "-Spath"]
              [{:aliases {:test {:extra-paths ["test"]} :build {:deps {"b" {}} :extra-paths ["x"]}}}] ["clojure" "-Spath" "-A:test"]}}
  [deps]
  (command (for [[k a] (:aliases deps)
                 :when (and (map? a) (or (:extra-paths a) (:extra-deps a))
                            (not (or (:replace-paths a) (replacing? a)))
                            (every? string? (:extra-paths a)))]
             k)))

(defn asks
  "What tells the classpaths that the code of `sources`, {:path :text}, runs on, one of
  each part of the project with a deps.edn, and one more of each alias there that
  replaces its dependencies: [{:dir :command :own?}], `:dir` nil for the project's own,
  which the one that is `:own?` tells of."
  {:examples {[[{:path "deps.edn" :text "{}"} {:path "src/a.clj" :text "(ns a)"}]] [{:dir nil :command ["clojure" "-Spath"] :own? true}]
              [[{:path "b/deps.edn" :text "{:deps {x/y #z 1} :aliases {:build {:deps {t/t {}}} :old {:replace-deps {u/u {}}} :run {:main-opts []}}}"}]]
              [{:dir "b" :command ["clojure" "-Spath"] :own? false} {:dir "b" :command ["clojure" "-Spath" "-A:build"] :own? false}
               {:dir "b" :command ["clojure" "-Spath" "-A:old"] :own? false}]
              ;; it says nothing of libraries
              [[{:path "test/x/deps.edn" :text "{:paths [\"src\"]}"} {:path "x/no-deps.edn" :text "{:deps {a/b {}}}"}]] []}}
  [sources]
  (vec (for [{:keys [path text]} (sort-by :path sources)
             :let [[_ dir] (re-matches #"(?:(.+)/)?deps\.edn" path)] :when (re-find #"(?:^|/)deps\.edn$" path)
             :let [deps (edn/read-string {:default tagged-literal} text), deps (when (map? deps) deps)]
             command (cond->> (for [[k a] (sort-by (comp str key) (:aliases deps)) :when (and (map? a) (replacing? a))] (command [k]))
                       (or (nil? dir) (:deps deps) (some :extra-deps (filter map? (vals (:aliases deps))))) (cons (classpath-command deps)))]
         {:dir dir :command command :own? (and (nil? dir) (= command (classpath-command deps)))})))

(defn words
  "What is said in `texts` that may be a namespace, or the start or end of one."
  {:examples {[["(ns a.b (:require [c.d :as e] [f [g]])) ; h/i 'j.k/l"]] #{"ns" "a.b" ":require" "c.d" ":as" "e" "f" "g" "h" "j.k"}}}
  [texts]
  (into #{} (comp (mapcat #(re-seq #"[^\s\[\](){}\"'`~@^#;,/]+(?:/[^\s\[\](){}\"'`~@^#;,]*)?" %)) (map #(first (str/split % #"/")))) texts))

(defn- space-at
  "The namespace that the file at `path` in a jar is for, or nil."
  {:examples {["a/b_c.cljs"] "a.b-c", ["a/b.class"] nil, ["META-INF/a.clj"] "META-INF.a"}}
  [path]
  (when-let [[_ stem] (re-matches #"(.+)\.clj[cs]?" path)] (-> stem (str/replace "/" ".") (str/replace "_" "-"))))

(defn used?
  "Whether code that says `words` may name a namespace of the jar with files `paths`:
  it says its name, or, as in a prefix list, the two parts of it."
  {:examples {[#{"a.b"} ["a/b.clj"]] true, [#{"a.b"} ["a/c.clj" "a/b.class"]] false, [#{"a" "b.c"} ["a/b/c.cljc"]] true, [#{"a" "c"} ["a/b/c.clj"]] false}}
  [words paths]
  (boolean (some (fn [nm]
                   (or (words nm)
                       (some (fn [i] (and (words (subs nm 0 i)) (words (subs nm (inc i))))) (keep-indexed (fn [i c] (when (= \. c) i)) nm))))
                 (keep space-at paths))))

(defn answered
  "What `answers`, asks each with its {:exit :out :err}, say: {:entries [[dir entry]]
  :unread [text]}. Refused when the project's own could not be told."
  {:examples {[[{:dir "b" :command ["c" "-A:x"] :exit 0 :out "src:/m/a.jar\n"} {:dir "b" :command ["c"] :exit 1 :err "Error\nmore"} {:dir nil :command ["c" "-A:y"] :exit 1 :err ""}] ":"]
              {:entries [["b" "src"] ["b" "/m/a.jar"]] :unread ["b/deps.edn (c): Error" "deps.edn (c -A:y): "]}}}
  [answers separator]
  (let [{read true failed false} (group-by (comp zero? :exit) answers)]
    (when-let [{:keys [err exit]} (first (filter :own? failed))]
      (throw (ex-info (str "clojure -Spath failed: " err) {:exit exit})))
    {:entries (vec (distinct (for [{:keys [dir out]} read, entry (str/split (str/trim out) (re-pattern separator)) :when (seq entry)] [dir entry])))
     :unread (vec (for [{:keys [dir command err]} failed]
                    (str (when dir (str dir "/")) "deps.edn (" (str/join " " command) "): " (first (str/split-lines (str err))))))}))
