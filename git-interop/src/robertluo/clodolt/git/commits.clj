(ns robertluo.clodolt.git.commits
  "Git's commits as ours: what git prints of them, read, and which become what
  here (docs/git.md, Coming in). Pure: what reads a commit's files is given."
  (:require [clojure.string :as str]))

(defn change-id
  "The id of the change that Git commit `sha` is: its first 32 digits, each a
  letter."
  {:examples {["0123456789abcdef0123456789abcdef01234567"] "klmnopqrstuvwxyzklmnopqrstuvwxyz"}}
  [sha]
  (apply str (map #(nth "klmnopqrstuvwxyz" (Character/digit (char %) 16)) (take 32 sha))))

(defn short-sha [sha] (subs sha 0 (min 8 (count sha))))

;; ---------------------------------------------------------------------------
;; What git prints

(defn- fields [text] (str/split text #"\x00" -1))

(defn lineage
  "What `git rev-list --parents` printed: [[sha [parent]]], in its order."
  {:examples {["b a\na\n"] [["b" ["a"]] ["a" []]], [""] []}}
  [out]
  (vec (for [line (str/split-lines out) :when (seq line), :let [[sha & ps] (str/split line #" ")]] [sha (vec ps)])))

(def log-format "How `git log -z` is to print what `told` reads." "--format=%H%x00%an%x00%ae%x00%at%x00%B")

(defn told
  "What `git log -z` in `log-format` printed: [{:sha :author :date
  :description}], in its order."
  {:examples {["s\u0000Ann\u0000a@x\u00002\u0000Fix\n\nWhy\n\u0000"]
              [{:sha "s" :author {:user/name "Ann" :user/email "a@x"} :date #inst "1970-01-01T00:00:02" :description "Fix\n\nWhy"}]
              [""] []}}
  [out]
  (vec (for [[sha who email at message] (partition 5 (fields out))]
         {:sha sha :author {:user/name who :user/email email} :date (java.util.Date. (* 1000 (parse-long at)))
          :description (str/trimr message)})))

(defn- outside? [path] (some #(or (#{"" "." ".."} %) (= ".git" (str/lower-case %))) (str/split path #"/" -1)))

(defn tree
  "What `git ls-tree -r -z` printed: {path {:blob :executable?}}. Throws, as
  of what cannot be read, where there is what no project holds: a link,
  another repository."
  {:examples {["100644 blob 1\ta b.clj\u0000100755 blob 2\tbin/x\u0000"] {"a b.clj" {:blob "1" :executable? false} "bin/x" {:blob "2" :executable? true}}}}
  [out]
  (into {} (for [entry (fields out) :when (seq entry)
                 :let [[about path] (str/split entry #"\t" 2), [mode _ blob] (str/split about #" ")]]
             (if-let [what (or ({"120000" "a symbolic link" "160000" "a submodule"} mode) (when (outside? path) "no path of a project"))]
               (throw (ex-info (str path " is " what) {:type :unreadable :path path}))
               [path {:blob blob :executable? (= "100755" mode)}]))))

(defn steps
  "What makes a folder holding tree `was` hold tree `now`: {:remove [path]
  :write [[path file]]}."
  {:examples {[{"a" {:blob "1"} "b" {:blob "2"} "c" {:blob "3"}} {"a" {:blob "1"} "b" {:blob "4"} "d" {:blob "3"}}]
              {:remove ["c"] :write [["b" {:blob "4"}] ["d" {:blob "3"}]]}}}
  [was now]
  {:remove (vec (sort (remove now (keys was))))
   :write (vec (sort-by key (remove (fn [[path file]] (= file (was path))) now)))})

;; ---------------------------------------------------------------------------
;; Which become what

(defn- standing
  "The commit here that Git commit `sha` is, `at` having those that are; where
  it is none that of its first parent, and so on. Nil for what came before
  where it starts."
  [at above sha]
  (loop [sha sha] (when sha (or (at sha) (recur (first (above sha)))))))

(defn- stood-for
  "Those of `passed` that a commit with parent `sha` stands for too, nearest
  first."
  [at above passed sha]
  (->> sha (iterate #(first (above %))) (take-while #(and % (not (at %)))) (filter passed)))

(defn description
  "What commit `c` is to say of itself: Git's message, and what of Git is not
  to be seen here, `passed` {sha why} being those it stands for."
  {:examples {[{:description "Fix"} 1 {}] "Fix"
              [{:description "Fix"} 1 {"0123456789" "no end"}] "Fix\n\nStands for Git's 01234567 too, which does not read: no end"
              [{:description "M"} 3 {}] "M\n\nMerges 3 in Git; here it sits on the first two"}}
  [c parents passed]
  (str/join "\n\n" (concat [(:description c)]
                           (for [[sha why] passed] (str "Stands for Git's " (short-sha sha) " too, which does not read: " why))
                           (when (< 2 parents) [(str "Merges " parents " in Git; here it sits on the first two")]))))

(defn heads
  "What `git for-each-ref` printed of the branches: {branch sha}."
  {:examples {["1 refs/heads/main\n2 refs/heads/a/b\n"] {"main" "1" "a/b" "2"}, [""] {}}}
  [out]
  (into {} (for [line (str/split-lines out) :when (seq line), :let [[sha ref] (str/split line #" " 2)]] [(subs ref (count "refs/heads/")) sha])))

(defn followed
  "Those of `there`, {branch sha}, that a remote is for, `branches` being its
  set, or nil for all: {:there {branch sha} :left {branch why}}, the last
  those it cannot be."
  {:examples {[nil {"main" 1 "b" 2}] {:there {"main" 1 "b" 2} :left {}}
              [#{"b" "c"} {"main" 1 "b" 2}] {:there {"b" 2} :left {"c" "there is no such branch there"}}
              [#{} {"main" 1}] {:there {} :left {}}
              [nil {"main" 1 "npm/@x/y" 2}] {:there {"main" 1} :left {"npm/@x/y" "no branch here has an @ in its name"}}}}
  [branches there]
  (let [fit? #(not (str/includes? % "@")), chosen (if branches (select-keys there branches) there)]
    {:there (into {} (filter (comp fit? key)) chosen)
     :left (into {} (concat (for [b branches :when (not (there b))] [b "there is no such branch there"])
                            (for [[b] chosen :when (not (fit? b))] [b "no branch here has an @ in its name"])))}))

(defn brought
  "`commits`, as `told` has them, parents first, made ours by `read`, a
  function of one and its parents here. `at` are those that are already, {sha
  commit}, and `above` the parents of all in Git. `read` answers {:commit id},
  {:unreadable why}, or {:stop why}.

  A commit that does not read is passed over: who comes after stands for it.
  One that is on nothing here came before where it starts, and is left.
  Answers {:at :passed :stopped :unread}: `:stopped`, {sha [sha why]}, are
  those that could not be brought for no fault of their own, and who is after
  one, each with the one it was; `:unread` are the libraries that `read` said,
  as :unread, could not be told."
  [read at above commits]
  (reduce (fn [{:keys [at passed stopped] :as r} {:keys [sha] :as c}]
            (let [theirs (above sha)
                  ps (vec (take 2 (distinct (keep #(standing at above %) theirs))))
                  over (select-keys passed (mapcat #(stood-for at above passed %) theirs))
                  behind (some stopped theirs)]
              (cond
                behind (assoc-in r [:stopped sha] behind)
                (empty? ps) r
                :else
                (let [{:keys [commit unread unreadable stop]}
                      (read (assoc c :change (change-id sha) :parents ps :description (description c (count theirs) over)))]
                  (cond commit (-> r (assoc-in [:at sha] commit) (update :unread into unread))
                        unreadable (assoc-in r [:passed sha] unreadable)
                        :else (assoc-in r [:stopped sha] [sha stop]))))))
          {:at at :passed {} :stopped {} :unread (sorted-set)}
          commits))

(defn tips
  "Where the branches `there`, {branch sha}, are here, after `brought`:
  {branch commit}."
  [{:keys [at]} above there]
  (into {} (for [[b sha] there, :let [c (standing at above sha)] :when c] [b c])))

(defn failing
  "What could not be brought of the branches `there`, by branch: {:commit :why
  :since}, as it was in `before` while it is the same, or as of `now`."
  {:examples {[{:at {"a" 1} :passed {"b" "no end"}} {"main" "a" "dev" "b"} {} 9] {"dev" {:commit "b" :why "no end" :since 9}}
              [{:at {} :passed {"b" "no end"}} {"dev" "b"} {"dev" {:commit "b" :why "no end" :since 1}} 9] {"dev" {:commit "b" :why "no end" :since 1}}
              [{:at {} :stopped {"b" ["a" "torn"]}} {"dev" "b" "old" "c"} {} 9] {"dev" {:commit "a" :why "torn" :since 9}}}}
  [{:keys [passed stopped]} there before now]
  (into {} (for [[b sha] there
                 :let [[commit why] (if-let [why (get passed sha)] [sha why] (get stopped sha)), was (before b)] :when commit]
             [b (if (= [commit why] ((juxt :commit :why) was)) was {:commit commit :why why :since now})])))

(defn older
  "Those of `there` that parted before where it starts, and have nothing here:
  {branch why}."
  {:examples {[{"main" 1} {"main" "a" "old" "b" "torn" "c"} {"torn" {}}] {"old" "it parted before the commit this starts at"}}}
  [tips there failing]
  (into {} (for [[b] there :when (not (or (tips b) (failing b)))] [b "it parted before the commit this starts at"])))

(defn- asked-for "What remote `told` is, what is in the way aside." [told]
  (dissoc told :failing :away :left :rewritten))

(defn away
  "Remote `told`, not answering for `why`, as of `now` or since it has not."
  {:examples {[{:url "u"} "no" 9] {:url "u" :away {:why "no" :since 9}}
              [{:url "u" :away {:why "no" :since 1}} "no" 9] {:url "u" :away {:why "no" :since 1}}}}
  [told why now]
  (assoc told :away {:why why :since (get-in told [:away :since] now)}))

(defn seen
  "Remote `told` after a fetch: with what is in the way now, and nothing that
  was. Of `branches`, `clodolt/incoming`'s, those rewritten there are noted
  with where they were, when what is here went on from that."
  {:examples {[{:url "u" :away 1 :failing {"b" 1}} {} {} [] #{"main"} 9] {:url "u"}
              [{:url "u" :rewritten {"a" 1 "b" 2}} {"a" 3} {"c" "why"} [{:branch "main" :local :diverged :rewritten? true :was "x"} {:branch "d" :local :moved :rewritten? true :was "y"}]
               #{"main" "a" "d"} 9]
              {:url "u" :failing {"a" 3} :left {"c" "why"} :rewritten {"a" 1 "main" {:was "x" :since 9}}}}}
  [told failing left branches there now]
  (let [rewritten (into (select-keys (:rewritten told) there)
                        (for [{:keys [branch local rewritten? was]} branches :when (and rewritten? (= :diverged local))] [branch {:was was :since now}]))]
    (cond-> (asked-for told)
      (seq failing) (assoc :failing failing)
      (seq left) (assoc :left left)
      (seq rewritten) (assoc :rewritten rewritten))))

(defn due?
  "Whether a remote, told as `told`, whose branches are `there`, {branch sha},
  is to be fetched from, `was` being what was so when it last was: {:told
  :there :stopped? :at}. What did not read then does not now; what stopped it
  otherwise may be over, and is tried again after `again-ms`."
  {:examples {[nil {:url "u"} {"main" "a"} 0 10] true
              [{:told {:url "u"} :there {"main" "a"} :at 0} {:url "u" :failing {"main" {}}} {"main" "a"} 99 10] false
              [{:told {:url "u"} :there {"main" "a"} :at 0} {:url "u"} {"main" "b"} 1 10] true
              [{:told {:url "u"} :there {"main" "a"} :at 0} {:url "v"} {"main" "a"} 1 10] true
              [{:told {:url "u"} :there {"main" "a"} :at 0 :stopped? true} {:url "u"} {"main" "a"} 9 10] false
              [{:told {:url "u"} :there {"main" "a"} :at 0 :stopped? true} {:url "u"} {"main" "a"} 10 10] true}}
  [was told there now again-ms]
  (boolean (or (not= [(asked-for (:told was)) (:there was)] [(asked-for told) there])
               (and (:stopped? was) (<= again-ms (- now (:at was)))))))

(defn news?
  "Whether fetch `now` is to be told, `before` being the one before it: it
  brought something, or what could not be brought, or is left, is another."
  {:examples {[nil {:commits 0 :branches [{:local :same}] :failing {}}] false
              [nil {:commits 0 :branches [{:local :moved}] :failing {}}] true
              [nil {:commits 0 :branches [] :left {"old" "why"}}] true
              [{:failing {"main" 1}} {:commits 0 :branches [] :failing {"main" 1}}] false
              [{:failing {"main" 1}} {:commits 0 :branches [] :failing {}}] true}}
  [before {:keys [commits branches] :as now}]
  (boolean (or (pos? commits) (some (comp #{:moved} :local) branches)
               (some #(not= (get now % {}) (get before % {})) [:failing :left]))))

(defn project-of
  "What the repository at `url` is called: its owner and name."
  {:examples {["https://github.com/a/b.git"] "a/b", ["git@github.com:a/b.git"] "a/b", ["/tmp/x/y"] "x/y", ["file:///y"] "y"}}
  [url]
  (->> (str/split (str/replace url #"\.git/?$" "") #"[/:]+") (take-last 2) (remove #(or (str/blank? %) (= "file" %))) (str/join "/")))
