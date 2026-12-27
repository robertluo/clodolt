(ns robertluo.clodolt.changes-test
  "The logic of changes, branches and operations, on states made here. The code
  of a commit is a small map, {name text}, and merging it is this file's."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as check]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as properties]
            [robertluo.clodolt.changes :as changes])
  (:import (clojure.lang ExceptionInfo)
           (java.util Date)))

;; ---------------------------------------------------------------------------
;; A world of small maps

(defn- code-at [s c] (:snapshot (changes/commit s c)))

(defn- merge-maps
  "Three-way: what both sides changed otherwise is #{ours theirs}, a conflict."
  [base ours theirs _]
  (let [graph (into {} (for [k (distinct (mapcat keys [base ours theirs]))
                             :let [[b o t] (map k [base ours theirs])
                                   x (cond (= o t) o (= b o) t (= b t) o :else (into #{} (mapcat #(if (set? %) % [(or % "gone")])) [o t]))]
                             :when x]
                         [k x]))]
    {:graph graph :report {:conflicts (filterv set? (vals graph))}}))

(defn- change-id
  "The `n`th: kkk…, lll…; then ones that end otherwise."
  [n]
  (let [letter #(nth "klmnopqrstuvwx" (mod % 14))]
    (apply str (concat (repeat 30 (letter n)) (if (< n 14) (repeat 2 (letter n)) [(letter (quot n 14)) "z"])))))

(defn- world
  "The `env` of a test: change ids are k…, l…, m…, in turn."
  []
  (let [n (atom -1)]
    {:graph-at code-at
     :hold (fn [s _ g] [s {:snapshot g :code (pr-str (into (sorted-map) (update-vals g #(if (set? %) (sort %) %))))}])
     :merge merge-maps
     :violations (constantly [])
     :no-code "none"
     :new-change-id #(change-id (swap! n inc))
     :author {:name "ann" :email "ann@x"}
     :now (Date. 1000)
     :immutable #{"main"}}))

(def ^:private start
  "A project: `main` at a commit holding two things, on the root."
  (let [[s root] (changes/with-commit {} {:code "none" :snapshot {} :parents [] :change (apply str (repeat 32 "z"))
                                          :description "" :author "" :email "" :date (Date. 0)})
        [s main] (changes/with-commit s {:code "start" :snapshot {:f "f" :g "g"} :parents [root] :change (apply str (repeat 32 "y"))
                                         :description "Start" :author "ann" :email "" :date (Date. 1)})]
    (assoc s :heads {"main" main} :ops [{:id "00000000-init" :kind :init :heads {"main" main} :changes []}])))

(defn- does
  "State `s` after operations, each [operation & arguments]; `:logged` ones are
  in its log."
  [env s & operations]
  (reduce (fn [s [f & args]]
            (let [stepped (:state (changes/step s #(apply f env % args)))
                  [s] (changes/finished s stepped {:id (str "op-" (count (force (:ops s))) "-aaaaaa") :user "ann"})]
              s))
          s operations))

(defn- of [s change] (some #(when (= change (:change %)) %) (vals (changes/commits s))))
(defn- code [s change] (:snapshot (of s change)))
(defn- parent [s change] (:change (changes/commit s (first (:parents (of s change))))))
(defn- hidden [s] (set (filter changes/hidden? (keys (changes/heads s)))))
(defn- put-in [k v] #(assoc % k v))
(defn- undo [_ s] (changes/undo s))
(defn- restore [_ s id] (changes/restore s id))

(def ^:private k (change-id 0))
(def ^:private l (change-id 1))
(def ^:private m (change-id 2))

(defn- two-changes
  "K on main, editing :f; L on K, editing :g."
  [env]
  (does env start
        [changes/new-change ["main"] "Edit f"] [changes/amend k (put-in :f "f2") nil]
        [changes/new-change [k] "Edit g"] [changes/amend l (put-in :g "g2") nil]))

(defmacro ^:private refused [re & body] `(is (~'thrown-with-msg? ExceptionInfo ~re ~@body)))

;; ---------------------------------------------------------------------------

(deftest a-change-is-kept-by-a-hidden-branch
  (let [s (two-changes (world))]
    (is (= #{(str "clodolt/change/" l)} (hidden s)) "K is reached through L: only L needs one")
    (is (= [l k] (map :change (take 2 (changes/log s #{"main"})))))
    (is (= [false false true true] (map :immutable? (changes/log s #{"main"}))))))

(deftest amending-rebases-what-is-above
  (let [env (world)
        s (two-changes env)
        t (does (assoc env :now (Date. 9000) :author {:name "max"}) s [changes/amend k (put-in :f "f3") nil])]
    (is (= {:f "f3" :g "g2"} (code t l)))
    (is (= k (parent t l)))
    (is (not= (:commit (of s l)) (:commit (of t l))))
    (is (= (select-keys (of s l) [:author :date]) (select-keys (of t l) [:author :date])) "it stays its author's")
    (is (= s (does env s [changes/amend k identity nil])) "nothing changed is nothing done")
    (testing "where both changed the same, a conflict flows up"
      (is (= #{"g2" "g3"} (:g (code (does env s [changes/amend k (put-in :g "g3") nil]) l)))))))

(deftest describing-keeps-the-code
  (let [env (world), s (two-changes env), t (does env s [changes/describe k "Why\n"])]
    (is (= "Why" (:description (of t k))))
    (is (= (code s l) (code t l)))
    (testing "with a rebase, as one operation"
      (let [u (does env s [changes/edit l "Alone" "main"])]
        (is (= ["Alone" (:change (of s (apply str (repeat 32 "y"))))] [(:description (of u l)) (parent u l)]))
        (is (= {:f "f" :g "g2"} (code u l)))
        (is (= (inc (count (force (:ops s)))) (count (force (:ops u)))))
        (is (= (str "Describe and rebase change " (subs l 0 12)) (:description (first (force (:ops u))))))))))

(deftest abandoning
  (let [env (world), s (two-changes env), t (does env s [changes/abandon k])]
    (is (nil? (of t k)))
    (is (= {:f "f" :g "g2"} (code t l)) "what K did is gone, L's own stays"))
  (testing "a merge: both sides are kept"
    (let [env (world)
          s (does env start [changes/new-change ["main"] "K"] [changes/new-change ["main"] "L"] [changes/new-change [k l] "M"])]
      (is (= #{(str "clodolt/change/" m)} (hidden s)))
      (let [t (does env s [changes/abandon m])]
        (is (nil? (of t m)))
        (is (= #{(str "clodolt/change/" k) (str "clodolt/change/" l)} (hidden t)))))))

(deftest squashing
  (let [env (world), s (does env (two-changes env) [changes/squash l])]
    (is (nil? (of s l)))
    (is (= {:f "f2" :g "g2"} (code s k)))
    (is (= "Edit f\n\nEdit g" (:description (of s k))))))

(deftest rebasing
  (let [env (world)
        s (does env (two-changes env) [changes/new-change ["main"] "M"] [changes/amend m (put-in :h "h") nil] [changes/rebase k m])]
    (is (= [m k] [(parent s k) (parent s l)]) "what is above comes along")
    (is (= {:f "f2" :g "g2" :h "h"} (code s l)))
    (refused #"own descendant" (does env s [changes/rebase k l]))))

(deftest merging
  (let [env (world)
        s (does env start
                [changes/new-change ["main"] "K"] [changes/amend k (put-in :f "f2") nil]
                [changes/new-change ["main"] "L"] [changes/amend l (put-in :f "f3") nil])
        {:keys [result state]} (changes/new-change env s [k l] "M")]
    (is (= [#{"f2" "f3"}] (:conflicts result)))
    (is (= {:f #{"f2" "f3"} :g "g"} (code state m)))))

(deftest what-is-protected
  (let [env (world), s (two-changes env)
        main ((changes/heads s) "main")
        t (does env s [changes/set-branch "main" k])]
    (refused #"immutable" (does env s [changes/amend "main" (put-in :f "x") nil]))
    (refused #"immutable" (does env t [changes/amend k (put-in :f "x") nil]))
    (refused #"only moves forward" (does env t [changes/set-branch "main" main]))
    (refused #"is protected" (does env t [changes/delete-branch "main"]))
    (testing "written on, it gets a change on top; an unprotected branch there moves along"
      (let [u (does env t [changes/set-branch "b" k])
            [v {:keys [change commit]}] (changes/put env u ((changes/heads u) "b") {:f "x"} "b")]
        (is (= [k commit] [(parent v change) ((changes/heads v) "b")]))
        (is (= ((changes/heads u) "main") ((changes/heads v) "main")))))
    (testing "an enforced decision holds it"
      (let [found (fn [enforced?] (assoc env :violations (constantly [{:name "thin" :found [{:name "a/b"}] :enforced? enforced?}])))]
        (refused #"keeps to what is decided: \"thin\" is against a/b" (does (found true) s [changes/set-branch "main" k]))
        (refused #"keeps to what is decided" (does (found true) s [changes/push {"main" {:from main :to (:commit (of s k))}} true]))
        (is (= (:heads t) (:heads (does (found false) s [changes/set-branch "main" k]))) "one that is not enforced only tells")))))

(deftest branches
  (let [env (world), s (does env (two-changes env) [changes/set-branch "b" l])]
    (is (= #{} (hidden s)) "a named branch keeps it")
    (is (= #{(str "clodolt/change/" l)} (hidden (does env s [changes/delete-branch "b"]))) "and a hidden one when that goes")
    (doseq [[b re] {"" #"needs a name" "clodolt/change/x" #"own" "b@origin" #"follows a remote"}]
      (refused re (does env s [changes/set-branch b l])))
    (refused #"No branch x" (does env s [changes/delete-branch "x"]))))

(deftest revisions
  (let [dag {"aa1" {:commit "aa1" :change "kkk"} "ab2" {:commit "ab2" :change "kll"} "cc3" {:commit "cc3" :change "mmm"} "cd4" {:commit "cd4" :change "mmm"}}
        rev #(changes/resolve-rev {"main" "aa1"} dag %)]
    (is (= ["aa1" "aa1" "ab2" "ab2"] (map rev ["main" "kk" "kl" "ab"])))
    (doseq [[r re] {"k" #"Change id k is ambiguous" "m" #"divergent: 2 commits" "a" #"Commit a is ambiguous" "x9" #"No branch, change or commit x9"}]
      (refused re (rev r)))))

(deftest between-machines
  (let [env (world), s (two-changes env)
        at #(:commit (of s %)), main ((changes/heads s) "main")
        push (fn [s moves protected?] (does env s [changes/push moves protected?]))
        fetch (fn [s there moves] (does env s [changes/fetch "origin" there moves]))]
    (testing "pushed to"
      (is (= (at k) ((changes/heads (push s {"main" {:from main :to (at k)}} true)) "main")))
      (refused #"is protected" (push s {"main" {:from main :to (at k)}} false))
      (refused #"has moved: fetch first" (push s {"main" {:from (at k) :to (at l)}} true))
      (refused #"No commit" (push s {"b" {:from nil :to "x"}} false))
      (refused #"only moves forward" (push (push s {"b" {:from nil :to (at l)}} false) {"b" {:from (at l) :to (at k)}} false)))
    (testing "fetched from"
      (let [t (fetch s {"main" (at k) "b" (at l)} {"main" {:from main :to (at k)}})]
        (is (= {"main" (at k) "main@origin" (at k) "b@origin" (at l)} (changes/heads t)))
        (is (= {"main" (at k) "b" (at l)} (changes/seen t "origin")))
        (is (every? :immutable? (changes/log t #{})) "others have them")
        (is (= {"main" (at k) "main@origin" (at k)} (changes/heads (fetch t {"main" (at k)} {}))) "a branch gone there goes here")
        (refused #"not at" (fetch s {"main" (at k)} {"main" {:from main :to (at l)}}))
        (refused #"moved meanwhile" (fetch s {"main" (at l)} {"main" {:from (at k) :to (at l)}}))
        (refused #"holds what main@origin does not" (fetch (push s {"main" {:from main :to (at l)}} true)
                                                           {"main" (at k)} {"main" {:from (at l) :to (at k)}}))))
    (testing "a commit is what its id says"
      (let [c (dissoc (of s k) :at)]
        (is (false? (changes/received? s c)))
        (is (true? (changes/received? (update s :made dissoc (:commit c)) c)))
        (refused #"is not what it says" (changes/received? start (assoc c :description "other")))
        (refused #"are not here" (changes/received? {} c))))))

(deftest the-log
  (let [env (world), s (two-changes env), ops (force (:ops s))
        heads-after (fn [s] (:heads (first (force (:ops s)))))]
    (is (= [:amend :new :amend :new :init] (map :kind ops)))
    (is (= (changes/heads s) (heads-after s)))
    (testing "undoing walks back, and is undone by restoring"
      (let [t (does env s [undo]), u (does env t [undo])]
        (is (= (map :heads (take 3 ops)) (map changes/heads [s t u])))
        (is (= (:id (second ops)) (:undoes (first (force (:ops u))))))
        (is (= (changes/heads s) (changes/heads (does env u [restore (:id (first ops))]))))))
    (refused #"Nothing to undo" (does env start [undo]))
    (refused #"No operation x" (does env s [restore "x"]))
    (refused #"ambiguous" (does env s [restore "op-"])))
  (testing "several effects are one operation"
    (let [env (world)
          t (reduce (fn [s f] (:state (changes/step s f))) start
                    [#(changes/new-change env % ["main"] "K") #(changes/amend env % k (put-in :f "f2") "Edit")])
          [_ op] (changes/finished start t {:id "x"})
          [_ why] (changes/finished start t {:id "x" :description "Why"})]
      (is (= [:transact k "2 effects: New change kkkkkkkkkkkk; Edit in change kkkkkkkkkkkk"] ((juxt :kind :change :description) op)))
      (is (= "Why" (:description why)))
      (is (= [start nil] (changes/finished start start {}))))))

;; ---------------------------------------------------------------------------
;; Whatever is done

(defn- operation
  "Command [kind a b n] on state `s`, its numbers standing for changes there."
  [s [kind a b n]]
  (let [log (changes/log s #{"main"})
        pick (fn [xs i] (when (seq xs) (:change (nth xs (mod i (count xs))))))
        any (pick log a), other (pick log b), open (or (pick (remove :immutable? log) a) any)]
    (case kind
      :new [changes/new-change [any] (str n)]
      :merge [changes/new-change [any other] (str n)]
      :amend [changes/amend open (put-in ([:f :g :h] (mod b 3)) (str n)) nil]
      :describe [changes/describe open (str n)]
      :rebase [changes/rebase open other]
      :squash [changes/squash open]
      :abandon [changes/abandon open]
      :branch [changes/set-branch (["main" "b" "c"] (mod b 3)) any]
      :undo [undo])))

(defn- runs
  "The states `commands` lead through; what is refused does nothing."
  [commands]
  (let [env (world)]
    (reductions (fn [s c] (try (does env s (operation s c)) (catch ExceptionInfo _ s))) start commands)))

(def ^:private commands
  (gen/vector (gen/tuple (gen/elements [:new :new :merge :amend :amend :amend :describe :rebase :squash :abandon :branch :undo])
                         gen/nat gen/nat gen/nat)
              1 25))

(deftest whatever-is-done
  (let [{:keys [pass? shrunk seed]}
        (check/quick-check
         500
         (properties/for-all [cs commands]
           (let [states (runs cs), end (last states), env (world)]
             (and
              ;; a change is there once
              (every? #(apply distinct? (map :change (vals (changes/commits %)))) states)
              ;; each branch is at a commit, all of whose ancestors are here
              (every? (fn [s] (every? some? (vals (changes/commits s)))) states)
              ;; a hidden branch is there only for what no other reaches
              (every? (fn [s]
                        (let [hs (changes/heads s), dag (changes/commits s)]
                          (every? (fn [[b h]] (or (not (changes/hidden? b))
                                                  (not ((changes/ancestors-of dag (vals (dissoc hs b))) h)))) hs)))
                      states)
              ;; main moves forward only, but for undoing
              (every? (fn [[was is]]
                        (or (= :undo (:kind (first (force (:ops is)))))
                            ((changes/ancestors-of (changes/commits is) [((changes/heads is) "main")]) ((changes/heads was) "main"))))
                      (partition 2 1 states))
              ;; and all of it can be undone
              (= (changes/heads start)
                 (changes/heads (nth (iterate #(try (does env % [undo]) (catch ExceptionInfo _ %)) end) (count cs))))))))]
    (is pass? (pr-str {:seed seed :smallest (:smallest shrunk)}))))
