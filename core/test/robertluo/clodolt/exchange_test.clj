(ns robertluo.clodolt.exchange-test
  "What one project is to bring another, on the states of `toy`: a pack is the
  small map a commit holds."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.exchange :as exchange]
            [robertluo.clodolt.toy :as toy :refer [does k of put-in refused start]]
            [robertluo.clodolt.writes :as writes]))

(def ^:private at {:url "http://h/api" :project "t"})
(def ^:private env (assoc (toy/world) :unpack (fn [s _ pack _] [s {:snapshot (edn/read-string (String. ^bytes pack "UTF-8"))}]) :project "here" :server-admin? true))
(defn- packed [c] (assoc (exchange/commit-entity c) :commit/pack (.getBytes (pr-str (:snapshot c)) "UTF-8")))
(defn- end [s]
  (let [heads (exchange/own (changes/heads s))]
    {:branches heads :at at
     :missing (fn [b since] (mapv exchange/commit-entity (exchange/missing s (heads b) since)))
     :packed (fn [ids] (mapv #(packed (changes/commit s %)) ids))}))
(defn- here [s & [more]] (merge {:project "here" :state s :remotes {"origin" at} :immutable #{"main"} :admin? true} more))

(defn- in [s there & [opts]] (exchange/incoming (here s) (end there) (or opts {})))
(defn- out [s there & [opts]] (exchange/outgoing {:state s :conflicts? (fn [c] (some set? (vals (:snapshot c)))) :packed packed} (end there) (or opts {})))
(defn- done [s effects] (:state (writes/all-done env s :admin (:tx-data effects))))
(defn- fetched [s there] (done s (in s there)))
(defn- main [s] ((changes/heads s) "main"))
(defn- followed [r] (into {} (map (juxt :branch :local)) (:branches (:report r))))

(def ^:private root
  "A project new here: nothing but the root commit."
  (let [id (first (:parents (changes/commit start (main start))))]
    {:made {id (changes/commit start id)} :heads {"main" id} :ops []}))
(defn- more
  "`s` with a change of its own on `branch`, `x` at `key`; it is the nth there."
  [s from key x & [branch]]
  (let [w (toy/world from), c (toy/change-id from), b (or branch "main")]
    (does w s [changes/new-change [b] "More"] [changes/amend c (put-in key x) nil] [changes/set-branch b c])))

(deftest a-new-project-made-a-clone
  (let [{:keys [report tx-data] :as e} (exchange/incoming (here root {:remotes {}}) (end start) {})]
    (is (= {:commits 1 :branches [{:branch "main" :commit (main start) :local :moved}]} report))
    (is (= [:project :commits :operations] (map first tx-data)))
    (is (= {"origin" at} (:project/remotes (peek (first tx-data)))) "where it is from is kept")
    (testing "it is not trusted"
      (is (false? (:project/trusted? (peek (first tx-data)))))
      (is (= [:project {:project/name "here"} {:project/trusted? false}] (first (:tx-data (in root start)))) "with its remote set before")
      (is (= [:project {:project/name "here"} {:project/remotes {"origin" at}}] (first (:tx-data (exchange/incoming (here start {:remotes {}}) (end (more start 1 :g "g2")) {})))) "one with code of its own stays as it is")
      (is (not-any? #{:project} (map first (:tx-data (in (fetched root start) (more start 1 :g "g2"))))) "nor does a later fetch take trust away"))
    (is (= [:commits :operations] (map first (:tx-data (exchange/incoming (here root {:remotes {} :admin? false}) (end start) {})))) "by who may")
    (is (= [:commits :operations] (map first (:tx-data (exchange/incoming (here root {:remotes {}}) (dissoc (end start) :at) {})))) "it has no URL to keep")
    (let [s (done root e)]
      (is (= {"main" (main start) "main@origin" (main start)} (changes/heads s)))
      (is (= [] (:tx-data (in s start)) (:tx-data (out s start))) "nothing is new")))
  (refused #"origin is project t at .*, not u" (exchange/incoming (here start) (assoc (end start) :at (assoc at :project "u")) {})))

(deftest both-sides-go-on
  (let [a (more (fetched root start) 0 :f "f2")
        there (more start 1 :g "g2")]
    (is (= [{"main" :ahead} {"main" :diverged} {"main" :same}] (map followed [(in a start) (in a there) (in start start)])))
    (testing "sent: what it has not, and where its branch is to move from"
      (let [{:keys [tx-data report]} (out a start)]
        (is (= {:commits 1 :branches [{:branch "main" :from (main start) :to (main a)}]} report))
        (is (= (main a) (main (:state (writes/all-done env start :admin tx-data)))))))
    (testing "what the other has is not lost"
      (refused #"does not: bring it here first" (out a there))
      (refused #"does not: bring it here first" (out (fetched a there) there)))
    (testing "merged, it goes: the change and the merge; the other then moves along"
      (let [both (fetched a there)
            m (toy/change-id 5)
            merged (does (toy/world 5) both [changes/new-change ["main" "main@origin"] "Merge"] [changes/set-branch "main" m])
            e (out merged there)
            there (:state (writes/all-done env there :admin (:tx-data e)))]
        (is (= 2 (:commits (:report e))))
        (is (= {:f "f2" :g "g2"} (toy/code there m)))
        (is (= {"main" :moved} (followed (in a there))))
        (is (= (main there) (main (fetched a there))))))))

(deftest open-conflicts-stay-here
  (let [a (fetched (more (fetched root start) 0 :f "f2") (more start 1 :f "f3"))
        m (toy/change-id 5)
        s (does (toy/world 5) a [changes/new-change ["main" "main@origin"] "M"] [changes/set-branch "main" m])]
    (refused #"holds open conflicts" (out s (more start 1 :f "f3")))))

(deftest branches-of-ones-own
  (let [a (does (toy/world) (fetched root start) [changes/new-change ["main"] "K"] [changes/set-branch "topic" k])
        sent (out a start {:branches ["topic"]})
        there (:state (writes/all-done env start :member (:tx-data sent)))
        a (fetched a there)]
    (is (= ["topic"] (map :branch (:branches (:report sent)))))
    (refused #"No branch x" (out a start {:branches ["x"]}))
    (refused #"follows a remote" (out a start {:branches ["main@origin"]}))
    (testing "rewritten there, with nothing added here, it moves along"
      (let [again (does env there [changes/describe k "There"])]
        (is (= {"main" :same "topic" :moved} (followed (in a again))))
        (is (= {"main" :same "topic" :diverged} (followed (exchange/incoming (here a {:immutable #{"topic"}}) (end again) {}))) "but not when it is protected")
        (is (= (:commit (of again k)) ((changes/heads (fetched a again)) "topic")))))
    (testing "one not here is only noted; gone there, it is no longer"
      (is (= :untracked ((followed (in start there)) "topic")))
      (is (= {"main" (main start)} (changes/seen (fetched a start) "origin"))))))

(deftest read-while-it-goes-on
  (let [there (more start 1 :g "g2"), later (more there 2 :g "g3")]
    (testing "what was read is what comes, though it went on"
      (let [e (exchange/incoming (here start) (assoc (end later) :branches (exchange/own (changes/heads there))) {})]
        (is (= 1 (:commits (:report e))))
        (is (= (main there) (main (done start e))))))
    (testing "rewritten, it is to be read again"
      (refused #"rewritten meanwhile" (exchange/incoming (here start) (assoc (end start) :branches {"main" (main there)}) {})))
    (testing "commits that came before are not asked for again"
      (let [e (in start later)
            [first-commit] (filter #(= :commits (first %)) (:tx-data e))
            s (:state (writes/all-done env start :admin [first-commit]))]
        (is (= 2 (:commits (:report e))))
        (is (= 1 (:commits (:report (in s later)))))))))

(deftest what-others-see
  (is (= {"main" 1} (exchange/own {"main" 1 "main@origin" 2 (str "clodolt/change/" k) 3})))
  (is (= [] (exchange/missing start (main start) [(main start) "unknown"])))
  (is (= 2 (count (exchange/missing start (main start) ["unknown"])))))

(deftest asking-for-commits
  (let [ids (map str (range 20)), asked (exchange/asked ids)]
    (is (= [16 4] (map (comp count :commits first) asked)))
    (is (= ids (mapcat (comp (partial map first) second) asked)) "parents before children, as they were")
    (is (= '[{:commits {{:commit/id "a"} ?c0}} [["a" c0]]] (first (exchange/asked ["a"]))))))

(deftest what-another-machine-takes
  (let [c [:commits nil {}] b [:branches {:branch/name "b"} nil]]
    (is (= [c c b] (exchange/taken [c c b]) (exchange/taken {:tx-data (list c c b)})))
    (refused #"one effect at most" (exchange/taken [b b]))
    (refused #"one effect at most" (exchange/taken [b c]))
    (refused #"its server's to say" (exchange/taken {:tx-data [b] :tx-meta {:description "x"}}))
    (refused #"are a vector" (exchange/taken [[:branches nil nil]]))
    (refused #"are a vector" (exchange/taken nil)))
  (let [e [:registry nil {}]]
    (is (= e (exchange/taken-by-server [e])))
    (is (= [:admins nil {:admin/user "a"}] (exchange/taken-by-server [[:admins nil {:admin/user "a"}]])))
    (doseq [bad [[e e] [[:changes nil {}]] [] 1]] (refused #"one effect" (exchange/taken-by-server bad)))))

(deftest how-a-branch-is-to-the-one-of-a-remote
  (let [c (main start), ours (more start 0 :f "f2"), both (more ours 1 :g "g2" "b")
        o (main ours)
        at-heads (fn [here there] (assoc both :heads (into {} (filter val) {"main" here "main@gh" there})))
        standing (fn [here there & [told]]
                   (-> (exchange/standings (at-heads here there) {"gh" (merge {:kind :git :url "u" :project "p"} told)})
                       first :remote/branches first ((juxt :branch/state :branch/ahead :branch/behind))))]
    (is (= [:even 0 0] (standing c c)))
    (is (= [:ahead 1 0] (standing o c)))
    (is (= [:behind 0 1] (standing c o)))
    (is (= [:there nil nil] (standing nil c)))
    (testing "each has what the other lacks"
      (let [x (more start 2 :g "g3" "b"), t ((changes/heads x) "b")
            s {:made (merge (:made both) (:made x)) :ops [] :heads {"main" o "main@gh" t}}
            state (fn [told] (-> (exchange/standings s {"gh" told}) first :remote/branches first ((juxt :branch/state :branch/ahead :branch/behind))))]
        (is (= [:diverged 1 1] (state {:url "u" :project "p"})))
        (is (= [:rewritten 1 1] (state {:url "u" :project "p" :rewritten {"main" {:was o :since #inst "2026-01-01"}}})) "what was there is here still")
        (is (= [:diverged 1 1] (state {:url "u" :project "p" :rewritten {"main" {:was "gone" :since #inst "2026-01-01"}}})))))
    (testing "what is in the way"
      (let [failing {:commit "abc" :why "No" :since #inst "2026-01-01"}, away {:why "No" :since #inst "2026-01-01"}
            [r] (exchange/standings (at-heads c c) {"gh" {:kind :git :url "u" :project "p" :branches #{"main" "new"} :failing {"new" failing} :away away :left {"old" "why"}}})]
        (is (= [["main" :even nil] ["new" :none failing]] (map (juxt :branch/name :branch/state :branch/failing) (:remote/branches r))))
        (is (= [#{"main" "new"} away {"old" "why"}] ((juxt :remote/only :remote/away :remote/left) r)))))
    (is (= [[] []] [(vec (exchange/standings both {})) (:remote/branches (first (exchange/standings both {"gh" {:url "u" :project "p"}})))]))))

(deftest what-another-is-to-be-told
  (let [s (more (more start 0 :f "f2") 1 :g "g2")
        told (exchange/unsent s #(= "g2" (:g (:snapshot %))) "main" [(main start)])]
    (is (= [false true] (map :conflict? told)) "parents first")
    (is (= [(main start)] (:parents (first told))))
    (is (= #{:commit :change :parents :description :date :author :conflict?} (set (keys (first told)))))
    (is (= [] (exchange/unsent s (constantly false) "main" [(main s)])))
    (is (nil? (exchange/unsent s (constantly false) "nope" [])))))

(deftest folded-there
  (let [ours (fetched (more (fetched start start) 0 :f "f2") start)
        ;; one change there that says what two here do
        there (more start 3 :f "f2")]
    (is (= {"main" :moved} (followed (in ours there))))
    (is (= (main there) (main (done ours (in ours there)))) "though it is no later one")
    (is (= {"main" :diverged} (followed (in ours (more start 3 :f "f3")))))))
