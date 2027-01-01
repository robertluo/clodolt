(ns robertluo.clodolt.writes-test
  "What effects do, on the states of `toy`: a write on a collection of the code
  sets or takes away \"collection id\" in the small map."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.changes :as changes]
            [robertluo.clodolt.toy :as toy :refer [code k l of parent refused start two-changes]]
            [robertluo.clodolt.writes :as writes])
  (:import (clojure.lang ExceptionInfo)
           (java.util UUID)))

(defn- uuid [n] (UUID. 0 n))
(defn- entry [k id] (keyword (str (name k) "-" id)))

(defn- edit [k g q v id]
  (when (and q (not (g (entry k id)))) (throw (ex-info (str "No " id) {:type :not-found})))
  (when (= "taken" (:var/name v)) (throw (ex-info "taken" {})))
  (if v (assoc g (entry k id) (pr-str v)) (dissoc g (entry k id))))

(defn- world
  "That of `toy`, for effects on state `s`: its new changes are others than those there."
  [s]
  (let [n (atom 0)]
    (assoc (toy/world (- (count (changes/commits s)) (count (changes/commits start))))
           :edit edit
           ;; one written twice is without what it said before
           :left-out (fn [g g2 [k _ _ id]] (let [[was is] (map #(% (entry k id)) [g g2])] (when (and was (not= was is)) [was])))
           :unpack (fn [s parent pack code] [s {:snapshot [parent pack code]}])
           :synced (fn [env s v] (changes/amend env s (:change v) #(assoc % :synced (pr-str (:entities v))) nil))
           :reread #(assoc % :again true)
           :new-id #(uuid (swap! n inc))
           :project "t" :server-admin? true)))

(defn- does
  "What `effects` do to state `s`, by an admin of a new world."
  [s & effects]
  (writes/all-done (world s) s :admin (vec effects)))

(defn- refusal
  "[type index] of the refusal of `effects`, by `role`."
  [role s & effects]
  (try (writes/all-done (world s) s role (vec effects)) nil
       (catch ExceptionInfo e ((juxt :type :index) (ex-data e)))))

(def ^:private new-k [:changes nil {:change/id :x :change/parents ["main"] :change/description "Why"}])
(defn- file [change path] [:files {:change/id change :file/path path} {:file/order []}])
(defn- new-definition [change id] [:definitions nil (cond-> {:change/id change :definition/file "a.clj" :definition/code "1"} id (assoc :definition/id id))])
(defn- main [s] ((changes/heads s) "main"))

(deftest changes-are-written
  (let [{s :state ids :tempids} (does start new-k)]
    (is (= {:x k} ids))
    (is (= "Why" (:description (of s k))))
    (is (= "New" (:description (of (:state (does s [:changes {:change/id k} {:change/description "New"}])) k))))
    (is (nil? (of (:state (does s [:changes {:change/id k} nil])) k)))
    (testing "described and rebased at once; without a description it keeps its own"
      (let [s (two-changes (toy/world))
            both (:state (does s [:changes {:change/id l} {:change/description "Alone" :change/parents ["main"]}]))
            moved (:state (does s [:changes {:change/id l} {:change/parents ["main"]}]))]
        (is (= ["Alone" "Edit g"] (map #(:description (of % l)) [both moved])))
        (is (= (:change (changes/commit s (main s))) (parent both l) (parent moved l)))))))

(deftest branches-are-written
  (let [s (two-changes (toy/world))
        s' (:state (does s [:branches nil {:branch/name "b" :branch/change k}]))
        at #(:commit (of s %))]
    (is (= (at k) ((changes/heads s') "b")))
    (is (= (at l) ((changes/heads (:state (does s' [:branches {:branch/name "b"} {:branch/change l}]))) "b")))
    (is (nil? ((changes/heads (:state (does s' [:branches {:branch/name "b"} nil]))) "b")))
    (is (= [:invalid-mutation 0] (refusal :admin s' [:branches nil {:branch/name "b" :branch/change l}])) "it is there")
    (is (= [:not-found 0] (refusal :admin s [:branches {:branch/name "b"} {:branch/change l}])))
    (is (= [:not-found 0] (refusal :admin s [:branches {:branch/name (str "clodolt/change/" l)} nil])) "a hidden one is no one's")
    (testing "a protected one is an admin's to move"
      (is (= [:forbidden 0] (refusal :member s [:branches {:branch/name "main"} {:branch/change k}])))
      (is (= (at k) (main (:state (does s [:branches {:branch/name "main"} {:branch/change k}]))))))))

(deftest operations-are-written
  (let [s (two-changes (toy/world))
        op (fn [v] [:operations nil v])
        at #(:commit (of s %))]
    (is (nil? (of (:state (does s (op {:op/kind :squash :op/change l}))) l)))
    (is (= (changes/heads (:state (changes/undo s))) (changes/heads (:state (does s (op {:op/kind :undo}))))))
    (let [push (op {:op/kind :push :op/moves {"main" {:from (main s) :to (at k)}}})]
      (is (= (at k) (main (:state (does s push)))))
      (is (= [:forbidden 0] (refusal :member s push))))
    (is (= (at l) (get (changes/seen (:state (does s (op {:op/kind :fetch :op/remote "origin" :op/seen {"b" (at l)} :op/moves {}}))) "origin") "b")))
    (is (= [:invalid-mutation 0] (refusal :admin s (op {:op/kind :fetch :op/remote "a/b" :op/seen {} :op/moves {}}))) "not a remote's name")
    (is (= "{:files []}" (:synced (code (:state (does s (op {:op/kind :sync :op/change k :op/entities {:files []}}))) k))))
    (is (= [:invalid-mutation 0] (refusal :admin s (op {:op/kind :transact :op/description "x" :op/effects [new-k]}))))
    (let [s' (does s (op {:op/kind :reread :op/change k}))]
      (is (:again (code (:state s') k)))
      (is (= [:reread k] ((juxt :kind :change) (last (:entries (:state s')))))))
    (testing "undo and restore stand alone"
      (refused #"of their own" (does s new-k (op {:op/kind :undo}))))))

(deftest code-is-written
  (let [s (:state (does start new-k))]
    (testing "what follows on one change is one amend, each seeing those before it"
      (let [{t :state ids :tempids} (does s (new-definition k :d) (new-definition k nil)
                                          [:definitions {:change/id k :definition/id :d} {:definition/code "2"}]
                                          (new-definition k (uuid 77)))
            c (code t k)]
        (is (= {:d (uuid 1)} ids))
        (is (= 1 (- (count (:entries t)) (count (:entries s)))))
        (is (= "4 writes (Create definition, Write definition) in change kkkkkkkkkkkk" (:description (last (:entries t)))))
        (is (str/includes? (c (entry :definitions (uuid 1))) "\"2\""))
        (is (c (entry :definitions (uuid 2))) "one no one names")
        (is (c (entry :definitions (uuid 77))) "a UUID is the id it gets")))
    (testing "on two changes, two; the ids go along"
      (let [{t :state {:keys [y]} :tempids} (does s [:changes nil {:change/id :y :change/parents [k]}] (new-definition k :d)
                             [:definitions {:change/id :y :definition/id :d} nil])]
        (is ((code t k) (entry :definitions (uuid 1))))
        (is (nil? ((code t y) (entry :definitions (uuid 1)))))))
    (testing "refused, it says which of all"
      (is (= [:not-found 3] (refusal :admin s [:branches nil {:branch/name "b" :branch/change k}] (new-definition k :d)
                                     (new-definition k nil) (file k "none"))))
      (is (= [:invalid-mutation 1] (refusal :admin s (new-definition k (uuid 5)) (new-definition k "x"))) "what is not a write"))))

(deftest what-a-write-leaves-out-is-told
  (let [{s :state {:keys [d e]} :tempids none :left-out} (does start new-k (new-definition k :d) (new-definition k :e))
        write (fn [change id text] [:definitions {:change/id change :definition/id id} {:definition/code text}])
        out (fn [& effects] (:left-out (apply does s effects)))
        was (get (code s k) (entry :definitions d))]
    (is (= {} none) "what is made leaves nothing out")
    (is (= {d [was]} (out (write k d "2") [:definitions {:change/id k :definition/id e} nil])))
    (is (= {d [was] e [was]} (out (write k d "2") (write k e "3"))))
    (is (= {d [was]} (out (write k d "2") (write k d "3"))) "of what there was before all that is done at once")
    (is (= {d [was (pr-str {:definition/code "2"})]} (out (write k d "2") [:changes {:change/id k} {:change/description "x"}] (write k d "3"))) "and each time, when it is not")
    (is (= {d [was]} (out [:changes nil {:change/id :y :change/parents [k]}] (write :y d "2"))) "in a change made with it")
    (testing "one write alone tells its own"
      (let [result (fn [effect] (:result (writes/write (world s) s :admin effect)))]
        (is (= [d [was]] ((juxt :id :left-out) (result (write k d "2")))))
        (is (not (contains? (result (new-definition k nil)) :left-out)))))))

(deftest what-is-no-effect
  (doseq [[why effect] {"no vector" {} "too short" [:changes nil] "nothing" [:changes nil nil] "no map" [:changes nil 1]
                        "not in the schema" [:changes nil {:change/parents ["main"] :change/colour 1}]
                        "never created" [:vars nil {:change/id k :var/name "x"}]
                        "never deleted" [:vars {:change/id k :var/id (uuid 1)} nil]
                        "a commit rewritten" [:commits {:commit/id "x"} nil]}]
    (is (= [:invalid-mutation 0] (refusal :admin start effect)) why))
  (is (= [:forbidden 0] (refusal :admin start [:references nil {:x 1}])))
  (is (= [:invalid-mutation 0] (refusal :admin start [:colours nil {:x 1}])) "one of a kind is in a change")
  (is (= [:forbidden 0] (refusal :reader start [:colours nil {:change/id "x"}])))
  (is (= [:forbidden 0] (refusal :reader start new-k)) "a reader does nothing")
  (refused #"Effects are a vector" (writes/all-done (world start) start :admin {:x 1}))
  (is (= {:state start :tempids {} :left-out {}} (does start))))

(deftest temporary-ids
  (let [on-x [:branches nil {:branch/name "b" :branch/change :x}]
        {:keys [state]} (does start new-k on-x [:changes nil {:change/id :y :change/parents [:x "main"]}])]
    (is (= k (:change (changes/commit state ((changes/heads state) "b")))) "in what comes after, in vectors too")
    (refused #"Nothing before it creates :x" (does start on-x new-k))
    (refused #"Two effects create :x" (does start new-k new-k))
    (refused #"Two effects create :d" (does start new-k (new-definition :x :d) (new-definition :x :d)))))

(deftest computed-from-what-was-there
  (let [s (:state (does start new-k))
        at (:commit (of s k))
        describe [:changes {:change/id k :change/commit at} {:change/description "once"}]
        move (fn [from] [:branches {:branch/name "main" :branch/commit from} {:branch/change k}])]
    (is (:state (does s describe describe [:changes {:change/id k :change/commit at} nil])) "about before them all, not between them")
    (is (= [:conflict 0] (refusal :admin (:state (does s describe)) describe)))
    (is (= [:conflict 1] (refusal :admin s describe (move at))))
    (is (:state (does s (move (main s)))))))

(deftest how-a-project-is-kept
  (let [set-to (fn [v] [:project {:project/name "t"} v])
        settings #(:settings (:state (does start (set-to %))))]
    (is (= {:test-command ["true"]} (settings {:project/test-command ["true"]})))
    (is (= {:test-command nil} (settings {:project/test-command nil})))
    (let [git (fn [url] (settings {:project/remotes {"github" {:kind :git :url url :project "a/b" :branches #{"main"}}}}))]
      (is (= "https://github.com/a/b.git" (get-in (git "https://github.com/a/b.git") [:remotes "github" :url])))
      (is (git "git@github.com:a/b.git"))
      (is (git "ssh://git@h/a"))
      (is (git "/tmp/a"))
      (doseq [url ["https://u:p@h/a" "https://token@h/a" "ext::sh -c x" "--upload-pack=x" "http://h/a"]]
        (is (thrown? Exception (git url)) url)))
    (is (= {:remotes {"origin" {:url "http://h/api" :project "p"}}} (settings {:project/remotes {"origin" {:url "http://h/" :project "p"}}})))
    (is (= [{:trusted? false} {:trusted? nil}] (map #(settings {:project/trusted? %}) [false true])) "kept is only that it is not")
    (is (empty? (:entries (:state (does start (set-to {:project/test-command ["true"]}))))) "outside its history")
    (is (= [:not-found 0] (refusal :admin start [:project {:project/name "u"} {:project/test-command nil}])))
    (is (= [:forbidden 0] (refusal :admin start (set-to {:project/description "x"}))) "the registry's")
    (is (= [:forbidden 0] (refusal :member start (set-to {:project/test-command nil}))))
    (refused #"server admin's" (writes/all-done (assoc (world start) :server-admin? false) start :admin [(set-to {:project/test-command nil})]))
    (testing "a remote's URL"
      (is (= "https://h/other" (writes/api-url "https://h/other")))
      (doseq [url ["ftp://h" "nonsense" "http://a:b@h/"]]
        (is (thrown? ExceptionInfo (writes/api-url url)) url)))))

(deftest what-the-registry-holds-is-written-alone
  (let [grant [:grants nil {:grant/user "max" :grant/role :member}]
        describe [:project {:project/name "t"} {:project/description "x"}]]
    (is (= grant (writes/registry-effect [grant])))
    (is (= describe (writes/registry-effect [describe])))
    (is (= [:project {:project/name "t"} nil] (writes/registry-effect [[:project {:project/name "t"} nil]])))
    (is (nil? (writes/registry-effect [new-k [:project {:project/name "t"} {:project/test-command nil}]])))
    (refused #"of their own" (writes/registry-effect [new-k grant]))))

(deftest commits-made-elsewhere
  (let [there (two-changes (toy/world))
        {:keys [commit parents change description author email date] c-code :code} (of there k)
        sent {:commit/id commit :commit/code c-code :commit/parents parents :commit/change change :commit/description description
              :commit/author {:author/name author :author/email email} :commit/date date :commit/pack (byte-array 1)}
        receive #(writes/receive (world %1) %1 %2)
        s (receive start sent)]
    (is (= [(first parents) (:commit/pack sent) c-code] (:snapshot (changes/commit s commit))) "its code is unpacked on its first parent's")
    (is (= [true (changes/heads start)] [(:received? s) (changes/heads s)]) "on no branch yet")
    (is (= s (receive s (dissoc sent :commit/pack))) "once is enough")
    (is (= commit (get (changes/heads (:state (does start [:commits nil sent] [:operations nil {:op/kind :push :op/moves {"main" {:from (main start) :to commit}}}]))) "main")))
    (refused #"without its code" (receive start (dissoc sent :commit/pack)))
    (refused #"not what it says" (receive start (assoc sent :commit/description "other")))
    (refused #"Not a change id" (receive start (assoc sent :commit/change "abc")))
    (is (= [[1 [:commits nil sent]]] (writes/commits-in [new-k [:commits nil sent] [:commits {:commit/id "x"} nil]])))))
