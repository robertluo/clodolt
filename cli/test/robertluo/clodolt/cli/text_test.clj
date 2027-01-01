(ns robertluo.clodolt.cli.text-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.cli.text :as text]))

(def ^:private x (apply str (repeat 32 "x")))
(def ^:private y (apply str (repeat 32 "y")))
(def ^:private short-x (subs x 0 12))
(def ^:private short-y (subs y 0 12))
(def ^:private c1 (apply str (repeat 40 "1")))
(def ^:private c2 (apply str (repeat 40 "2")))
(defn- stale [name side how] {:name name :file "a.clj" :side side :uses [{:name "c/f" :how #{how}}]})
(defn- lines [& ls] (str/join "\n" ls))

(deftest what-there-is-to-look-at
  (let [stale-lines [(str "Check: c/more (a.clj), added in " short-y ", uses c/f, whose arguments changed elsewhere")
                     (str "Note: c/less (a.clj), added in " short-y ", uses c/f, whose body changed elsewhere")]
        open {:stale [(stale "c/more" y :arguments) (stale "c/less" y :body)]}
        against {:name "none" :why "Enough.\nReally." :found [{:name "c/more" :file "a.clj" :with ["c/f" "c/g"]} {:name "c"}]}]
    (is (= "No conflicts" (text/status {})))
    (is (= (apply lines "No conflicts" stale-lines) (text/status open)))
    (is (= (apply lines "Conflict (unit) a.clj f: c-1" stale-lines) (text/status (assoc open :conflicts [{:kind :unit :subject "a.clj f" :tag "c-1"}]))))
    (testing "what is decided"
      (is (= (lines "No conflicts" "Decided: c/more (a.clj) is against \"none\", by c/f, c/g: Enough." "Decided: c is against \"none\": Enough.")
             (text/status {:violations [against]})))
      (is (= [0 "Nothing is against what is decided"] (text/checked [] [])))
      (is (= [0 "Decided: c is against \"n\""] (text/checked [{:name "n" :why "" :found [{:name "c"}]}] [])) "told only")
      (is (= [1 "Decided: the rule of \"n\" is wrong: Bad"] (text/checked [{:name "n" :error "Bad" :enforced? true}] []))))))

(deftest what-a-change-made-stale
  (let [change {:change/id x :change/commit c1}
        s (stale "c/more" y :arguments) other (assoc s :change y) own (assoc s :change x)
        said "Check: c/more (a.clj), added in yyyyyyyyyyyy, uses c/f, whose arguments changed elsewhere"
        first-line (str "Rebased change " short-x ", commit " c1)]
    (is (= first-line (text/rewritten "Rebased" change {:in [s] :all [own other]} {:in [s] :all [own other]})) "what was there is not told")
    (is (= (lines first-line said (str "In change " short-y ", rebased: " said))
           (text/rewritten "Rebased" change {:in [] :all []} {:in [s] :all [own other]})) "once in the change itself")
    (is (= [] (text/rebased-lines [] [own] x)))
    (is (= (str "New change " short-x) (text/done "New" {:change/id x} [])))))

(deftest logs
  (is (= (lines (str "◆ " short-x " 11111111 main topic") "  First" (str "○ " short-y " 22222222") "  (no description)")
         (text/log [{:change x :commit c1 :description "First\nmore" :branches ["main" "topic"] :immutable? true} {:change y :commit c2 :description " "}])))
  (let [time (.toInstant (.atZone (java.time.LocalDateTime/of 2026 1 2 3 4 5 6000) (java.time.ZoneId/systemDefault)))
        ops [{:id "aaaaaaaaaa" :description "Undo" :undoes "bbbbbbbbbb" :user "ann" :time time :changes [["b" nil c1] ["main" c1 c2] ["old" c2 nil]]}
             {:id "bbbbbbbbbb" :description "Merge" :user "max" :changes []}]
        moves ["  b: (none) -> 11111111" "  main: 11111111 -> 22222222" "  old: 22222222 -> (none)"]]
    (is (= (apply lines "aaaaaaaa  2026-01-02 03:04:05  ann" "  Undo" (concat (map #(str "  " %) moves) ["bbbbbbbb    max" "  Merge"])) (text/op-log ops)))
    (is (= (apply lines "Undid bbbbbbbb: Merge" moves) (text/undone "Undid" ops)))
    (is (= "Restored to bbbbbbbb: Merge" (text/undone "Restored to" [{:restores "bbbbbbbbbb"} (second ops)])))))

(deftest directories
  (is (= (str "Imported 1 Clojure files (2 units, 9 nodes) and 3 other files as change " short-x) (text/imported x {:files 1 :units 2 :nodes 9 :assets 3})))
  (is (= ["Not expanded (left as the static rules have them):" "  a" "  b"] (rest (str/split-lines (text/imported x {:files 1 :units 2 :nodes 9 :assets 3 :expansion-errors ["a" "b"]})))))
  (is (= (lines (str "d is a view of change " short-x ", 2 files written") "  p" "  q") (text/checked-out "d" x ["p" "q"])))
  (is (= "Nothing changed" (text/synced {})))
  (let [told ["Libraries not known (code in calls to them is left as text, which no rename reaches):" "  web/deps.edn: No"]]
    (is (= told (rest (str/split-lines (text/imported x {:files 1 :units 2 :nodes 9 :assets 3 :libraries-unread ["web/deps.edn: No"]})))
           (rest (str/split-lines (text/synced {:libraries-unread ["web/deps.edn: No"]}))))))
  (is (= (lines (str "Synced into change " short-x ": 1 units changed, 2 added, 3 removed. Commit " c1)
                "Renamed a -> b" "Renamed c/f -> c/g" "Not taken as a rename (ambiguous): h -> i" "4 units re-resolved (a macro they use changed)"
                "5 conflicts resolved" "The change was rewritten since export: merged into it" "Look" "Rewritten in the view: p" "Not expanded: q")
         (text/synced {:change x :commit c1 :units {:changed 1 :added 2 :removed 3 :re-resolved 4} :namespaces-renamed [["a" "b"]] :renamed [["c/f" "c/g"]]
                       :ambiguous [["h" "i"]] :conflicts {:resolved 5} :moved? true :open ["Look"] :written ["p"] :expansion-errors ["q"]}))))

(deftest projects-elsewhere
  (is (= (lines "Got 2 commits" "  a@o 11111111: a is the same" "  b@o 11111111: b moved along" "  c@o 11111111: c is ahead: push it"
                "  d@o 11111111: d went on here too: merge d@o into it" "  e@o 11111111: no branch e here")
         (text/fetched "o" {:commits 2 :branches (map (fn [b l] {:branch b :commit c1 :local l}) ["a" "b" "c" "d" "e"] [:same :moved :ahead :diverged :untracked])})))
  (is (= (lines "Sent 1 commits" "  main: 11111111 -> 22222222") (text/sent {:commits 1 :branches [{:branch "main" :from c1 :to c2}]})))
  (is (= (lines "a u p" "b v q") (text/remotes {"b" {:url "v" :project "q"} "a" {:url "u" :project "p"}})))
  (is (= "" (text/remotes nil)))
  (let [failing {"main" {:commit "abcdefabcdef" :why "no end" :since #inst "2026-01-02"}}
        said #(str/replace % #"since [-\d]+ [:\d]+\d" "since T")
        line "  main is further there: abcdefab could not be brought, since T: no end"]
    (is (= (lines "g u a/b (git, all branches)" line) (said (text/remotes {"g" {:url "u" :project "a/b" :kind :git :failing failing}}))))
    (is (= "g u a/b (git, branches: a, b)" (text/remotes {"g" {:url "u" :project "a/b" :kind :git :branches #{"b" "a"}}})))
    (is (= (lines "p, from g: Got 1 commits" "  old is not followed: why" "  main@g 11111111: main moved along")
           (text/kept-in-step {:project "p" :remote "g" :commits 1 :left {"old" "why"}
                               :branches [{:branch "main" :commit c1 :local :moved} {:branch "b" :commit c1 :local :untracked}]})))
    (is (= (lines "Got 1 commits" "  Passed over 12345678, a later one stands for it: bad" line "  main@g 11111111, rewritten there: main moved along")
           (said (text/fetched "g" {:commits 1 :passed {"1234567890" "bad" "abcdefabcdef" "no end"} :failing failing
                                    :branches [{:branch "main" :commit c1 :local :moved :rewritten? true}]})))))
  (let [unsent {"main" {:change "kkkkkkkkkkkkkkkk" :why "rejected" :since #inst "2026-01-02"}}
        said #(str/replace % #"since [-\d]+ [:\d]+\d" "since T")
        line "  main did not go out from change kkkkkkkkkkkk on, since T: rejected"]
    (is (= (lines "g u a/b (git, all branches; out: main)" line) (said (text/remotes {"g" {:url "u" :project "a/b" :kind :git :out #{"main"} :unsent unsent}}))))
    (is (= (str "p, from g: " line) (said (text/kept-in-step {:project "p" :remote "g" :sent [] :unsent unsent}))))
    (is (= (lines "Got 0 commits" "  t was deleted there: it goes out no more") (text/fetched "g" {:commits 0 :withdrawn #{"t"}}))))
  (is (= "Serving the API at http://127.0.0.1:1/api as ann <a@x>, project t among them; Ctrl-C stops" (text/serving 1 {:user/name "ann" :user/email "a@x"} "t")))
  (is (= "Serving the API at http://127.0.0.1:1/api as ann <a@x>; Ctrl-C stops" (text/serving 1 {:user/name "ann" :user/email "a@x"} nil)))
  (is (= (lines "Error: Used" "  a.clj: (f) (g)") (text/failed "Used" [{:path "a.clj" :text "(f)" :var "g"}])))
  (is (= "Error: Bad" (text/failed "Bad" nil))))

(deftest read-again
  (let [change {:change/id (apply str (repeat 32 "k")) :commit/id "c1"}]
    (is (str/starts-with? (text/reread change true) "Read again: change kkkkkkkkkkkk"))
    (is (= [false true] (map #(str/includes? (text/reread change %) "Nothing new was found") [true false])))))

(deftest changes-folded
  (is (= ["Squashed 1 change into" "Squashed 2 changes into"] (map text/squashed [1 2]))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.cli.text)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))
