(ns robertluo.clodolt.cli.command-test
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [robertluo.clodolt.cli.command :as command]))

(defn- asked [s] (command/asked (when-not (str/blank? s) (str/split s #" "))))

(deftest what-is-asked-for
  (are [s command args opts] (= {:command command :args args :opts opts} (asked s))
    "import d --branch b --expand" "import" ["d"] {:branch "b" :expand? true}
    "log" "log" [] {}
    "new a" "new" ["a"] {}
    "new a b -m M" "new" ["a" "b"] {:message "M"}
    "--user u describe a --email e -m M" "describe" ["a"] {:user "u" :email "e" :message "M"}
    "op log --limit 3" "op log" [] {:limit 3}
    "op restore x" "op restore" ["x"] {}
    "export a d --server s --project p" "export" ["a" "d"] {:server "s" :project "p"}
    "export a d --project p" "export" ["a" "d"] {:project "p"}
    "remote" "remote" [] {}
    "remote n u --project p" "remote" ["n" "u"] {:project "p"}
    "remote n u --git c --at r" "remote" ["n" "u"] {:git-commit "c" :at "r"}
    "remote n --branches a,b/c" "remote" ["n"] {:branches #{"a" "b/c"}}
    "remote n --branches *" "remote" ["n"] {:branches :all}
    "remote n --out a,b" "remote" ["n"] {:out #{"a" "b"}}
    "remote n --out a --yes" "remote" ["n"] {:out #{"a"} :yes? true}
    "sync d --server s" "sync" ["d"] {:server "s"}
    "push --remote r" "push" [] {:remote "r"}
    "serve --port 0" "serve" [] {:port 0})
  (testing "nothing there is"
    (are [s] (= {:usage command/usage} (asked s))
      "" "nope" "import" "import a b" "log x" "new" "new a b c" "describe x" "op" "op nope" "op log x" "op restore" "undo x" "remote n u v" "serve x"))
  (testing "it says what is wrong"
    (are [s why] (= (str why "\n\n" command/usage) (:usage (asked s)))
      "describe x -m" "-m needs a value"
      "op log --limit many" "--limit needs a value"
      "export x y --server s" "--server needs --project"
      "link x y --server s" "--server needs --project"
      "remote n" "remote <name> needs --branches or --out"
      "remote n u" "remote needs --project, or --git"))
  (testing "every command is told of"
    (doseq [c (keys @#'command/commands)] (is (str/includes? command/usage (str "\n  " c)) c))))

(deftest who-it-is-done-by
  (let [who (fn [opts & [email-of]] ((juxt :user/name :user/email) (command/identity-of opts "sys" email-of)))
        git (constantly "git@x")]
    (is (= ["sys" "git@x"] (who {} git)))
    (is (= ["ann" "ann@x"] (who {:user "ann" :email "ann@x"} #(throw (ex-info "Asked" {})))) "asked only when there is a need")
    (is (= ["ann" "git@x"] (who {:user "ann"} git)))
    (is (= ["ann" "ann@localhost"] (who {:user "ann"} (constantly nil)) (who {:user "ann"})))))

(deftest a-line-of-changes
  (is (= ["a" "b"] (command/line-of "a..b")))
  (is (= [nil nil nil nil] (map command/line-of ["a" "a.b" "a.." "..b"]))))

(deftest effects
  (is (= [[:changes nil {:change/id :new :change/parents ["a" "b"]}]] (command/new-change ["a" "b"] nil)))
  (is (= [[:changes nil {:change/id :new :change/parents ["a"] :change/description "M"}]] (command/new-change ["a"] "M")))
  (is (= [[:changes {:change/id "x"} {:change/description "M"}]] (command/describe "x" "M")))
  (is (= [[:changes {:change/id "x"} nil]] (command/abandon "x")))
  (is (= [[:changes {:change/id "x"} {:change/parents ["y"]}]] (command/rebase "x" "y")))
  (is (= [[:operations nil {:op/kind :squash :op/change "x"}]] (command/squash "x")))
  (is (= [[:changes nil {:change/id :new :change/parents ["x"] :change/description "Read the code again"}]
          [:operations nil {:op/kind :reread :op/change :new}]] (command/reread "x")))
  (is (= [[:operations nil {:op/kind :undo}]] (command/undo)))
  (is (= [[:operations nil {:op/kind :restore :op/restores "o"}]] (command/restore "o")))
  (is (= [[:branches {:branch/name "b"} {:branch/change "x"}]] (command/branch "b" true "x")))
  (is (= [[:branches nil {:branch/name "b" :branch/change "x"}]] (command/branch "b" false "x")))
  (is (= {:tx-data [[:changes nil {:change/id :new :change/parents ["main" "t"] :change/description "Merge t into main"}]
                    [:branches {:branch/name "main"} {:branch/change :new}]]
          :tx-meta {:description "Merge t into main"}} (command/merge-into "main" "t")))
  (is (= [[:project {:project/name "h"} {:project/remotes {"o" 1 "b" {:url "u" :project "p"}}}]] (command/remote "h" {"o" 1} "b" "u" "p"))))

(deftest the-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.cli.command)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v " " args))))

(deftest backups
  (is (= ["backup" ["/d"]] ((juxt :command :args) (command/asked ["backup" "/d"]))))
  (is (= ["backup restore" ["/d" "p" "n"]] ((juxt :command :args) (command/asked ["backup" "restore" "/d" "p" "n"]))))
  (is (:usage (command/asked ["backup" "restore" "/d"])))
  (is (= {:backup "http://a" :takes-backups "/d"} (:opts (command/asked ["serve" "--backup" "http://a" "--takes-backups" "/d"]))))
  (is (thrown-with-msg? Exception #"No project" (command/backed-up "x" [] [])))
  (is (thrown-with-msg? Exception #"exists" (command/restored-from {} "a" nil [{:project/name "a"}])))
  (is (thrown-with-msg? Exception #"Not a project name" (command/restored-from {} "A b" nil []))))
