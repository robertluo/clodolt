(ns robertluo.clodolt.web-test
  "The web client's pure parts, on the JVM: routes, state, actions and
  pages; and serving its files."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.api.schema :as schema]
            [robertluo.clodolt.web :as web]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]
            [sg.flybot.lasagna.pattern.schema :as pattern-schema]))

(def ^:private def-id #uuid "00000000-0000-0000-0000-000000000003")

(deftest routes
  (testing "a path and its page, both ways"
    (doseq [r [{:page :projects}
               {:page :log :project "clodolt"}
               {:page :ops :project "a-b_2"}
               {:page :change :project "t" :rev "kmoqtzuvwlxs"}
               {:page :change :project "t" :rev "main"}
               {:page :ns :project "t" :rev "main" :ns "a.core"}
               {:page :var :project "t" :rev "main" :ns "a.core" :name "->x?"}
               {:page :var :project "t" :rev "main" :ns "clojure.core" :name "/"}
               {:page :file :project "t" :rev "main" :path "src/a/core.clj"}
               {:page :asset :project "t" :rev "main" :path ".github/workflows/ci yml"}
               {:page :asset :project "t" :rev "main" :path "a.md" :at "b c"}
               {:page :file :project "t" :rev "main" :path "deps.edn" :at "L3"}
               {:page :history :of :var :project "t" :rev "main" :ns "a.core" :name "->x?"}
               {:page :history :of :ns :project "t" :rev "main" :ns "a.core"}
               {:page :history :of :asset :project "t" :rev "main" :path "docs/a b.md"}
               {:page :kind :project "t" :rev "main" :kind "tickets"}
               {:page :entity :project "t" :rev "main" :kind "tickets" :id (str def-id)}
               {:page :history :of :entity :project "t" :rev "main" :kind "tickets" :id (str def-id)}]]
      (is (= r (route/parse (route/path r))) (pr-str r))))
  (is (= :not-found (:page (route/parse "/p/t/c/main/k/tickets/1"))))
  (is (= {:page :projects} (route/parse "/?x=1#top")))
  (is (= {:page :log :project "t"} (route/parse "/p/t/")))
  (is (= :not-found (:page (route/parse "/p/Bad"))) "a project's name is lowercase")
  (is (= :not-found (:page (route/parse "/q/t"))))
  (is (= "/x/y" (route/path (route/parse "/x/y")))))

(defn- served-schema
  "A caller's schema as the client gets it: the Malli form, as sent."
  [projects admin?]
  (pattern-schema/form (schema/root projects admin?)))

(deftest roles-come-from-the-schema
  (is (= {"a" :admin "b" :member "c" :reader}
         (state/projects-of (served-schema {"a" :admin "b" :member "c" :reader} true))))
  (is (= {} (state/projects-of (served-schema {} false)))))

(def ^:private created #inst "2026-12-10T00:00:00Z")
(def ^:private main "kmoqtzuvwlxsabcdefklmnopqrstuvwx")
(def ^:private ns-id #uuid "00000000-0000-0000-0000-000000000001")
(def ^:private var-id #uuid "00000000-0000-0000-0000-000000000002")

(def ^:private definition
  {:definition/id def-id :definition/file "src/a/core.clj" :definition/vars [var-id]
   :definition/form {:node/kind :list :node/items [{:node/kind :symbol :symbol/name "defn"}
                                                    {:node/kind :name :name/var var-id}
                                                    {:node/kind :vector :node/items []}
                                                    {:node/kind :ref :ref/var var-id :ref/spelling :same-ns}]}})

(def ^:private w50 "The part of a list shown at first." {:first 50})

(defn- answer
  "What the server answers for data `k`: [ok? body]."
  [[kind :as k]]
  (case kind
    :schema [true {:schema (served-schema {"alpha" :admin "beta" :reader} false)}]
    :projects [true {'alpha {:project/name "alpha" :project/description "First" :project/created created :project/trusted? false}
                     'beta {:project/name "beta" :project/description "" :project/created created}}]
    :log [true {'changes [{:change/id main :change/parents [] :change/description "Import" :change/immutable? true
                           :change/branches ["main"] :change/author {:author/name "ann"}}]}]
    :ops [true {'ops []}]
    :branches [true {'branches [{:branch/name "main" :branch/change main :branch/protected? true}]}]
    :remotes [true {'remotes [{:remote/name "github" :remote/url "https://h/a.git" :remote/project "a" :remote/kind :git :remote/out #{"main"}
                               :remote/away {:why "no route" :since created} :remote/left {"old" "before the start"}
                               :remote/branches [{:branch/name "main" :branch/state :ahead :branch/ahead 2 :branch/behind 0 :branch/unsent {:change "kmoqtzuvwlxs" :why "rejected" :since created}}
                                                 {:branch/name "torn" :branch/state :none :branch/failing {:commit "0123456789" :why "EOF" :since created}}]}]}]
    :change [true (if (#{"main" "kmoqtzuvwlxs"} (nth k 2))
                    {'b nil 'c {:change/id main :change/parents [] :change/description "Import" :change/immutable? true}}
                    {'b nil 'c nil})]
    :code [true {'ns [{:ns/id ns-id :ns/name "a.core" :ns/file "src/a/core.clj" :ns/external? false :ns/requires []}]
                 'vs [{:var/id var-id :var/ns ns-id :var/name "run" :var/definition def-id}]
                 'fs [{:file/path "src/a/core.clj" :file/ns ns-id :file/order [ns-id def-id]}]}]
    :units [true {'d1 definition}]
    :definition [true {'d definition}]
    :refs [true {'r []}]
    :diff [true {'d {:diff/change main :diff/base nil :diff/entries []}}]
    :diff-units [true {'us [{:diff/collection :definitions :diff/status :added :diff/new definition}]}]
    :conflicts [true {'cs []}]
    :kinds [true {'ks []}]
    :untested [true {'u []}]
    :text [true {'t "(ns a.core)\n"}]
    :assets [true {'ai [{:asset/path "devenv.nix" :asset/size 5 :asset/executable? false}]}]
    :history [true {'h (if (= {:var/id var-id} (nth k 3))
                         [{:history/change main :history/base nil
                           :history/description "Import" :history/author {:author/name "ann"} :history/date created
                           :history/entries [{:diff/collection :definitions :diff/status :added :diff/new definition}]}]
                         [])}]
    :asset [true {'a (case (nth k 3)
                       "devenv.nix" {:asset/path "devenv.nix" :asset/content (.getBytes "{ pkgs }: {}") :asset/executable? false}
                       "data.bin" {:asset/path "data.bin" :asset/content (byte-array [0 1]) :asset/executable? false}
                       "logo.png" {:asset/path "logo.png" :asset/content (byte-array [-119 80 78 71 0 1]) :asset/executable? false}
                       nil)}]))

(defn- run
  "The state after the client asks for what the pages need, `answer`
  answering each, until nothing more is needed."
  ([s] (run s answer))
  ([s answer]
   (loop [s s, n 0]
     (let [s (state/dropped s (state/to-drop s))
           needed (state/to-fetch s)]
       (if (or (empty? needed) (> n 10))
         s
         (recur (reduce (fn [s k]
                          (let [[ok body] (answer k)]
                            (if ok (state/arrived s k body) (state/failed s k body))))
                        (state/fetching s needed)
                        needed)
                (inc n)))))))

(defn- texts
  "The text hiccup shows, attributes aside."
  [hiccup]
  (cond
    (string? hiccup) hiccup
    (and (vector? hiccup) (keyword? (first hiccup)))
    (texts (drop (if (map? (second hiccup)) 2 1) hiccup))
    (sequential? hiccup) (str/join (keep texts hiccup))
    :else nil))

(defn- page-at [path] (run (state/navigate state/initial (route/parse path))))

(deftest the-views-examples-hold
  (doseq [v (vals (ns-interns 'robertluo.clodolt.web.views)), [args expected] (:examples (meta v))]
    (is (= expected (apply @v args)) (str v args))))

(deftest pages-ask-for-what-they-show
  (testing "every request is a subscription but the schema"
    (doseq [k [[:log "p"] [:log "p" w50] [:ops "p" w50] [:diff-units "p" main w50] [:branches "p"] [:change "p" "main"] [:code "p" main] [:units "p" main "f" [def-id]] [:diff "p" main]]]
      (is (= :sub (first (state/request k))))))
  (testing "projects: the schema, then each project's entity"
    (let [s (page-at "/")
          page (texts (views/page s))]
      (is (empty? (:pending s)))
      (is (every? #(str/includes? page %) ["alpha" "First" "beta" "admin" "reader"]))
      (is (str/includes? (texts (views/page (assoc-in s [:data [:projects ["alpha" "beta"]] "beta" :project/unreadable] "Torn"))) "It cannot be read: Torn"))))
  (testing "the log"
    (let [page (texts (views/page (page-at "/p/alpha")))]
      (is (every? #(str/includes? page %) ["Import" "kmoqtzuvwlxs" "main" "Operations"]))
      (is (every? #(str/includes? page %) ["github" "https://h/a.git" "2 changes ahead" "does not answer" "no route" "01234567 could not be brought" "EOF" "before the start" "added to main here goes out" "Not sent from change kmoqtzuvwlxs on" "rejected"]))))
  (testing "a change by its branch: its code, what it changed"
    (let [s (page-at "/p/alpha/c/main")
          page (texts (views/page s))]
      (is (= #{[:schema] [:log "alpha" w50] [:branches "alpha"] [:change "alpha" "main"] [:code "alpha" main] [:assets "alpha" main] [:kinds "alpha" main]
               [:diff "alpha" main] [:diff-units "alpha" main w50] [:conflicts "alpha" main] [:untested "alpha" main]}
             (set (keys (:data s))))
          "the change graph of the left pane too")
      (is (every? #(str/includes? page %) ["Import" "added" "run" "a.core"]))
      (is (not (str/includes? page "src/a/core.clj")) "a namespace's file is how it exports, not an entry of its own")))
  (testing "a namespace: its units, in the file's order"
    (let [s (page-at "/p/alpha/c/main/ns/a.core")
          page (texts (views/page s))]
      (is (contains? (:data s) [:units "alpha" main "src/a/core.clj" [ns-id def-id]]))
      (is (str/includes? page "(defn run [] run)"))
      (is (not (re-find #"Edit|new\.namespace" (texts (views/page s)))) "nothing is written here")))
  (testing "a var: its definition and uses"
    (let [page (texts (views/page (page-at "/p/alpha/c/main/v/a.core/run")))]
      (is (str/includes? page "(defn run [] run)"))
      (is (str/includes? page "Nowhere"))))
  (testing "a file, as printed"
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/f/src/a/core.clj"))) "(ns a.core)")))
  (testing "what is not there"
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/nothing"))) "No change"))
    (is (str/includes? (texts (views/page (page-at "/p/gamma"))) "yours to see"))
    (is (= #{[:schema]} (set (keys (:data (page-at "/p/gamma"))))) "a project the caller cannot see is not asked for"))
  (testing "leaving a page stops what it needed"
    (let [s (page-at "/p/alpha/c/main/ns/a.core")
          s (state/navigate s (route/parse "/p/alpha"))]
      (is (contains? (state/to-drop s) [:code "alpha" main]))
      (is (= #{[:schema] [:log "alpha" w50] [:branches "alpha"] [:remotes "alpha"] [:projects ["alpha"]]} (set (keys (:data (run s))))))))
  (testing "a project from outside, until it is trusted"
    (let [s (page-at "/p/alpha")
          admin (assoc-in s [:data [:schema]] (served-schema {"alpha" :admin} true))
          trusted (assoc-in admin [:data [:projects ["alpha"]] "alpha" :project/trusted?] true)]
      (is (str/includes? (texts (views/page s)) "A server admin can"))
      (is (str/includes? (texts (views/page admin)) "Trust this project"))
      (is (not (str/includes? (texts (views/page trusted)) "another server")))
      (is (= {:projects {:alpha {:project {[{:project/name "alpha"} {:project/trusted? true}] '?project}}}}
             (:pattern (second (first (second (actions/act admin [:project/trust])))))))))
  (testing "files: a namespace's is how it exports, told with the namespace; EDN is data"
    (let [f {:file/path "src/a/core.clj" :file/dialect :clj :file/ns ns-id :file/head [] :file/order [ns-id def-id]}
          edn {:file/path "deps.edn" :file/dialect :edn :file/head []}
          diff [true {'d {:diff/change main :diff/base nil
                          :diff/entries [{:diff/collection :files :diff/status :changed
                                          :diff/old f :diff/new (assoc f :file/order [def-id ns-id])}
                                         {:diff/collection :files :diff/status :added :diff/new edn}
                                         {:diff/collection :assets :diff/status :changed
                                          :diff/old {:asset/path "devenv.nix" :asset/content (.getBytes "a\nb") :asset/executable? false}
                                          :diff/new {:asset/path "devenv.nix" :asset/content (.getBytes "a\nc") :asset/executable? true}}]}}]
          page (texts (views/page (run (state/navigate state/initial (route/parse "/p/alpha/c/main"))
                                       #(if (= :diff (first %)) diff (answer %)))))]
      (is (str/includes? page "a.core · definitions reordered"))
      (is (str/includes? page "Data files▸added deps.edn"))
      (is (str/includes? page "changed devenv.nix · now executable11 a2-b2+c") "a changed text file, by lines, numbered")
      (is (not (str/includes? page "src/a/core.clj")))))
  (testing "other files: listed by path without their bytes, each viewable"
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/ns/a.core"))) "devenv.nix"))
    (let [s (page-at "/p/alpha/c/main/a/devenv.nix")]
      (is (contains? (:data s) [:asset "alpha" main "devenv.nix"]))
      (is (str/includes? (texts (views/page s)) "{ pkgs }: {}")))
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/a/data.bin"))) "Not text"))
    (is (some #{[:img {:src "data:image/png;base64,iVBORwAB" :alt "logo.png"}]} (tree-seq coll? seq (views/page (page-at "/p/alpha/c/main/a/logo.png")))))
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/a/nope"))) "No such file")))
  (testing "history: each change that touched an item, with what it did to it"
    (let [s (page-at "/p/alpha/c/main/h/v/a.core/run")
          page (texts (views/page s))]
      (is (contains? (:data s) [:history "alpha" main {:var/id var-id} w50]) "looked up by the var's id")
      (is (every? #(str/includes? page %) ["History of" "Import" "added run" "(defn run [] run)"])))
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/h/a/devenv.nix"))) "No change before this one touched it"))
    (is (str/includes? (texts (views/page (page-at "/p/alpha/c/main/v/a.core/run"))) "History") "linked from the var"))
  (testing "two panes: the project or a change on the left, what is chosen on the right"
    (let [s (page-at "/p/alpha/c/main/ns/a.core")
          side (fn [s] (texts (some #(when (and (vector? %) (= :aside.pane.side (first %))) %) (tree-seq sequential? seq (views/page s)))))
          to (fn [s path] (state/navigate s (route/parse path)))
          does (fn [s action] (first (actions/act s action)))]
      (is (str/includes? (side s) "‹ Changes") "beside what is in a change, that change")
      (is (every? (partial str/includes? (side s)) ["Files" "core.clj" (subs main 0 8)]))
      (is (not (str/includes? (side s) "Operations")))
      (doseq [path ["/p/alpha" "/p/alpha/ops" "/p/alpha/c/main"] :let [t (side (page-at path))]]
        (is (and (str/includes? t "Operations") (not (str/includes? t "Files"))) path))
      (let [back (does s [:ui/set :pane :project])]
        (is (str/includes? (side back) "Operations") "back to the changes")
        (is (str/includes? (side (to back "/p/alpha/c/main/v/a.core/run")) "‹ Changes") "until something in a change is opened"))
      (let [c (page-at "/p/alpha/c/main"), in (does c [:ui/set :pane :change])]
        (is (str/includes? (texts (views/page c)) "Browse files"))
        (is (str/includes? (side in) "Files") "a change's files, beside what is said of it")
        (is (not (str/includes? (texts (views/page in)) "Browse files")))
        (is (str/includes? (side (does in [:log/pick :merge main])) "Operations") "a change is picked among all"))
      (let [[s fx] (actions/act (page-at "/p/alpha") [:log/select main])]
        (is (= [[:navigate {:page :change :project "alpha" :rev main}]] fx) "a change chosen opens on the right")
        (is (str/includes? (side (to s (str "/p/alpha/c/" main))) "Operations") "and the graph stays on the left"))
      (let [[s] (actions/act s [:tree/open "src/a/core.clj" false])]
        (is (str/includes? (texts (views/page s)) "core.clj"))
        (is (not (str/includes? (texts (views/page s)) "core.cljrun")) "a file folds"))
      (is (str/includes? (texts (views/page s)) "core.cljrun") "and is open where the page is of it")
      (is (not (str/includes? (side (does (page-at "/p/alpha/c/main") [:ui/set :pane :change])) "core.clj")) "directories are closed at first")))
  (testing "a failure shows, and is asked for again on retry"
    (let [fail (fn [k] (if (= :projects (first k)) [false {:code :forbidden :reason "No" :status 403}] (answer k)))
          s (run (state/navigate state/initial {:page :projects}) fail)]
      (is (= :forbidden (get-in s [:errors [:projects ["alpha" "beta"]] :code])))
      (is (str/includes? (texts (views/page s)) "No"))
      (is (contains? (state/to-fetch (state/retry s)) [:projects ["alpha" "beta"]])))))

(defn- written
  "The patterns action `a` writes, from state `s`."
  [s a]
  (for [[kind {:keys [pattern]}] (second (actions/act s a)) :when (= :write kind)] pattern))

(deftest history-actions-write-the-api
  (let [s (page-at "/p/alpha")
        at #(hash-map :projects {:alpha %})]
    (is (= [(at {:changes {[nil {:change/parents [main]}] '?changes}})] (written s [:history/new [main] false])))
    (is (= [(at {:changes {[{:change/id "x"} {:change/description "Hi"}] '?changes}})] (written s [:history/describe "x" " Hi "])))
    (is (= [(at {:operations {[nil {:op/kind :squash :op/change "x"}] '?operations}})] (written s [:history/squash "x"])))
    (is (= [(at {:changes {[{:change/id "x"} {:change/parents [main]}] '?changes}})] (written s [:history/rebase "x" main])))
    (is (= [(at {:branches {[nil {:branch/name "f" :branch/change "x"}] '?branches}})] (written s [:branch/set "f" "x" false])))
    (is (= [(at {:branches {[{:branch/name "f"} {:branch/change "x"}] '?branches}})] (written s [:branch/set "f" "x" true])))
    (is (= [(at {:operations {[nil {:op/kind :undo}] '?operations}})] (written s [:ops/undo])))
    (testing "picking a change to rebase onto"
      (let [[s] (actions/act s [:log/pick :rebase "x"])]
        (is (= [(at {:changes {[{:change/id "x"} {:change/parents [main]}] '?changes}})] (written s [:log/select main])))))
    (testing "picking a change to squash down to"
      (let [[a b c d] (map #(apply str (repeat 32 %)) "klmn")
            change (fn [id & parents] {:change/id id :change/parents (vec parents)})
            [s] (actions/act (assoc-in s [:data [:log "alpha"]] [(change d c main) (change c b) (change b a) (change a main) (change main)])
                             [:log/pick :squash c])]
        (is (= [(at {:operations {[nil {:op/kind :transact :op/description "Squash 2 changes up to mmmmmmmmmmmm into kkkkkkkkkkkk"
                                        :op/effects [[:operations nil {:op/kind :squash :op/change c}]
                                                     [:operations nil {:op/kind :squash :op/change b}]]}]
                                  '?operations}})]
               (written s [:log/select a])))
        (is (str/includes? (texts (views/page s)) "Pick the change to fold mmmmmmmmmmmm into"))
        (let [[t fx] (actions/act s [:log/select d])]
          (is (= [] fx) "not one under it")
          (is (str/includes? (pr-str (:toasts t)) "pick a change under this one")))
        (is (= [] (written s [:history/squash-line b d])) "nor through a merge")))
    (testing "abandoning asks first"
      (let [[s fx] (actions/act s [:confirm [:history/abandon "x"]])]
        (is (empty? fx))
        (is (= [(at {:changes {[{:change/id "x"} nil] '?changes}})] (written s [:confirm [:history/abandon "x"]])))))
    (testing "Enter in a text input does what its button does"
      (let [[s] (actions/act s [:ui/set :branch "g"])]
        (is (= [(at {:branches {[nil {:branch/name "g" :branch/change "x"}] '?branches}})]
               (written s [:ui/enter {:key "Enter"} :branch [:branch/set :ui/value "x" false]])))))
    (testing "a new change, opened"
      (let [[_ fx] (actions/act s [:wrote "New change" {'changes {:change/id "y"}} [:history/made true]])]
        (is (= [[:navigate {:page :change :project "alpha" :rev "y"}]] fx))))))

(deftest serving-the-client
  (let [req (fn [uri accept] (web/handler {:request-method :get :uri uri :headers {"accept" accept}}))]
    (is (= "text/css" (get-in (req "/css/clodolt.css" "*/*") [:headers "Content-Type"])))
    (testing "a client route asking for HTML gets the page"
      (doseq [uri ["/" "/p/t" "/no/such/page"]]
        (let [r (req uri "text/html,application/xhtml+xml")]
          (is (= 200 (:status r)) uri)
          (is (str/starts-with? (get-in r [:headers "Content-Type"]) "text/html") uri))))
    (testing "a browser asks each time, and is told when it has it"
      (let [{:keys [headers]} (req "/css/clodolt.css" "*/*")]
        (is (= "no-cache" (headers "Cache-Control")))
        (is (= 304 (:status (web/handler {:request-method :get :uri "/css/clodolt.css"
                                          :headers {"if-modified-since" (headers "Last-Modified")}}))))))
    (is (nil? (req "/no/such/thing" "application/json")) "nothing else is the client's")
    (is (nil? (web/handler {:request-method :post :uri "/" :headers {"accept" "text/html"}})))))

(deftest what-operations-did
  (let [other "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk"
        op (fn [id change at] {:op/id id :op/kind :amend :op/user "ann" :op/description id :op/time created :op/change change :op/branches {"main" at}})
        s (run (state/navigate state/initial (route/parse "/p/alpha/ops"))
               (fn [[kind _ ids :as k]]
                 (case kind
                   :ops [true {'ops [(op "third" main main) (op "second" main main) (op "first" other other)]}]
                   :there [true (into {} (map-indexed (fn [i id] [(symbol (str "c" i)) (when (= main id) {:change/id main})])) ids)]
                   (answer k))))
        said (texts (views/page s))]
    (is (= {:changes {{:change/id "a"} '?c0 {:change/id "b"} '?c1}} (get-in (second (state/request [:there "p" ["a" "b"]])) [:projects :p])))
    (is (= [[] [["main" other main]] [["main" nil other]]] (map :moves (:items (state/operations s)))))
    (is (= [false true] (map #(state/gone? s %) [main other])))
    (is (= 1 (count (re-seq #"now" said))) "the newest is how the project is")
    (is (= 2 (count (re-seq #"Restore" said))) "which is not to be restored")
    (is (str/includes? said "made at"))))

(deftest a-row-is-as-wide-as-its-lanes
  (let [change (fn [id & parents] {:change/id id :change/parents (vec parents) :change/description id})
        s (run (state/navigate state/initial (route/parse "/p/alpha"))
               (fn [[kind :as k]] (if (= :log kind) [true {'changes [(change "c1" "a") (change "c2" "a") (change "c3" "a") (change "a")]}] (answer k))))]
    (is (= [16 32 32 16] (keep #(when (and (vector? %) (= :svg.graph (first %))) (:width (second %))) (tree-seq sequential? seq (views/page s)))))))

(deftest a-line-of-changes-and-one-found
  (let [x "kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk"
        served (fn [[kind :as k]] (if (= :found kind) [true {'changes [{:change/id x :change/parents [main] :change/description "Cut the *tail*"}]}] (answer k)))
        does (fn [s & actions] (run (reduce (fn [s a] (first (actions/act s a))) s actions) served))
        side (fn [s] (texts (second (some #(when (= :div.panes (first %)) %) (filter vector? (views/page s))))))
        at (fn [path] (run (state/navigate state/initial (route/parse path)) served))]
    (is (= '{:changes/found {{:branch/name "b"} [(?changes* :take 51) ?_*]} :totals {{:total/of :changes/found :branch/name "b"} ?total}} (get-in (second (state/request [:found "p" {:branch/name "b"} w50])) [:projects :p])))
    (testing "a line chosen on the left"
      (let [s (does (at "/p/alpha") [:log/line "branch main"])]
        (is (= #{[:found "alpha" {:branch/name "main"} w50]} (set (filter (comp #{:log :found} first) (keys (:data s))))) "is all that is asked for")
        (is (str/includes? (side s) "Cut the tail"))
        (is (str/includes? (side (run (state/navigate s (route/parse "/p/alpha/c/main")) served)) "Cut the tail") "stays as another change is opened")
        (is (str/includes? (side (does s [:log/line ""])) "Import"))
        (is (nil? (:line (:ui (state/navigate s (route/parse "/p/beta"))))) "and is of this project")))
    (testing "the change shown has one"
      (let [s (at "/p/alpha/c/main")]
        (is (str/includes? (texts (views/page s)) "Show its line"))
        (is (not (str/includes? (texts (views/page (does s [:log/line (str "change " main)]))) "Show its line")))))
    (testing "the search box beside the changes finds one"
      (let [hits (fn [s] (texts (views/page (assoc-in s [:route :page] :ops)))), s (does (at "/p/alpha") [:ui/set :search "cut"])]
        (is (contains? (:data s) [:found "alpha" {:change/matching "cut"} {:first 12}]))
        (is (str/includes? (hits s) "Cut the tail kkkkkkkk"))
        (is (= [[:navigate {:page :change :project "alpha" :rev x}]] (second (actions/act s [:log/select x]))))
        (is (not-any? #(= :found (first %)) (state/needs (does (at "/p/alpha") [:ui/set :search "c"]))) "a letter is too little")
        (is (not-any? #(= :found (first %)) (state/needs (does (at "/p/alpha/c/main/v/a.core/run") [:ui/set :search "cut"]))) "beside what is in a change, that")
        (is (str/includes? (texts (views/page (run (first (actions/act (at "/p/alpha") [:ui/set :search "zz"])) (fn [[k :as q]] (if (= :found k) [true {'changes []}] (answer q)))))) "Nothing is found"))))
    (testing "the examples"
      (doseq [v (vals (ns-interns 'robertluo.clodolt.web.graph)), [args expected] (:examples (meta v))] (is (= expected (apply @v args)) (str v " " args))))))

(deftest a-part-of-a-list
  (let [ops (fn [n] (for [i (range n)] {:op/id (str "op-number-" i) :op/kind :edit :op/user "ann" :op/description (str "Did <" i ">") :op/time created :op/branches {}}))
        served (fn [n] (fn [[kind _ w :as k]] (if (= :ops kind) [true {'ops (take (inc (:first w)) (ops n))}] (answer k))))
        shown (fn [s] (count (re-seq #"Did <" (texts (views/page s)))))
        offers? (fn [s] (str/includes? (texts (views/page s)) "Show more"))
        at (fn [n] (run (state/navigate state/initial (route/parse "/p/alpha/ops")) (served n)))
        k [:ops "alpha"], more (fn [s] (first (actions/act s [:list/more k])))]
    (is (= '{:operations [(?ops* :take 51) ?_*] :totals {{:total/of :operations} ?total}} (get-in (second (state/request (conj k w50))) [:projects :alpha])) "one more than is shown is asked for")
    (is (= [[50 false] [50 true] [3 false]] (map (juxt shown offers?) (map at [50 51 3]))))
    (testing "how many there are"
      (let [says (fn [s] (re-find #"\d+(?: of \d+)? shown" (texts (views/page s))))
            told (fn [n total] (run (state/navigate state/initial (route/parse "/p/alpha/ops"))
                                    (fn [[kind _ w :as k]] (if (= :ops kind) [true {'ops (take (inc (:first w)) (ops n)) 'total total}] (answer k)))))
            s (told 120 120)]
        (is (= ["50 of 120 shown" "50 shown" nil] (map says [s (at 120) (told 3 3)])) "where it is known, and there is more")
        (is (= "50 of 120 shown" (says (more s))) "while more is waited for")
        (is (= {} (:totals (state/dropped s [(conj k w50)]))))
        (is (= 52 (:total (state/part s [:units "x"] (range 52)))) "what is here whole is counted")))
    (testing "more of it"
      (let [s (more (at 120))]
        (is (= #{[:ops "alpha" {:first 100}]} (state/to-fetch s)))
        (is (= #{} (state/to-drop s)) "what is here stays until it comes")
        (is (= [50 true] [(shown s) (str/includes? (texts (views/page s)) "Loading")]))
        (is (= "Did <x>" (:op/description (first (:items (state/listed (state/arrived s (conj k w50) {'ops [{:op/description "Did <x>"}]}) k))))) "and follows what is done")
        (is (re-find #"Did <49>.{0,20}NoTry again" (texts (views/page (state/failed s (conj k {:first 100}) {:reason "No"})))) "or why it does not")
        (let [wide (run s (served 120))]
          (is (= [100 true] [(shown wide) (offers? wide)]))
          (is (not (contains? (:data wide) (conj k w50))) "the part it had is let go")
          (is (= [120 false] ((juxt shown offers?) (run (more wide) (served 120))))))
        (is (= {} (:more (:ui (state/navigate s (route/parse "/p/alpha"))))) "from the start again on another page")))
    (testing "of the changes on the left, which stay as many"
      (let [s (first (actions/act (at 3) [:list/more [:log "alpha"]]))]
        (is (contains? (state/needs (state/navigate s (route/parse "/p/alpha/c/main"))) [:log "alpha" {:first 100}]))))
    (testing "all the changes, where the page takes them"
      (is (contains? (state/needs (first (actions/act (at 3) [:log/pick :squash main]))) [:log "alpha"]) "to go down the line to one")
      (let [twice (for [c ["1111111a" "2222222b"]] {:change/id "x" :change/commit c :change/parents []})
            s (run (state/navigate state/initial (route/parse "/p/alpha/c/x")) (fn [k] (if (= [:log "alpha"] k) [true {'changes twice}] (answer k))))]
        (is (str/includes? (texts (views/page s)) "Several versions") "to say what is not to be opened, however long ago")))
    (testing "of a list that is here"
      (is (= [[[0 1 2] false] [50 true]] [(let [p (state/part state/initial [:x] (range 3))] [(:items p) (:more? p)]) (let [p (state/part state/initial [:x] (range 60))] [(count (:items p)) (:more? p)])])))
    (testing "every example"
      (doseq [v (vals (ns-interns 'robertluo.clodolt.web.state)), [args expected] (:examples (meta v))] (is (= expected (apply @v args)) (str v " " args))))))
