(ns robertluo.clodolt.cli.text
  "What the clodolt command says of what it did: pure, text and lines of it from
  what the API answered."
  (:require [clojure.string :as str]))

(defn short-change [id] (subs id 0 (min 12 (count id))))

(defn lines [& parts] (str/join "\n" (flatten (remove nil? parts))))

;; ---------------------------------------------------------------------------
;; What there is to look at

(defn- conflict-lines [conflicts]
  (for [{:keys [kind subject tag]} conflicts]
    (str "Conflict (" (name kind) ") " subject ": " tag)))

(defn- stale-lines [stale]
  (for [{:keys [name file side uses]} stale, {used :name how :how} uses]
    (str (if (how :arguments) "Check: " "Note: ") name " (" file "), added in " (short-change side) ", uses " used
         (if (how :arguments) ", whose arguments changed elsewhere" ", whose body changed elsewhere"))))

(defn- violation-lines [violations]
  (for [{:keys [name why found error check state]} violations
        line (concat
               (when error [(if check (str "\"" name "\" cannot be told: " error) (str "the rule of \"" name "\" is wrong: " error))])
               (when (= :unknown state) [(str "what \"" name "\" finds is not worked out yet")])
               (for [{:keys [file with] item :name} found]
                 (str item (when file (str " (" file ")")) " is against \"" name "\"" (when with (str ", by " (str/join ", " with)))
                      (when-not (str/blank? why) (str ": " (first (str/split-lines why)))))))]
    (str "Decided: " line)))

(defn open-lines
  "What there is to look at in a change: its conflicts, its stale uses, what it
  adds that a decision is against."
  [{:keys [conflicts stale violations]}]
  (concat (conflict-lines conflicts) (stale-lines stale) (violation-lines violations)))

(defn status [{:keys [conflicts] :as open}]
  (lines (when (empty? conflicts) "No conflicts") (open-lines open)))

(defn checked
  "The exit code and text for what a directory's decisions are against, and
  what its docs name that is not there (`clodolt/dead-names`), which fails
  nothing; nor does a check, which a directory has none of."
  {:examples {[[{:name "proved" :enforced? true :check :p :state :unknown :found []}] []]
              [0 "Decided: what \"proved\" finds is not worked out yet"]
              [[] []] [0 "Nothing is against what is decided"]
              [[] [{:name "a.md: A" :names ["u/f" "u/g"]}]] [0 "Nothing is against what is decided\nNot there, named in a.md: A: u/f, u/g"]}}
  [violations dead]
  [(if (some #(and (:enforced? %) (not= :unknown (:state %))) violations) 1 0)
   (str/join "\n" (concat (if (seq violations) [(lines (violation-lines violations))] ["Nothing is against what is decided"])
                          (for [{:keys [name names]} dead] (str "Not there, named in " name ": " (str/join ", " names)))))])

(defn rebased-lines
  "The stale uses, of all in a project `before` and `after`, that were made in
  other changes than `id`: they were rebased."
  [before after id]
  (for [[change stale] (group-by :change (remove (set before) after))
        :when (not= id change)
        line (stale-lines stale)]
    (str "In change " (short-change change) ", rebased: " line)))

;; ---------------------------------------------------------------------------
;; Changes and operations

(defn moved-lines [moves]
  (for [[br from to] moves]
    (str "  " br ": " (if from (subs from 0 8) "(none)") " -> " (if to (subs to 0 8) "(none)"))))

(defn done
  "That `verb` was done to a change, and `more` lines."
  [verb {:change/keys [id commit]} & more]
  (lines (str verb " change " (short-change id) (when commit (str ", commit " commit))) more))

(defn reread
  "That code was read again in `change`, and whether something is `new?` in it."
  [change new?]
  (done "Read again:" change (when-not new? "Nothing new was found: it can be abandoned")))

(defn squashed
  "That `n` changes were folded, before into which."
  [n]
  (str "Squashed " n (if (= 1 n) " change" " changes") " into"))

(defn rewritten
  "That `verb` was done to a change, and the stale uses it made: in it, of those
  there, {:in :all}, `before` and `after`, and in the others."
  [verb {:change/keys [id] :as change} before after]
  (done verb change (stale-lines (remove (set (:in before)) (:in after))) (rebased-lines (:all before) (:all after) id)))

(defn log [changes]
  (str/join "\n" (for [{:keys [change commit description branches immutable?]} changes]
                   (str (if immutable? "◆ " "○ ") (short-change change) " " (subs commit 0 8)
                        (when (seq branches) (str " " (str/join " " branches)))
                        "\n  " (if (str/blank? description) "(no description)" (first (str/split-lines description)))))))

(defn- local-time [^java.time.Instant t]
  (some-> t (.atZone (java.time.ZoneId/systemDefault)) .toLocalDateTime (.withNano 0) str (str/replace "T" " ")))

(defn op-log [ops]
  (str/join "\n" (for [{:keys [id description user time changes]} ops]
                   (str/join "\n" (concat [(str (subs id 0 8) "  " (local-time time) "  " user "\n  " description)]
                                          (map #(str "  " %) (moved-lines changes)))))))

(defn- point-line [{:backup/keys [id name at projects]}]
  (str id "  " (local-time (.toInstant ^java.util.Date at)) "  "
       (if projects (str "server: " (if (seq projects) (str/join ", " (sort (map :backup/name (vals projects)))) "no projects")) (str "project " name))))

(defn points [ps] (if (seq ps) (str/join "\n" (map point-line ps)) "No backups"))

(defn backed-up
  "What `backup` did, `besides` being the databases no project is in."
  [{:keys [backup copied]} besides]
  (lines (if (pos? copied) (str "Backed up, " copied " files new:") "Nothing changed since:")
         (str "  " (point-line backup))
         (when (seq besides) (str "Not in it, being in no project: " (str/join ", " besides) ". Name one to back it up"))))

(defn kept-up
  "What is said of a backup made while serving, or of one that could not be."
  {:examples {[{:failed "No"}] "NOT backed up: No"}}
  [{:keys [failed backup copied]}]
  (if failed (str "NOT backed up: " failed) (str "Backed up, " copied " files new: " (point-line backup))))

(defn restored-server
  "`projects` are nil to one who is not its admin."
  {:examples {["p" [{:project/name "b"} {:project/name "a"}]] "Restored the server of p: a, b", ["p" nil] "Restored the server of p"}}
  [id projects]
  (str "Restored the server of " id (when (seq projects) (str ": " (str/join ", " (sort (map :project/name projects)))))))

(defn sound
  "The exit code and text for what of a point is `unsound`."
  {:examples {["p" nil] [0 "All of p is there, as it was"]
              ["p" {:log? true}] [1 "Damaged in p:\n  its history"]
              ["p" {"d" {:commits ["c1"] :files ["f"]}}] [1 "Damaged in p:\n  database d: 1 commits, 1 files"]}}
  [id unsound]
  (let [said (fn [{:keys [commits files log?]}]
               (str/join ", " (remove nil? [(when log? "its history") (when commits (str (count commits) " commits")) (when files (str (count files) " files"))])))]
    (cond (nil? unsound) [0 (str "All of " id " is there, as it was")]
          (some string? (keys unsound)) [1 (lines (str "Damaged in " id ":") (for [[d u] unsound] (str "  database " d ": " (said u))))]
          :else [1 (lines (str "Damaged in " id ":") (str "  " (said unsound)))])))

(defn undone
  "What the undo or restore that is the first of `ops` did: `verb` says it of the
  operation it was about."
  [verb [{:keys [undoes restores changes]} :as ops]]
  (let [about (some #(when (= (or undoes restores) (:id %)) %) ops)]
    (lines (str verb " " (subs (:id about) 0 8) ": " (:description about)) (moved-lines changes))))

;; ---------------------------------------------------------------------------
;; Directories

(defn- unread "Lines on `libraries` that could not be told." [libraries]
  (when (seq libraries)
    (cons "Libraries not known (code in calls to them is left as text, which no rename reaches):" (map #(str "  " %) libraries))))

(defn- filed
  "What a report says of files that are entities: `:parts`, `:left`."
  {:examples {[{:parts [["a.md: A" "b.md: B"]] :left ["c.md"]}] ["Taken for the same: a.md: A -> b.md: B" "Left as a plain file, for its format does not read it: c.md"], [{}] []}}
  [{:keys [parts left]}]
  (concat (for [[a b] parts] (str "Taken for the same: " a " -> " b))
          (for [p left] (str "Left as a plain file, for its format does not read it: " p))))

(defn imported [change {:keys [files assets units nodes expansion-errors libraries-unread] :as report}]
  (str (format "Imported %d Clojure files (%d units, %d nodes) and %d other files as change %s" files units nodes assets (short-change change))
       (when (seq expansion-errors)
         (str "\nNot expanded (left as the static rules have them):\n  " (str/join "\n  " expansion-errors)))
       (str/join (map #(str "\n" %) (concat (filed report) (unread libraries-unread))))))

(defn viewed [dir change] (str dir " is a view of change " (short-change change)))

(defn checked-out [dir change written]
  (lines (str (viewed dir change) ", " (count written) " files written") (map #(str "  " %) written)))

(defn- what-changed
  "What a sync wrote, in words: units of code, unless there is only something
  else."
  {:examples {[{:changed 0 :added 0 :removed 0} nil] "0 units changed, 0 added, 0 removed"
              [{:changed 0 :added 0 :removed 0} {:tickets {:changed 1 :added 2} :assets {:removed 1}}] "other files: 1 removed; tickets: 1 changed, 2 added"
              [{:changed 1 :added 0 :removed 0} {:kinds {:changed 1}}] "1 units changed, 0 added, 0 removed; kinds: 1 changed"}}
  [{:keys [changed added removed]} besides]
  (str/join "; " (concat (when (or (empty? besides) (some pos? [changed added removed]))
                           [(format "%d units changed, %d added, %d removed" changed added removed)])
                         (sort (for [[what how] besides]
                                 (str (if (= :assets what) "other files" (name what)) ": "
                                      (str/join ", " (for [k [:changed :added :removed] :when (how k)] (str (how k) " " (name k))))))))))

(defn synced
  "What bringing a view's edits did: the report of `clodolt/edits`, what
  became of the change, and `:open`, lines."
  [{:keys [change commit renamed namespaces-renamed ambiguous units written expansion-errors libraries-unread
                          conflicts moved? open besides] :as report}]
  (str/join "\n" (concat
                  [(if commit
                     (format "Synced into change %s: %s. Commit %s" (short-change change) (what-changed units besides) commit)
                     "Nothing changed")]
                  (for [[a b] (concat namespaces-renamed renamed)] (str "Renamed " a " -> " b))
                  (for [[a b] ambiguous] (str "Not taken as a rename (ambiguous): " a " -> " b))
                  (filed report)
                  (when (pos? (:re-resolved units 0)) [(str (:re-resolved units) " units re-resolved (a macro they use changed)")])
                  (when (pos? (:resolved conflicts 0)) [(str (:resolved conflicts) " conflicts resolved")])
                  (when moved? ["The change was rewritten since export: merged into it"])
                  open
                  (for [p written] (str "Rewritten in the view: " p))
                  (for [e expansion-errors] (str "Not expanded: " e))
                  (unread libraries-unread))))

;; ---------------------------------------------------------------------------
;; Projects elsewhere

(defn- left-alone [left] (for [[b why] (sort left)] (str "  " b " is not followed: " why)))

(defn- not-brought "What of branch `b` could not be brought, `failing` telling it." [b {:keys [commit why since]}]
  (str "  " b " is further there: " (subs commit 0 (min 8 (count commit))) " could not be brought, since " (local-time (.toInstant ^java.util.Date since)) ": " why))

(defn fetched
  "What a fetch from `remote` brought; `:passed`, `:failing`, `:left` and
  `:unread` are of a Git repository."
  [remote {:keys [commits branches passed failing left withdrawn] :as report}]
  (lines (str "Got " commits " commits")
         (for [[sha why] (sort passed) :when (not-any? #(= sha (:commit %)) (vals failing))]
           (str "  Passed over " (subs sha 0 (min 8 (count sha))) ", a later one stands for it: " why))
         (for [[b how] (sort failing)] (not-brought b how))
         (left-alone left)
         (for [b (sort withdrawn)] (str "  " b " was deleted there: it goes out no more"))
         (for [{:keys [branch commit local rewritten?]} branches]
           (str "  " branch "@" remote " " (subs commit 0 8) (when rewritten? ", rewritten there") ": "
                (case local
                  :same (str branch " is the same")
                  :moved (str branch " moved along")
                  :ahead (str branch " is ahead: push it")
                  :diverged (str branch " went on here too: merge " branch "@" remote " into it")
                  :untracked (str "no branch " branch " here"))))
         (unread (:unread report))))

(defn- not-sent "What of branch `b` did not go out, `unsent` telling it." [b {:keys [change why since]}]
  (str "  " b " did not go out from change " (subs change 0 (min 12 (count change))) " on, since " (local-time (.toInstant ^java.util.Date since)) ": " why))

(defn sent-out
  "What was sent to a Git repository."
  {:examples {[nil] "Nothing to push", [{:sent [{:branch "a" :commits 2 :to "0123456789"}] :unsent {}}] "Sent 2 commits of a: it is at 01234567 there"}}
  [{:keys [sent unsent]}]
  (or (not-empty (lines (for [{:keys [branch commits to]} sent]
                          (str "Sent " commits (if (= 1 commits) " commit" " commits") " of " branch ": it is at " (subs to 0 (min 8 (count to))) " there"))
                        (for [[b how] (sort-by key unsent)] (not-sent b how))))
      "Nothing to push"))

(defn would-go
  "What would go out to remote `remote`, by branch, before it is let out."
  {:examples {["g" {"a" {:commits 3 :people [["Ann" "a@x" 2] ["Bea" "b@x" 1]]} "b" nil}]
              "To g would go, and be public where that is:\n  a: 3 commits\n    2 by Ann <a@x>\n    1 by Bea <b@x>\n  b: no such branch here yet\nand what is added to them later. Say it again with --yes to let them out"
              ["g" {"a" {:commits 0 :people [] :held {:change "kkkkkkkkkkkkkkkk" :why "no"}}}]
              "To g would go, and be public where that is:\n  a: 0 commits\n    not from change kkkkkkkkkkkk on: no\nand what is added to them later. Say it again with --yes to let them out"}}
  [remote branches]
  (lines (str "To " remote " would go, and be public where that is:")
         (for [[b {:keys [commits people held] :as goes}] (sort-by key branches)]
           (if goes
             (lines (str "  " b ": " commits (if (= 1 commits) " commit" " commits"))
                    (for [[who email n] people] (str "    " n " by " who " <" email ">"))
                    (when held [(str "    not from change " (subs (:change held) 0 (min 12 (count (:change held)))) " on: " (:why held))]))
             (str "  " b ": no such branch here yet")))
         "and what is added to them later. Say it again with --yes to let them out"))

(defn kept-in-step
  "What is said of a fetch made while serving, or of one that could not be."
  {:examples {[{:project "p" :remote "g" :failed "No"}] "p, from g: NOT fetched, and tried again: No"
              [{:project "p" :failed "No"}] "p: NOT fetched, and tried again: No"
              [{:failed "No"}] "From Git: NOT fetched, and tried again: No"}}
  [{:keys [project remote failed sent unsent] :as answer}]
  (str (if project (str project (when remote (str ", from " remote))) "From Git") ": "
       (cond
         failed (str "NOT fetched, and tried again: " failed)
         (or sent unsent) (sent-out answer)
         :else
         (fetched remote (update answer :branches (partial remove (comp #{:same :untracked} :local)))))))

(defn sent [{:keys [commits branches]}]
  (lines (str "Sent " commits " commits") (moved-lines (map (juxt :branch :from :to) branches))))

(defn remotes [remotes]
  (lines (for [[name {:keys [url project kind failing branches away left out unsent]}] (sort-by key remotes)]
           (into [(str name " " url " " project
                       (when kind (str " (" (clojure.core/name kind) ", " (if branches (str "branches: " (str/join ", " (sort branches))) "all branches")
                                  (when (seq out) (str "; out: " (str/join ", " (sort out)))) ")")))]
                 (concat (when away [(str "  does not answer, since " (local-time (.toInstant ^java.util.Date (:since away))) ": " (:why away))])
                         (for [[b how] (sort-by key failing)] (not-brought b how))
                         (for [[b how] (sort-by key unsent)] (not-sent b how))
                         (left-alone left))))))

(defn serving [port {:user/keys [name email]} project]
  (str "Serving the API at http://127.0.0.1:" port "/api as " name " <" email ">"
       (when project (str ", project " project " among them"))
       "; Ctrl-C stops"))

(defn failed
  "An error's message, with where what it is about is used."
  [message uses]
  (str "Error: " message (str/join (for [{:keys [path text var]} uses] (str "\n  " path ": " text " (" var ")")))))
