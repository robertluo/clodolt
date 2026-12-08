(ns robertluo.clodolt.web.editor
  "Editing a change live, structurally (docs/web.md, Structural editing),
  pure: the editor's state, under the app state's `:editor`, and what keys,
  clicks and typing do to it. Each function takes the app state and answers
  [state effects]; the client runs the effects:

    [:live/connect project change]  [:live/disconnect]
    [:live/change unit-key attrs]   write a unit's parts (one amend)
    [:live/create coll entity]      [:live/delete unit-key]
    [:live/rename var-id name]      [:live/order file-path order]
    [:later ms action]              [:navigate route]

  The editor holds the change's replica as plain data (`:data`, by
  collection) and its index (`:ix`). A command edits a draft of one unit;
  the draft is written when the selection leaves the unit, on `w`/Ctrl-S
  or Escape, or after a pause: one operation per editing session of a
  unit. A refused draft stays, with why."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.edit :as edit]
            [robertluo.clodolt.web.state :as state]))

(def idle-ms
  "How long after the last command a draft is written."
  4000)

(defn start
  "Starts editing change `c` of project `p`, on the namespace page whose
  file is `path`."
  [s p c path]
  [(assoc s :editor {:project p :change c :file path :status :connecting :drafts {} :seq 0})
   [[:live/connect p c]]])

(defn editing?
  "Whether the editor works on change `c` of project `p`."
  [s p c]
  (let [{:keys [project change]} (:editor s)] (and (= p project) (= c change))))

;; ---------------------------------------------------------------------------
;; Reading

(defn- id-key [coll] (code/unit-attr coll "id"))

(defn entity
  "Unit `[coll id]` of the replica."
  [ed [coll id]]
  (some #(when (= id (get % (id-key coll))) %) (get-in ed [:data coll])))

(defn unit
  "Unit `unit-key` as edited: its draft, or the replica's."
  [ed unit-key]
  (or (get-in ed [:drafts unit-key :unit]) (entity ed unit-key)))

(defn file-units
  "The units of file `path`, in order: [[coll id] …]."
  [ed path]
  (let [f (some #(when (= path (:file/path %)) %) (get-in ed [:data :files]))]
    (vec (for [id (:file/order f)
               coll (keys code/unit-kinds)
               :when (entity ed [coll id])]
           [coll id]))))

(defn ns-entity
  "The namespace of the editor's file."
  [ed]
  (let [f (some #(when (= (:file ed) (:file/path %)) %) (get-in ed [:data :files]))]
    (get-in ed [:ix :ns-by-id (:file/ns f)])))

(defn dirty? [ed unit-key]
  (let [{:keys [unit base]} (get-in ed [:drafts unit-key])]
    (and unit (not= unit base))))

;; ---------------------------------------------------------------------------
;; The replica

(defn live-data
  "The replica's data now, `data` by collection: drafts whose unit someone
  else changed meanwhile are marked stale."
  [s data]
  (let [ix (code/index data)]
    [(update s :editor
             (fn [ed]
               (when ed
                 (let [ed (assoc ed :data data :ix ix :status :open)]
                   (update ed :drafts
                           (fn [ds]
                             (into {} (for [[k d] ds
                                            :let [now (entity ed k)]]
                                        [k (cond-> d
                                             (and (not= :saving (:status d)) (not= now (:base d)) (not= now (:unit d)))
                                             (assoc :stale? true))]))))))))
     []]))

(defn status [s st] [(assoc-in s [:editor :status] st) []])

;; ---------------------------------------------------------------------------
;; Drafts

(defn- parts-changed
  "The attributes of `unit` that differ from `base`: its form, before,
  after."
  [coll base unit]
  (into {} (for [a ["form" "before" "after"]
                 :let [k (code/unit-attr coll a)]
                 :when (not= (get base k) (get unit k))]
             [k (get unit k)])))

(defn commit
  "Writes the draft of `unit-key` when it changed anything; forgets it
  when not."
  [s unit-key]
  (let [ed (:editor s)
        {:keys [unit base status]} (get-in ed [:drafts unit-key])]
    (cond
      (nil? unit) [s []]
      (= :saving status) [s []]
      (= unit base) [(update-in s [:editor :drafts] dissoc unit-key) []]
      :else [(update-in s [:editor :drafts unit-key] assoc :status :saving :saving unit :error nil)
             [[:live/change unit-key (parts-changed (first unit-key) base unit)]]])))

(defn- commit-all [s]
  (reduce (fn [[s fx] k] (let [[s f] (commit s k)] [s (into fx f)])) [s []] (keys (get-in s [:editor :drafts]))))

(defn saved
  "The server took the draft of `unit-key`."
  [s unit-key]
  (let [d (get-in s [:editor :drafts unit-key])
        s (cond
            (nil? d) s
            (= (:unit d) (:saving d)) (update-in s [:editor :drafts] dissoc unit-key)
            ;; edited again while it was being written
            :else (update-in s [:editor :drafts unit-key] assoc :status :editing :base (:saving d)))]
    (if (and (get-in s [:editor :closing?]) (empty? (get-in s [:editor :drafts])))
      [(assoc s :editor nil) [[:live/disconnect]]]
      [s []])))

(defn refused
  "The server refused the draft of `unit-key`, `error` saying why."
  [s unit-key error]
  [(-> s
       (update-in [:editor :drafts unit-key] assoc :status :refused :error error)
       (update :editor dissoc :closing?))
   []])

(defn stop
  "Stops editing, once every draft is written."
  [s]
  (let [[s fx] (commit-all s)]
    (if (empty? (get-in s [:editor :drafts]))
      [(assoc s :editor nil) (conj fx [:live/disconnect])]
      [(assoc-in s [:editor :closing?] true) fx])))

(defn discard
  "Forgets the draft of `unit-key`."
  [s unit-key]
  [(update-in s [:editor :drafts] dissoc unit-key) []])

;; ---------------------------------------------------------------------------
;; Selection and commands

(defn select
  "Selects the node at `path` of unit `unit-key`; leaving a unit writes
  its draft."
  [s unit-key path]
  (let [prev (get-in s [:editor :sel :unit])
        [s fx] (if (and prev (not= prev unit-key)) (commit s prev) [s []])]
    [(-> s
         (assoc-in [:editor :sel] {:unit unit-key :path path})
         (update :editor dissoc :input :confirm))
     fx]))

(defn deselect [s]
  (let [prev (get-in s [:editor :sel :unit])
        [s fx] (if prev (commit s prev) [s []])]
    [(update s :editor dissoc :sel :input :confirm) fx]))

(defn- edited
  "Applies `[unit path]` (a command's answer) to the draft of `unit-key`."
  [s unit-key [u path]]
  (let [ed (:editor s)
        before (unit ed unit-key)
        n (inc (:seq ed))
        d (or (get-in ed [:drafts unit-key]) {:base (entity ed unit-key) :undo [] :redo []})
        d (-> d
              (assoc :unit u :status :editing :error nil)
              (update :undo conj [before (get-in ed [:sel :path])])
              (assoc :redo []))]
    [(-> s
         (assoc-in [:editor :drafts unit-key] d)
         (assoc-in [:editor :sel] {:unit unit-key :path path})
         (assoc-in [:editor :seq] n)
         (update :editor dissoc :input :confirm))
     [[:later idle-ms [:edit/idle n]]]]))

(defn idle
  "No command since edit `n`: write the draft being edited."
  [s n]
  (if (and (= n (get-in s [:editor :seq])) (get-in s [:editor :sel :unit]) (not (get-in s [:editor :input])))
    (commit s (get-in s [:editor :sel :unit]))
    [s []]))

(defn- history-step [s from to]
  (let [ed (:editor s)
        k (get-in ed [:sel :unit])
        d (get-in ed [:drafts k])]
    (if-let [[u path] (peek (get d from))]
      [(-> s
           (update-in [:editor :drafts k] #(-> %
                                                (update from pop)
                                                (update to conj [(:unit %) (get-in ed [:sel :path])])
                                                (assoc :unit u :status :editing)))
           (assoc-in [:editor :sel :path] path))
       []]
      [s []])))

(defn- apply-command
  "Runs `(f unit path)` on the selection; nothing when it does not apply."
  [s f]
  (let [ed (:editor s)
        {k :unit path :path} (:sel ed)]
    (if-let [r (when k (f (unit ed k) path))]
      (edited s k r)
      [s []])))

(defn- move
  "The selection moved by `f` (unit path -> path); at a unit's top, up and
  down go on to the unit before or after."
  [s f d]
  (let [ed (:editor s)
        {k :unit path :path} (:sel ed)
        u (unit ed k)]
    (if-let [p (when k (f u path))]
      (select s k p)
      (if (and k (edit/top-level? path) d)
        (let [ks (file-units ed (:file ed))
              i (or (first (keep-indexed (fn [i x] (when (= x k) i)) ks)) -1)
              j (+ i d)]
          (if-let [k2 (when (< -1 j (count ks)) (nth ks j))]
            (let [ps (code/unit-parts (first k2) (unit ed k2))]
              (select s k2 (if (pos? d) (first ps) (peek ps))))
            [s []]))
        [s []]))))

(defn- selected-node [ed]
  (let [{k :unit path :path} (:sel ed)]
    (when k (get-in (unit ed k) path))))

(defn open-input
  "Opens the token input: `mode` :replace, :before, :after (a token), :rename
  (a var's name), :new-def (`defn name`)."
  [s mode]
  (let [ed (:editor s)
        n (selected-node ed)
        text (case mode
               :replace (or (code/token (:ix ed) (ns-entity ed) n) "")
               :rename (or (code/token (:ix ed) (ns-entity ed) n) "")
               :new-def "defn "
               "")]
    (if (and (= :replace mode) (some? n) (nil? (code/token (:ix ed) (ns-entity ed) n)))
      [(state/toast s :info "Enter changes a token: select one (→ goes in), or i / a to insert beside this") []]
      [(assoc-in s [:editor :input] {:mode mode :text text :choice 0}) []])))

(defn- name-target
  "The var the selected node names or refers to, for a rename."
  [ed]
  (let [n (selected-node ed)]
    (case (:node/kind n)
      :name (:name/var n)
      :ref (:ref/var n)
      nil)))

(defn key-down
  "A key pressed while a node is selected (no input open): `k` is
  {:key :ctrl? :meta? :shift? :alt?}."
  [s {:keys [key ctrl? meta? alt?]}]
  (let [ed (:editor s)
        mod? (or ctrl? meta?)
        {k :unit path :path} (:sel ed)]
    (cond
      (nil? k) [s []]
      (and mod? (#{"s" "S"} key)) (commit s k)
      (and mod? (= "z" key)) (history-step s :undo :redo)
      (and mod? (#{"Z" "y"} key)) (history-step s :redo :undo)
      mod? [s []]
      (and alt? (#{"ArrowUp" "ArrowDown"} key))
      (let [f (some #(when (= (:file ed) (:file/path %)) %) (get-in ed [:data :files]))
            order (edit/move-unit (:file/order f) (second k) (if (= "ArrowUp" key) -1 1))]
        [s (if order [[:live/order (:file ed) order]] [])])
      :else
      (case key
        ("ArrowLeft" "h") (if-let [p (edit/parent path)] (select s k p) [s []])
        ("ArrowRight" "l") (move s edit/first-child nil)
        ("ArrowUp" "k") (move s edit/prev-node -1)
        ("ArrowDown" "j") (move s edit/next-node 1)
        ("Enter" "e") (if (= :name (:node/kind (selected-node ed))) (open-input s :rename) (open-input s :replace))
        "i" (open-input s :before)
        ("a" "o") (open-input s :after)
        "(" (apply-command s #(edit/wrap %1 %2 :list))
        "[" (apply-command s #(edit/wrap %1 %2 :vector))
        "{" (apply-command s #(edit/wrap %1 %2 :map))
        "#" (apply-command s #(edit/wrap %1 %2 :set))
        "r" (apply-command s edit/raise)
        "s" (apply-command s edit/splice)
        ">" (apply-command s edit/slurp-forward)
        "<" (apply-command s edit/barf-forward)
        "t" (apply-command s edit/transpose)
        ("Backspace" "Delete" "x") (apply-command s edit/delete)
        ";" (apply-command s edit/toggle-discard)
        "c" [(assoc-in s [:editor :clip] (selected-node ed)) []]
        "p" (if-let [n (:clip ed)] (apply-command s #(edit/insert %1 %2 n false)) [s []])
        "P" (if-let [n (:clip ed)] (apply-command s #(edit/insert %1 %2 n true)) [s []])
        "u" (history-step s :undo :redo)
        "U" (history-step s :redo :undo)
        "w" (commit s k)
        "Escape" (deselect s)
        "n" (open-input s :new-def)
        "R" (if (name-target ed)
              (open-input s :rename)
              [(state/toast s :info "R renames a var: select its name, or a reference to it") []])
        "D" (if (= [:delete k] (:confirm ed))
              [(update s :editor dissoc :confirm :sel) [[:live/delete k]]]
              [(assoc-in s [:editor :confirm] [:delete k]) []])
        "g" (let [n (selected-node ed)
                  v (get-in ed [:ix :var-by-id (or (:ref/var n) (:name/var n))])]
              (if v
                [s [[:navigate {:page :var :ns (:ns/name (code/ns-of-var (:ix ed) v)) :name (:var/name v)}]]]
                [s []]))
        [s []]))))

;; ---------------------------------------------------------------------------
;; Typing a token

(defn candidates
  "What the token being typed may be: candidates {:node :label :hint}."
  [ed]
  (let [{:keys [mode text]} (:input ed)
        ix (:ix ed) ns (ns-entity ed)]
    (when (#{:replace :before :after} mode)
      (let [exact (edit/read-token ix ns text)
            more (edit/completions ix ns text 8)]
        (vec (distinct (concat exact (remove #(some (fn [e] (= (:node e) (:node %))) exact) more))))))))

(defn input-text [s text]
  [(update-in s [:editor :input] assoc :text text :choice 0) []])

(defn- new-def-entity
  "A new definition from text `defn name`, after unit `after` of file `path`."
  [text path after]
  (let [[a b] (str/split (str/trim text) #"\s+")
        [head nm] (if b [a b] ["defn" a])]
    (when (and nm (re-matches #"[^\s()\[\]{}\"\\:#0-9][^\s()\[\]{}\"]*" nm))
      (cond-> {:definition/id (random-uuid)
               :definition/file path
               :definition/form (edit/new-definition head nm)}
        after (assoc :definition/follows after)))))

(defn create
  "A new definition from text `defn name`, at the end of the file."
  [s text]
  (let [ed (:editor s)]
    (if-let [e (new-def-entity text (:file ed) (second (peek (file-units ed (:file ed)))))]
      [(assoc-in s [:editor :sel] {:unit [:definitions (:definition/id e)] :path [:definition/form]})
       [[:live/create :definitions e]]]
      [s []])))

(defn input-choose
  "Takes candidate `i` (the chosen one by default) of the input."
  ([s] (input-choose s (get-in s [:editor :input :choice])))
  ([s i]
   (let [ed (:editor s)
         {:keys [mode text]} (:input ed)
         k (get-in ed [:sel :unit])
         close #(update % :editor dissoc :input)]
     (case mode
       :rename (let [v (name-target ed) nm (str/trim text)]
                 (if (and v (seq nm))
                   [(close s) [[:live/rename v nm]]]
                   [(close s) []]))
       :new-def (if-let [e (new-def-entity text (:file ed) (second k))]
                  [(-> (close s)
                       (assoc-in [:editor :sel] {:unit [:definitions (:definition/id e)] :path [:definition/form]}))
                   [[:live/create :definitions e]]]
                  [s []])
       (let [c (get (candidates ed) (or i 0))]
         (if-not c
           [s []]
           (case mode
             :replace (apply-command (close s) #(edit/replace-node %1 %2 (:node c)))
             :before (apply-command (close s) #(edit/insert %1 %2 (:node c) true))
             :after (apply-command (close s) #(edit/insert %1 %2 (:node c) false)))))))))

(defn input-key
  "A key pressed in the token input."
  [s {:keys [key shift?]}]
  (let [n (count (candidates (:editor s)))]
    (case key
      "Enter" (input-choose s)
      "Escape" [(update s :editor dissoc :input) []]
      ("ArrowDown" "Tab") [(update-in s [:editor :input :choice] #(if (pos? n) (mod ((if shift? dec inc) (or % 0)) n) 0)) []]
      "ArrowUp" [(update-in s [:editor :input :choice] #(if (pos? n) (mod (dec (or % 0)) n) 0)) []]
      [s []])))
