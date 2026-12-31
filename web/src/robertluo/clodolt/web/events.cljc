(ns robertluo.clodolt.web.events
  "What the browser and the server tell the client, as actions and edits, pure:
  `web.core` reads the events and does what these answer."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [robertluo.clodolt.web.code :as code]
            [robertluo.clodolt.web.route :as route]))

;; ---------------------------------------------------------------------------
;; The API

(defn answer
  "What a request came to, `body` read: {:ok body} or {:fail error}."
  [ok? status body]
  (if ok? {:ok body} {:fail (assoc (or (first (:errors body)) {:code :unknown}) :status status)}))

(defn wrote
  "The action that a write, `what` it was and `then` what follows, or `else`
  where it fails, came to."
  [{:keys [what then else]} {:keys [ok fail]}]
  (if-let [e (or fail (first (:errors ok)))]
    (cond-> [:write-failed what e] else (conj else))
    [:wrote what ok then]))

(defn target
  "The route to go to from `current` when `route` is asked for: in the project and
  at the revision shown, unless it says others."
  [current route]
  (merge (select-keys current [:project :rev]) route))

(defn new-toasts "The ids of the toasts of `new` that `old` had not." [old new]
  (remove (into #{} (map :id) old) (map :id new)))

;; ---------------------------------------------------------------------------
;; The live replica

(def live-pattern
  '{:namespaces ?ns :vars ?vs :definitions ?ds :methods ?ms :extensions ?es :files ?fs :conflicts ?cs})

(defn live-data
  "The entities of replica `d`, those there are, by collection."
  [d]
  (into {} (for [k (keys live-pattern)] [k (vec (seq (get d k)))])))

(defn- entity [[coll id]] [coll {(code/unit-attr coll "id") id}])

(defn live-edit
  "What effect `fx` (`web.editor`) does to the replica: {:edit function-of-it
  :done function-of-an-error, or nil, to an action or nil}."
  [[kind & args]]
  (let [failed (fn [what] (fn [error] (when error [:live/failed what error])))]
    (case kind
      :live/change (let [[k attrs] args]
                     {:edit (fn [d] (reduce-kv (fn [d a v] (assoc-in d (conj (entity k) a) v)) d attrs))
                      :done (fn [error] (if error [:live/refused k error] [:live/saved k]))})
      :live/create (let [[coll e] args] {:edit #(update % coll conj e) :done (failed "New definition")})
      :live/delete (let [[k] args] {:edit #(assoc-in % (entity k) nil) :done (failed "Delete")})
      :live/rename (let [[v nm] args] {:edit #(assoc-in % [:vars {:var/id v} :var/name] nm) :done (failed "Rename")})
      :live/order (let [[path order] args] {:edit #(assoc-in % [:files {:file/path path} :file/order] order) :done (failed "Move")}))))

(defn live-status [status] [:live/status (if (= :open status) :open :closed)])

;; ---------------------------------------------------------------------------
;; Keys and clicks

(def ^:private input-keys #{"Enter" "Tab" "ArrowUp" "ArrowDown" "Escape"})

(def ^:private editor-keys
  #{"ArrowLeft" "ArrowRight" "ArrowUp" "ArrowDown" "Backspace" "Delete" "Enter" "Escape"})

(defn fill
  "Action `a` with the placeholders the views use filled: the `value` of what the
  event was on, and its `key`, however deep."
  {:examples {[[:transact [[:t nil {:t/a :event.target/value}]]] "x" nil] [:transact [[:t nil {:t/a "x"}]]]}}
  [a value key]
  (walk/postwalk #(case % :event.target/value value :event/key key %) a))

(defn ours?
  "Whether action `a`, filled, of an event of `type`, is in place of what the
  browser would do: a form sent would load the page again."
  [type [kind k]]
  (boolean (or (= "submit" type) (= :edit/choose kind) (and (= :edit/input-key kind) (input-keys (:key k))))))

(defn editor-key?
  "Whether key `k`, pressed in the editor, is the editor's and not the browser's:
  a shortcut it does not have is the browser's."
  [{:keys [key ctrl? meta?]}]
  (boolean (or (editor-keys key)
               (and (= 1 (count key))
                    (or (not (or ctrl? meta?)) (#{"s" "z" "Z" "y"} key))))))

(defn place-in
  "The id of the place that `path` names in the page at `current`, both with their
  fragments; nil when it is another page, or names none."
  {:examples {["/a#L2" "/a"] "L2", ["/a#b%20c" "/a#d"] "b c", ["/a#L2" "/b"] nil, ["/a" "/a#b"] nil}}
  [path current]
  (let [page #(first (str/split % #"#" 2))]
    (when (= (page path) (page current)) (route/place path))))

(defn own-path
  "The path of the link clicked, when the client routes it: a plain click on a
  link of this `origin`, not to the API."
  [{:keys [button modified? target? download? origin path]} here]
  (when (and path (= 0 button) (not modified?) (not target?) (not download?) (= origin here)
             (not (re-find #"^/(api|live|sync)(/|$)" path)))
    path))
