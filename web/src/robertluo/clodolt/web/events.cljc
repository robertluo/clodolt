(ns robertluo.clodolt.web.events
  "What the browser and the server tell the client, as actions, pure:
  `web.core` reads the events and does what these answer."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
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
  "The route to go to from `current` when `route` is asked for: in the project
  and at the revision shown, unless it says others."
  [current route]
  (merge (select-keys current [:project :rev]) route))

(defn new-toasts "The ids of the toasts of `new` that `old` had not." [old new]
  (remove (into #{} (map :id) old) (map :id new)))

;; ---------------------------------------------------------------------------
;; Keys and clicks

(defn fill
  "Action `a` with the placeholders the views use filled: the `value` of what
  the event was on, and its `key`, however deep."
  {:examples {[[:transact [[:t nil {:t/a :event.target/value}]]] "x" nil] [:transact [[:t nil {:t/a "x"}]]]}}
  [a value key]
  (walk/postwalk #(case % :event.target/value value :event/key key %) a))

(defn ours?
  "Whether what follows an event of `type` is in place of what the browser would
  do: a form sent would load the page again."
  {:examples {["submit"] true, ["keydown"] false, [nil] false}}
  [type]
  (= "submit" type))

(defn place-in
  "The id of the place that `path` names in the page at `current`, both with
  their fragments; nil when it is another page, or names none."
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
