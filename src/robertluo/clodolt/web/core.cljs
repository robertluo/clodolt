(ns robertluo.clodolt.web.core
  "The web client's entry: the state atom, rendering, routing by the
  browser's history, and running effects: subscriptions to what the pages
  need (/sync, `:view` mode), writes (POST /api), and the live replica of
  the change being edited (/live). Everything that decides is pure and
  elsewhere (`web.state`, `web.actions`, `web.editor`); this namespace only
  does what they answer."
  (:require [cljs.reader :as reader]
            [cognitect.transit :as t]
            [replicant.dom :as r]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]
            [robertluo.clodolt.wire :as wire]
            [sg.flybot.pullable.remote.sync :as remote-sync]
            [sg.flybot.pullable.remote.sync.sse :as sse]
            [sg.flybot.pullable.sync.connection :as conn]
            [sg.flybot.pullable.sync.lww :as lww]))

(defonce app (atom state/initial))
(defonce ^:private subs-conn (atom nil))
(defonce ^:private live (atom nil))
(defonce ^:private client-id (str (random-uuid)))

(declare dispatch!)

;; ---------------------------------------------------------------------------
;; The API: the schema, and writes

(def ^:private transit "application/transit+json")

(defn- post!
  "POSTs `body` to /api: `(ok bindings)` or `(fail error)`."
  [url opts ok fail]
  (-> (js/fetch url opts)
      (.then (fn [resp]
               (.then (.text resp)
                      (fn [text]
                        (let [body (when (seq text) (t/read (t/reader :json) text))]
                          (if (.-ok resp)
                            (ok body)
                            (fail (assoc (or (first (:errors body)) {:code :unknown})
                                         :status (.-status resp)))))))))
      (.catch (fn [e] (fail {:code :network :reason (str e) :status 0})))))

(defn- fetch-schema! []
  (post! "/api/_schema" #js {:headers #js {"Accept" transit}}
         #(swap! app state/arrived [:schema] %)
         #(swap! app state/failed [:schema] %)))

(defn- write!
  "One write on the API."
  [{:keys [pattern what then]}]
  (post! "/api" #js {:method "POST"
                     :headers #js {"Content-Type" transit "Accept" transit}
                     :body (t/write (t/writer :json) {:pattern pattern})}
         (fn [body]
           (if-let [e (some :error (filter map? (vals body)))]
             (dispatch! [:write-failed what e])
             (dispatch! [:wrote what body then])))
         #(dispatch! [:write-failed what %])))

;; ---------------------------------------------------------------------------
;; Subscriptions

(defn- subs-conn! []
  (or @subs-conn
      (reset! subs-conn
              (remote-sync/connect (sse/transport "/sync")
                                   {:client-id client-id
                                    :handlers wire/handlers}))))

(defn- subscribe! [k [_ pattern]]
  (let [on-result (fn [{:keys [result error]}]
                    (if error
                      (swap! app state/failed k error)
                      (swap! app state/arrived k result)))]
    (conn/subscribe! (subs-conn!) k pattern on-result on-result)))

(defn- unsubscribe! [k]
  (when (and @subs-conn (not= [:schema] k))
    (conn/unsubscribe! @subs-conn k (fn [_]))))

(defn- sync-subscriptions!
  "Starts what the pages need and stops what they no longer do."
  []
  (let [s @app
        drop (state/to-drop s)
        fetch (state/to-fetch s)]
    (when (seq drop)
      (doseq [k drop] (unsubscribe! k))
      (swap! app state/dropped drop))
    (when (seq fetch)
      (swap! app state/fetching fetch)
      (doseq [k fetch]
        (let [req (state/request k)]
          (if (= [:schema] req) (fetch-schema!) (subscribe! k req)))))))

;; ---------------------------------------------------------------------------
;; The live replica

(def ^:private live-pattern
  '{:namespaces ?ns :vars ?vs :definitions ?ds :methods ?ms :extensions ?es :files ?fs :conflicts ?cs})

(defn- live-data [c]
  (let [d (conn/data c :code)]
    (into {} (for [k [:namespaces :vars :definitions :methods :extensions :files :conflicts]]
               [k (vec (seq (get d k)))]))))

(defn- live-connect! [p change]
  (when-let [{old :conn} @live] (remote-sync/close! old))
  (let [c (remote-sync/connect (sse/transport (str "/live/" p "/" change))
                               {:client-id client-id
                                :replica (lww/replica (assoc wire/layout :actor client-id))
                                :handlers wire/handlers
                                :on-status #(dispatch! [:live/status (if (= :open %) :open :closed)])})
        on-data (fn [{:keys [error]}]
                  (if error
                    (dispatch! [:live/failed "Editing" error])
                    (dispatch! [:live/data (live-data c)])))]
    (reset! live {:conn c :project p :change change})
    (conn/subscribe! c :code live-pattern {:mode :replica} on-data on-data)))

(defn- live-disconnect! []
  (when-let [{c :conn} @live]
    (remote-sync/close! c)
    (reset! live nil)))

(defn- id-of [coll] (keyword (case coll :definitions "definition" :methods "method" :extensions "extension") "id"))

(defn- live-change!
  "Edits the replica with `f`; `done` gets the server's answer."
  [f done]
  (if-let [{c :conn} @live]
    (conn/change! c :code f done)
    (done {:error {:type :closed :message "Not connected"}})))

(defn- run-live! [[kind & args]]
  (let [failed #(fn [{:keys [error]}] (when error (dispatch! [:live/failed % error])))]
    (case kind
      :live/change (let [[[coll id :as k] attrs] args]
                     (live-change! (fn [d] (reduce-kv (fn [d a v] (assoc-in d [coll {(id-of coll) id} a] v)) d attrs))
                                   (fn [{:keys [error]}]
                                     (dispatch! (if error [:live/refused k error] [:live/saved k])))))
      :live/create (let [[coll e] args]
                     (live-change! #(update % coll conj e) (failed "New definition")))
      :live/delete (let [[[coll id]] args]
                     (live-change! #(assoc-in % [coll {(id-of coll) id}] nil) (failed "Delete")))
      :live/rename (let [[v nm] args]
                     (live-change! #(assoc-in % [:vars {:var/id v} :var/name] nm) (failed "Rename")))
      :live/order (let [[path order] args]
                    (live-change! #(assoc-in % [:files {:file/path path} :file/order] order) (failed "Move"))))))

;; ---------------------------------------------------------------------------
;; Rendering and routing

(defonce ^:private frame (atom nil))

(defn- focus-input! []
  (when-let [i (js/document.querySelector "input.token")]
    (when-not (= i js/document.activeElement)
      (.focus i #js {:preventScroll true})
      (.scrollIntoView i #js {:block "nearest" :inline "nearest"}))))

(defonce ^:private shown (atom nil))

(defn- reveal-in-side!
  "Once per page: the left pane scrolls to what the right pane shows, when
  that is out of its view."
  []
  (let [r (:route @app)]
    (when-let [on (and (not= r @shown) (js/document.querySelector ".side-body .on"))]
      (reset! shown r)
      (.scrollIntoView on #js {:block "nearest"}))))

(defn render! []
  (r/render (js/document.getElementById "app") (views/page @app))
  (focus-input!)
  (reveal-in-side!))

(defn- schedule-render!
  "Renders at the next frame, or after 50 ms when no frame comes (a
  browser may drop a frame): whichever is first."
  []
  (when-not @frame
    (let [done (fn []
                 (when-let [[raf t] @frame]
                   (js/cancelAnimationFrame raf)
                   (js/clearTimeout t)
                   (reset! frame nil)
                   (render!)))]
      (reset! frame [(js/requestAnimationFrame done) (js/setTimeout done 50)]))))

(defn- location-route [] (route/parse js/location.pathname))

(defn- go!
  "Shows the page at `path`, as a new entry of the browser's history."
  [path]
  (when (not= path js/location.pathname)
    (.pushState js/history nil "" path))
  (swap! app state/navigate (location-route))
  ;; the right pane starts at its top; the left keeps where it was
  (js/window.scrollTo 0 0)
  (some-> (js/document.querySelector "main.pane.content") (.scrollTo 0 0)))

(defn- run-effects! [effects]
  (doseq [[kind & args :as fx] effects]
    (case kind
      :write (write! (first args))
      :navigate (go! (route/path (merge (select-keys (:route @app) [:project :rev]) (first args))))
      :download (let [[file-name content] args
                      url (js/URL.createObjectURL (js/Blob. #js [content]))
                      a (js/document.createElement "a")]
                  (set! (.-href a) url)
                  (set! (.-download a) file-name)
                  (.click a)
                  (js/setTimeout #(js/URL.revokeObjectURL url) 1000))
      :later (let [[ms action] args] (js/setTimeout #(dispatch! action) ms))
      :live/connect (apply live-connect! args)
      :live/disconnect (live-disconnect!)
      (run-live! fx))))

;; ---------------------------------------------------------------------------
;; Events

(defn- key-of [e]
  {:key (.-key e) :ctrl? (.-ctrlKey e) :meta? (.-metaKey e) :shift? (.-shiftKey e) :alt? (.-altKey e)})

(defn- fill
  "Action `a` with the placeholders the views use filled from event `e`."
  [a e]
  (mapv (fn [x]
          (case x
            :event.target/value (some-> e .-target .-value)
            :event/key (key-of e)
            x))
        a))

(defn dispatch!
  "Does `action`: the new state, then its effects."
  [action]
  (let [[s fx] (actions/act @app action)]
    (reset! app s)
    (run-effects! fx)))

(def ^:private input-keys #{"Enter" "Tab" "ArrowUp" "ArrowDown" "Escape"})

(defn- on-dom-action [{:replicant/keys [dom-event]} actions]
  (doseq [a actions]
    (let [a (fill a dom-event)]
      (when (and (= :edit/input-key (first a)) (input-keys (:key (second a))))
        (.preventDefault dom-event))
      (when (= :edit/choose (first a)) (.preventDefault dom-event))
      (dispatch! a))))

(defn- own-link
  "The path of the link clicked, when the client routes it: a plain click
  on a link of this origin, not to the API."
  [e]
  (when-let [a (some-> (.-target e) (.closest "a[href]"))]
    (when (and (zero? (.-button e))
               (not (or (.-metaKey e) (.-ctrlKey e) (.-shiftKey e) (.-altKey e)))
               (not (.hasAttribute a "target"))
               (not (.hasAttribute a "download"))
               (= (.-origin a) js/location.origin))
      (let [p (.-pathname a)]
        (when-not (re-find #"^/(api|live|sync)(/|$)" p) p)))))

(defn- on-click [e]
  (if-let [p (own-link e)]
    (do (.preventDefault e) (go! p))
    (when (:editor @app)
      (when-let [node (some-> (.-target e) (.closest "[data-path]"))]
        (when-let [u (some-> node (.closest "[data-unit]"))]
          (dispatch! [:edit/select (reader/read-string (.getAttribute u "data-unit"))
                      (reader/read-string (.getAttribute node "data-path"))]))))))

(def ^:private editor-keys
  #{"ArrowLeft" "ArrowRight" "ArrowUp" "ArrowDown" "Backspace" "Delete" "Enter" "Escape"})

(defn- typing? [e]
  (let [t (.-target e)]
    (or (#{"INPUT" "TEXTAREA" "SELECT"} (.-tagName t)) (.-isContentEditable t))))

(defn- on-key [e]
  (when (and (get-in @app [:editor :sel]) (not (typing? e)))
    (let [k (key-of e)]
      (when (or (editor-keys (:key k)) (= 1 (count (:key k))))
        (when (or (editor-keys (:key k)) (not (or (:ctrl? k) (:meta? k))) (#{"s" "z" "Z" "y"} (:key k)))
          (.preventDefault e)))
      (dispatch! [:edit/key k]))))

(defn- on-change [_ _ old new]
  (when-not (identical? old new)
    (schedule-render!)
    (sync-subscriptions!)
    (let [seen (set (map :id (:toasts old)))]
      (doseq [{:keys [id]} (:toasts new) :when (not (seen id))]
        (js/setTimeout #(swap! app state/untoast id) 5000)))))

(defn init! []
  (r/set-dispatch! on-dom-action)
  (js/document.addEventListener "click" on-click)
  (js/document.addEventListener "keydown" on-key)
  (js/window.addEventListener "popstate" (fn [_] (swap! app state/navigate (location-route))))
  (add-watch app ::changed on-change)
  (swap! app state/navigate (location-route)))
