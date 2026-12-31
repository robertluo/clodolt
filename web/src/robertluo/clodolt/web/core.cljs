(ns robertluo.clodolt.web.core
  "The web client's entry: the state atom, rendering, routing by the
  browser's history, and running effects: subscriptions to what the pages
  need (/sync, `:view` mode), writes (POST /api), and the live replica of
  the change being edited (/live). Everything that decides is pure and
  elsewhere (`web.state`, `web.actions`, `web.editor`, `web.events`); this namespace only
  does what they answer."
  (:require [cljs.reader :as reader]
            [cognitect.transit :as t]
            [replicant.dom :as r]
            [robertluo.clodolt.web.actions :as actions]
            [robertluo.clodolt.web.events :as events]
            [robertluo.clodolt.web.route :as route]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]
            [robertluo.clodolt.wire :as wire]
            [shadow.lazy :as lazy]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.sync.lww :as lww]))

(defonce app (atom state/initial))
(defonce ^:private subs-conn (atom nil))
(defonce ^:private live (atom nil))
(defonce ^:private client-id (str (random-uuid)))

(declare dispatch!)

;; ---------------------------------------------------------------------------
;; The API: the schema, and writes

(def ^:private transit "application/transit+json")

(defn- post!
  "Asks the API; `done` gets what it came to (`events/answer`)."
  [url opts done]
  (-> (js/fetch url opts)
      (.then (fn [resp]
               (.then (.text resp)
                      (fn [text]
                        (done (events/answer (.-ok resp) (.-status resp)
                                             (when (seq text) (t/read (t/reader :json) text))))))))
      (.catch (fn [e] (done {:fail {:code :network :reason (str e) :status 0}})))))

(defn- fetch-schema! []
  (post! "/api/_schema" #js {:headers #js {"Accept" transit}}
         (fn [{:keys [ok fail]}]
           (if fail (swap! app state/failed [:schema] fail) (swap! app state/arrived [:schema] ok)))))

(defn- write!
  "One write on the API."
  [{:keys [pattern] :as write}]
  (post! "/api" #js {:method "POST"
                     :headers #js {"Content-Type" transit "Accept" transit}
                     :body (t/write (t/writer :json) {:pattern pattern})}
         #(dispatch! (events/wrote write %))))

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
;; Pages a project brings

#_{:clj-kondo/ignore [:unresolved-namespace]} ; it is in a module of its own
(def ^:private runner (lazy/loadable robertluo.clodolt.web.interpreter/program))
(defonce ^:private programming (atom nil))

(defn- sync-program!
  "Makes a program of the code that the page's view is of, when it is here."
  []
  (when-let [of (state/program-wanted @app)]
    (when (not= of @programming)
      (reset! programming of)
      (lazy/load runner
                 (fn [program] (swap! app state/programmed of (program of)))
                 (fn [e] (swap! app state/programmed of {:error {:message (str "What draws it did not come: " e)}}))))))

;; ---------------------------------------------------------------------------
;; The live replica

(defn- live-connect! [p change]
  (when-let [{old :conn} @live] (remote-sync/close! old))
  (let [c (remote-sync/connect (sse/transport (str "/live/" p "/" change))
                               {:client-id client-id
                                :replica (lww/replica (assoc wire/layout :actor client-id))
                                :handlers wire/handlers
                                :on-status #(dispatch! (events/live-status %))})
        on-data (fn [{:keys [error]}]
                  (if error
                    (dispatch! [:live/failed "Editing" error])
                    (dispatch! [:live/data (events/live-data (conn/data c :code))])))]
    (reset! live {:conn c :project p :change change})
    (conn/subscribe! c :code events/live-pattern {:mode :replica} on-data on-data)))

(defn- live-disconnect! []
  (when-let [{c :conn} @live]
    (remote-sync/close! c)
    (reset! live nil)))

(defn- run-live!
  "Edits the replica; what the server answers is an action, or nothing."
  [fx]
  (let [{:keys [edit done]} (events/live-edit fx)
        answered (fn [{:keys [error]}] (some-> (done error) dispatch!))]
    (if-let [{c :conn} @live]
      (conn/change! c :code edit answered)
      (answered {:error {:type :closed :message "Not connected"}}))))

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
  "Once per page, and per level of the left pane: that scrolls to what the
  right pane shows, when it is out of its view."
  []
  (let [r [(:route @app) (state/side-level @app)]]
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

(defn- here [] (str js/location.pathname js/location.hash))

(defn- scroll-to! [id]
  ;; no further than it takes: a line that is clicked is in sight
  (some-> (js/document.getElementById id) (.scrollIntoView #js {:block (if (re-find #"^L\d+$" id) "nearest" "start")})))

(defn- location-route [] (route/parse (here)))

(defn- go!
  "Shows the page at `path`, as a new entry of the browser's history."
  [path]
  (let [place (events/place-in path (here))]
    (when (not= path (here))
      (.pushState js/history nil "" path))
    (swap! app state/navigate (location-route))
    (if place
      (scroll-to! place)
      ;; the right pane starts at its top; the left keeps where it was
      (do (js/window.scrollTo 0 0)
          (some-> (js/document.querySelector "main.pane.content") (.scrollTo 0 0))))))

(defn- run-effects! [effects]
  (doseq [[kind & args :as fx] effects]
    (case kind
      :write (write! (first args))
      :navigate (go! (route/path (events/target (:route @app) (first args))))
      :download (let [[file-name content] args
                      url (js/URL.createObjectURL (js/Blob. #js [content]))
                      a (js/document.createElement "a")]
                  (set! (.-href a) url)
                  (set! (.-download a) file-name)
                  (.click a)
                  (js/setTimeout #(js/URL.revokeObjectURL url) 1000))
      :scroll-to (scroll-to! (first args))
      :copy (if-let [c js/navigator.clipboard]
              (-> (.writeText c (first args)) (.then #(dispatch! [:copied true])) (.catch #(dispatch! [:copied false])))
              (dispatch! [:copied false]))
      :later (let [[ms action] args] (js/setTimeout #(dispatch! action) ms))
      :live/connect (apply live-connect! args)
      :live/disconnect (live-disconnect!)
      (run-live! fx))))

;; ---------------------------------------------------------------------------
;; Events

(defn- key-of [e]
  {:key (.-key e) :ctrl? (.-ctrlKey e) :meta? (.-metaKey e) :shift? (.-shiftKey e) :alt? (.-altKey e)})

(defn dispatch!
  "Does `action`: the new state, then its effects."
  [action]
  (let [[s fx] (actions/act @app action)]
    (reset! app s)
    (run-effects! fx)))

(defn- on-dom-action [{:replicant/keys [dom-event]} actions]
  (doseq [a actions]
    (let [a (events/fill a (some-> dom-event .-target .-value) (some-> dom-event key-of))]
      (when (events/ours? (some-> dom-event .-type) a) (.preventDefault dom-event))
      (dispatch! a))))

(defn- link-of [e]
  (when-let [a (some-> (.-target e) (.closest "a[href]"))]
    {:path (str (.-pathname a) (.-hash a)) :origin (.-origin a) :button (.-button e)
     :modified? (or (.-metaKey e) (.-ctrlKey e) (.-shiftKey e) (.-altKey e))
     :target? (.hasAttribute a "target") :download? (.hasAttribute a "download")}))

(defn- on-click [e]
  (if-let [p (events/own-path (link-of e) js/location.origin)]
    (do (.preventDefault e) (go! p))
    (when (:editor @app)
      (when-let [node (some-> (.-target e) (.closest "[data-path]"))]
        (when-let [u (some-> node (.closest "[data-unit]"))]
          (dispatch! [:edit/select (reader/read-string (.getAttribute u "data-unit"))
                      (reader/read-string (.getAttribute node "data-path"))]))))))

(defn- typing? [e]
  (let [t (.-target e)]
    (or (#{"INPUT" "TEXTAREA" "SELECT"} (.-tagName t)) (.-isContentEditable t))))

(defn- on-key [e]
  (when (and (get-in @app [:editor :sel]) (not (typing? e)))
    (let [k (key-of e)]
      (when (events/editor-key? k) (.preventDefault e))
      (dispatch! [:edit/key k]))))

(defn- on-change [_ _ old new]
  (when-not (identical? old new)
    (schedule-render!)
    (sync-subscriptions!)
    (sync-program!)
    (doseq [id (events/new-toasts (:toasts old) (:toasts new))]
      (js/setTimeout #(swap! app state/untoast id) 5000))))

(defn init! []
  (r/set-dispatch! on-dom-action)
  (js/document.addEventListener "click" on-click)
  (js/document.addEventListener "keydown" on-key)
  (js/window.addEventListener "popstate" (fn [_] (swap! app state/navigate (location-route))))
  (add-watch app ::changed on-change)
  (swap! app state/navigate (location-route)))
