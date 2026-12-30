(ns robertluo.clodolt.web.interpreter
  "Runs the code of a page that a project brings (`web.brought`,
  docs/views.md), by SCI. In a module of its own, loaded when one is opened. No
  wall: what runs here may do what the page may."
  (:require [cljs.reader]
            [clojure.data]
            [clojure.string :as str]
            [clojure.zip]
            [goog.string :as gstring]
            [goog.string.format]
            [robertluo.clodolt.web.brought :as brought]
            [robertluo.clodolt.web.libraries :as libraries]
            [sci.core :as sci]
            [sci.ctx-store :as store]
            [sci.interrupt :as interrupt]))

(def ^:private limits "How long it may take, in ms." {:load 2000 :draw 500})

(def ^:private namespaces-known
  "What ClojureScript has and SCI does not, as a project's code uses it, and
  the libraries compiled in."
  (merge libraries/compiled
         {'clojure.core (merge {'MapEntry MapEntry 'ExceptionInfo ExceptionInfo 'swap-vals! swap-vals! 'reset-vals! reset-vals! 'array array 'regexp? regexp? 'object? object?
                                'undefined? undefined? 'js-keys js-keys}
                               interrupt/clojure-core)
          'cljs.reader (sci/copy-ns cljs.reader (sci/create-ns 'cljs.reader))
          'clojure.data (sci/copy-ns clojure.data (sci/create-ns 'clojure.data))
          'clojure.zip (sci/copy-ns clojure.zip (sci/create-ns 'clojure.zip))
          'goog.string {'format gstring/format 'StringBuffer gstring/StringBuffer}
          'goog.string.format {}}))

(def ^:private classes-known
  {'js js/globalThis 'Math js/Math 'String js/String 'Number js/Number 'Date js/Date 'Object js/Object 'Error js/Error
   'goog.string.StringBuffer gstring/StringBuffer :allow :all})

(def ^:private deadline (volatile! 0))

(defn- in-time! []
  (when (> (js/Date.now) @deadline) (interrupt/interrupt! "It takes too long")))

(defn- failed
  "What to tell of `e`: its message, and in which function of `ours`,
  namespaces, it was."
  [ours e]
  (let [{:keys [ns name]} (first (filter #(and (:name %) (contains? ours (:ns %))) (sci/stacktrace e)))]
    {:message (or (ex-message e) (str e)) :at (when name (str ns "/" name))}))

(defn- within
  "`(f)`, in the time for `what`, or {:error}."
  [{:keys [ctx ours]} what f]
  (vreset! deadline (+ (js/Date.now) (limits what)))
  (try (store/with-ctx ctx (f)) (catch :default e {:error (failed ours e)})))

(defn- context [namespaces]
  (let [texts (into {} (for [{:excerpt/keys [ns units]} namespaces] [(symbol ns) (str/join "\n" (map :excerpt/text units))]))]
    (sci/init {:features #{:cljs}
               :classes classes-known
               :namespaces namespaces-known
               :interrupt-fn in-time!
               :load-fn (fn [{:keys [namespace]}] (when-let [s (texts namespace)] {:source s :file (str namespace)}))})))

(defn- known? [ctx nm]
  (try (some? (sci/eval-string* ctx (str "(resolve '" (str/replace nm #"^cljs\.core/" "clojure.core/") ")")))
       (catch :default _ false)))

(defn- drawer
  "`f` as (fn [data ui]) to {:hiccup} or {:error}; what it drew last is kept."
  [in f]
  (let [kept (volatile! nil)]
    (fn [data ui]
      (let [[of drawn] @kept, now [data ui]]
        (if (= of now)
          drawn
          (second (vreset! kept [now (within in :draw #(let [h (f data ui)]
                                                          ;; what is lazy runs here, not in the page
                                                          (run! identity (tree-seq coll? seq h))
                                                          {:hiccup h}))])))))))

(defn program
  "What is run of `:excerpt`, as `:excerpts` has it: {:draw :pattern}, of the
  vars `:draw` and `:pull` name, or {:error}."
  [{:keys [excerpt draw pull]}]
  (let [{:excerpt/keys [namespaces outside]} excerpt
        ctx (context namespaces)
        in {:ctx ctx :ours (into #{} (map (comp symbol :excerpt/ns)) namespaces)}
        r (within in :load
                  (fn []
                    (doseq [nm (distinct (map namespace [(symbol draw) (symbol pull)]))] (sci/eval-string* ctx (str "(require '" nm ")")))
                    {:draw (drawer in (sci/eval-string* ctx draw)) :pattern (sci/eval-string* ctx pull)}))]
    (cond-> r (:error r) (assoc-in [:error :missing] (brought/missing (partial known? ctx) outside)))))
