(ns robertluo.clodolt.web.interpreter
  "Runs the code of a page that a project brings (`web.brought`,
  docs/views.md), by SCI. In a module of its own, loaded when one is opened. No
  wall: what runs here may do what the page may."
  (:require [clojure.string :as str]
            [robertluo.clodolt.web.brought :as brought]
            [sci.core :as sci]
            [sci.ctx-store :as store]
            [sci.interrupt :as interrupt]))

(def ^:private limits "How long it may take, in ms." {:load 2000 :draw 500})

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
               :classes {'js js/globalThis :allow :all}
               :namespaces {'clojure.core interrupt/clojure-core}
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
