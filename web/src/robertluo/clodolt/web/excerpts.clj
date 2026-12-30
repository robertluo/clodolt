(ns robertluo.clodolt.web.excerpts
  "What the client is told of a project's code to run some of it (docs/views.md),
  as the API has it: pure.")

(defn- closed [& entries] (into [:map {:closed true}] entries))

(def asked
  "Definitions of a change, by the vars they define."
  (closed [:change/id :string] [:excerpt/of [:vector {:min 1} :uuid]]))

(def answered
  "They and what they reach, as ClojureScript, and what that uses of libraries and of
  the language."
  (closed [:excerpt/change :string]
          [:excerpt/namespaces
           [:vector (closed [:excerpt/ns :string]
                            [:excerpt/units [:vector (closed [:excerpt/unit :uuid] [:excerpt/name :string] [:excerpt/text :string])]])]]
          [:excerpt/outside [:vector (closed [:excerpt/name :string] [:excerpt/by [:vector :string]])]]))

(defn answer
  "What `robertluo.clodolt/excerpt` says of `change`."
  {:examples {["c" {:namespaces [{:ns "a.x" :path "a/x.cljc" :units [{:id 1 :name "a.x/f" :text "(defn f [])"}]}] :outside [{:name "clojure.core/defn" :by ["a.x/f"]}]}]
              {:excerpt/change "c"
               :excerpt/namespaces [{:excerpt/ns "a.x" :excerpt/units [{:excerpt/unit 1 :excerpt/name "a.x/f" :excerpt/text "(defn f [])"}]}]
               :excerpt/outside [{:excerpt/name "clojure.core/defn" :excerpt/by ["a.x/f"]}]}}}
  [change {:keys [namespaces outside]}]
  {:excerpt/change change
   :excerpt/namespaces (vec (for [{:keys [ns units]} namespaces]
                              {:excerpt/ns ns :excerpt/units (vec (for [{:keys [id name text]} units] {:excerpt/unit id :excerpt/name name :excerpt/text text}))}))
   :excerpt/outside (vec (for [{:keys [name by]} outside] {:excerpt/name name :excerpt/by by}))})
