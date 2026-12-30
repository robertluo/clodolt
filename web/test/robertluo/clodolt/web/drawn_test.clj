(ns robertluo.clodolt.web.drawn-test
  "That the pages are drawn as they are, whatever was drawn before: what the drawing
  library is trusted with."
  (:require [clojure.test :refer [deftest is]]
            [replicant.core]
            [replicant.mutation-log :as drawn]
            [robertluo.clodolt.web.state :as state]
            [robertluo.clodolt.web.views :as views]))

(defn- page
  "The page of a project whose changes are `cs`, [id commit description & branches] each."
  [cs]
  (views/page (-> (assoc state/initial :route {:page :log :project "t"})
                  (state/arrived [:schema] {:schema [:map [:projects [:map [:t [:map [:changes :any]]]]]]})
                  (state/arrived [:log "t"] {'branches [] 'changes (vec (for [[[id commit description & branches] [below]] (partition-all 2 1 cs)]
                                                                         {:change/id id :change/commit commit :change/description description :change/branches (vec branches)
                                                                          :change/date #inst "2026-12-30" :change/parents (if below [below] [])}))}))))

(defn- appended "As a browser does it: what is put at the end is where it was no more." [el child]
  (drawn/set-parent child el)
  (swap! el update :children (fn [cs] (conj (vec (remove #(identical? child %) cs)) child))))

(defn- shown [drawing] (drawn/->hiccup (first (:children (:element (:el drawing))))))

(defn- all-right?
  "Whether each of `pages`, drawn over the one before, is as when drawn alone."
  [pages]
  (loop [[p & more] pages, before nil]
    (or (nil? p)
        (let [now (drawn/render (:element (:el before)) p (:vdom before))]
          (and (= (shown now) (shown (drawn/render nil p))) (recur more now))))))

(deftest a-row-that-moves-and-changes
  (with-redefs [drawn/-append-child appended, drawn/log (constantly nil), replicant.core/*dispatch* (constantly nil)]
    (is (all-right? (map page [[["k" "1" "K"] ["l" "2" "L"] ["m" "3" "M"]]
                               [["m" "4" "M" "main"] ["k" "1" "K"] ["l" "2" "L"]]
                               [["m" "4" "M" "main" "b"] ["n" "5" "N"] ["k" "1" "K"] ["l" "2" "L"]]
                               [["k" "6" "K" "b"] ["m" "4" "M"] ["n" "5" "N"]]]))
        "as when a change comes in")
    (is (all-right? (map page [[["k" "1" "K"] ["l" "2" "L"] ["m" "3" "M"]]
                               [["l" "4" "L2"] ["k" "1" "K"] ["l" "2" "L" "main@origin"] ["m" "3" "M"]]
                               [["l" "5" "L3"] ["k" "1" "K"] ["l" "2" "L" "main@origin"] ["m" "3" "M"]]
                               [["k" "1" "K"] ["l" "5" "L3"] ["m" "3" "M"]]]))
        "one of two versions, which come and go")))
