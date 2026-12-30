(ns robertluo.clodolt.web.diff-test
  "What a change's page says of what is no code."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [robertluo.clodolt.web.views :as views]))

(defn- said [entries]
  (str/join " " (filter string? (tree-seq coll? seq (#'views/diff-body {} {} "c1" entries)))))

(deftest platforms
  (let [cljs {:platform/name :cljs :platform/in ["site" "web"]}
        page (said [{:diff/collection :platforms :diff/status :added :diff/new cljs}
                    {:diff/collection :platforms :diff/status :removed :diff/old {:platform/name :bb}}])]
    (is (str/includes? page ":cljs  in site, web"))
    (is (str/includes? page ":bb  for all code"))
    (is (not (str/includes? page "Nothing.")))
    (is (str/includes? (said []) "Nothing."))))
