(ns robertluo.clodolt.runtime.run-files-test
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [robertluo.clodolt.runtime.run-files :as run-files]))

(def ^:private files {"modules/inner/deps.edn" {:text "{}"} "one" {:text ""}})

(deftest deps-resolve-as-the-project-does
  (let [root (fn [p] (get-in (edn/read-string (run-files/rewrite-deps (pr-str {:deps {'a/b {:local/root p}}}) "deps.edn" "/home/p/proj" files)) [:deps 'a/b :local/root]))]
    (is (= "/home/p/other" (root "../other")) "what the run lacks: beside the project")
    (is (= "/home/p/proj/modules/in" (root "modules/in")) "nor is a part of a name the directory")
    (is (= ["modules/inner" "./modules/inner" "modules" "one" "."] (map root ["modules/inner" "./modules/inner" "modules" "one" "."])) "what it holds: its own")
    (is (= "/abs" (root "/abs")))
    (testing "wherever it stands, and with tags unknown here"
      (is (= '{:aliases {:t {:extra-deps {a/b {:local/root "/home/p/o"}}}} :x [tag 1]}
             (edn/read-string {:default (fn [_ x] ['tag x])} (run-files/rewrite-deps "{:aliases {:t {:extra-deps {a/b {:local/root \"../o\"}}}} :x #my/tag 1}" "deps.edn" "/home/p/proj" files)))))
    (let [text "{:deps   {x/y {:mvn/version \"1\"}}}"]
      (is (= text (run-files/rewrite-deps text "deps.edn" "/home/p/proj" files)) "nothing to change"))))

(deftest files-beside-a-project
  (let [with (fn [text] (assoc files "deps.edn" {:text text})) far (with "{:deps {a/b {:local/root \"../o\"}}}")]
    (is (= (assoc files "deps.edn" '{:deps {a/b {:local/root "/home/p/o"}}})
           (update (run-files/beside far "/home/p/proj") "deps.edn" (comp edn/read-string :text))))
    (is (= '{:deps {a/b {:local/root "/home/p/o"}}} (edn/read-string (get-in (run-files/beside {"bb.edn" (far "deps.edn")} "/home/p/proj") ["bb.edn" :text]))) "babashka's too")
    (is (= {:deps {'a/b {:local/root "/home/p/o"} 'c/d {:local/root "../modules/inner"} 'e/f {:local/root "/home/p/proj/web/inner"}}}
           (edn/read-string (get-in (run-files/beside (assoc files "web/bb.edn" {:text "{:deps {a/b {:local/root \"../../o\"} c/d {:local/root \"../modules/inner\"} e/f {:local/root \"inner\"}}}"}) "/home/p/proj") ["web/bb.edn" :text])))
        "one in a directory, from there")
    (is (= far (run-files/beside far nil)) "a project of no directory")
    (is (= files (run-files/beside files "/home/p/proj")) "one of no deps.edn")))
