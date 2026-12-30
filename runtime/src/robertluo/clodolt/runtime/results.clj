(ns robertluo.clodolt.runtime.results
  "Which tests are to be run, being known by the code each reaches
  (`robertluo.clodolt/tests`), and what is told of them: pure.

  A result is kept by the key of the test: of the same code it is the same. Not
  kept is that of one that asks the world, or that did not come to an end by
  itself; and none where the project runs by a library that may change under it."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; What the project runs by

(def ^:private deps-files "What says which libraries there are, by platform." {:clj #{"deps.edn"} :bb #{"deps.edn" "bb.edn"} :cljs #{"deps.edn"}})

(defn deps-file?
  "Whether the file at `path` says which libraries there are, on `platform`, or any."
  ([path] (deps-file? :bb path))
  ([platform path] (contains? (deps-files platform) (.getName (io/file path)))))

(defn- inside?
  "Whether path `p`, from directory `dir` of the project, is in it too."
  {:examples {[nil "core"] true, ["cli" "../core"] true, [nil "../core"] false, ["cli" "../../x"] false, [nil "/x"] false}}
  [dir p]
  (and (not (.isAbsolute (io/file p)))
       (not (str/starts-with? (str (.normalize (.toPath (if dir (io/file dir p) (io/file p))))) ".."))))

(defn unpinned
  "The libraries that the deps.edn files of `files`, {path {:text}}, and for babashka the
  bb.edn, name but do not fix: a directory outside the project, a version that moves.
  What a task of a bb.edn works out is code, and names none."
  {:examples {[:bb {"bb.edn" {:text "{:deps {a/a {:local/root \"../x\"}} :tasks {t (f {'b/b {:local/root libs} 'c/c {:mvn/version v}})}}"}}] ["a/a"]
              [:clj {"deps.edn" {:text "{:deps {a/a {:mvn/version \"RELEASE\"} b/b {:local/root \"b\"}}}"}}] ["a/a"]}}
  [platform files]
  (vec (sort (distinct
              (for [[path {:keys [text]}] files :when (and text (deps-file? platform path))
                    m (tree-seq coll? seq (edn/read-string {:default tagged-literal} text))
                    :when (and (map-entry? m) (map? (val m)))
                    :let [[local version] (map #(let [x (get (val m) %)] (when (string? x) x)) [:local/root :mvn/version])]
                    :when (or (and local (not (inside? (.getParent (io/file path)) local)))
                              (and version (re-find #"^(?:RELEASE|LATEST)$|-SNAPSHOT$" version)))]
                (str (key m)))))))

;; ---------------------------------------------------------------------------
;; Which are run

(defn asked
  "Of `tests`, those that are asked for: of the names `only`, or all, and on `platform`,
  or each."
  [tests {:keys [only platform]}]
  (let [only (some-> only set)]
    (filterv #(and (or (nil? only) (only (:name %))) (or (nil? platform) (= platform (:platform %)))) tests)))

(defn sorted-out
  "What is to be done of `tests`, `known` being the results kept, by key: {:run
  :known :left :unknown :nowhere}, vectors of tests, those known with their results.
  `:left` are the impure, unless `impure`; `fresh`, none is known. Where `run?` is
  false none is run: what would be is `:unknown`. `:nowhere` are those of no platform."
  [tests known {:keys [impure fresh run?] :or {run? true}}]
  (let [group (group-by #(cond (:nowhere? %) :nowhere
                               (and (:impure %) (not impure)) :left
                               (and (not fresh) (not (:impure %)) (known (:key %))) :known
                               run? :run
                               :else :unknown)
                        tests)]
    {:run (vec (:run group))
     :left (vec (:left group))
     :unknown (vec (:unknown group))
     :nowhere (vec (:nowhere group))
     :known (mapv #(assoc % :result (known (:key %)) :kept? true) (:known group))}))

(defn batches
  "`tests` by where they run: [[[platform directory] tests]]."
  [tests]
  (let [where (juxt :platform :directory), of (group-by where tests)]
    (mapv (juxt identity of) (distinct (map where tests)))))

(defn no-runner
  "What `platform` answers for `tests` where the server has nothing to run it by."
  [platform tests]
  {:results (mapv (constantly {:passed? false :ended {:type "not-found" :at [] :message (str "Is `" ({:cljs "node"} platform (name platform)) "` on the server's PATH?")}}) tests)})

(defn all-told
  "`tests` with the `:result` of each, `ask` answering for some: {:results}, of the
  first of them, in order, or {:thrown}, where the process ended. The rest are
  asked again; those it ended with, by halves, until it is known which."
  [ask tests]
  (loop [done [], todo (list (vec tests))]
    (let [[now & more] todo]
      (cond
        (empty? todo) done
        (empty? now) (recur done more)
        :else (let [{:keys [results thrown]} (ask now), n (count results)]
                (cond (pos? n) (recur (into done (map #(assoc %1 :result %2) now results)) (conj more (subvec now n)))
                      (= 1 (count now)) (recur (conj done (assoc (first now) :result {:passed? false :ended (or thrown {:message "No answer" :type "ended" :at []})})) more)
                      :else (let [half (quot (count now) 2)]
                              (recur done (conj more (subvec now half) (subvec now 0 half))))))))))

(defn to-keep
  "Of `ran`, tests with results, what is kept: {platform {key result}}. `unpinned` are
  the libraries that are not fixed, by platform."
  [ran unpinned]
  (reduce (fn [m [platform key result]] (assoc-in m [platform key] result)) {}
          (for [{:keys [platform key impure result]} ran
                 :when (and (empty? (unpinned platform)) (not impure) (not-any? result [:late :ended :failed :absent]))]
             [platform key result])))

;; ---------------------------------------------------------------------------
;; What is told

(defn answer
  "What is told of the tests `ran`, with those of the plan; `unpinned` by platform.
  `ignored` are the platforms of the project that nothing runs on here."
  [{:keys [known left unknown nowhere]} ran unpinned ignored]
  (let [said #(select-keys % [:in :name :file :platform :impure])
        unpinned (vec (sort (distinct (mapcat unpinned (distinct (map :platform (concat known left unknown ran)))))))
        told (->> (concat known (map #(assoc % :kept? false) ran))
                  (sort-by (juxt :name :file))
                  (mapv #(merge (select-keys % [:in :name :file :platform :examples? :impure :kept?]) (:result %))))]
    (cond-> {:passed? (every? :passed? told) :tests told :left (mapv said left)}
      (seq unknown) (assoc :unknown (mapv said unknown))
      (seq nowhere) (assoc :nowhere (mapv said nowhere))
      (seq ignored) (assoc :ignored (vec ignored))
      (seq unpinned) (assoc :unpinned unpinned))))
