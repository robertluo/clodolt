(ns robertluo.clodolt.git
  "Working beside git, where a project's folder is also a Git repository.
  CloDolt is the version control and needs no git; this is for those who
  reach others through it: a change exported into a clone is committed and
  pushed there, and what a pull brought is synced into a change.

  `folder` is what `robertluo.clodolt/connect` takes of it."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]))

(defn- git
  "What git answers to `args` in `dir`, or nil when it fails or is not there."
  [dir & args]
  (try (let [{:keys [exit out]} (apply shell/sh "git" (concat args [:dir (str dir)]))]
         (when (zero? exit) out))
       (catch java.io.IOException _ nil)))

(defn paths "The paths that `git ls-files -z` printed, `out`." [out] (remove str/blank? (str/split out #"\x00")))

(defn excluding
  "Text of an exclude file, `text` or nil, with .clodolt/ in it; nil when it is."
  [text]
  (when-not (some #{".clodolt/"} (some-> text str/split-lines))
    (str text (when (and (seq text) (not (str/ends-with? text "\n"))) "\n") ".clodolt/\n")))

(defn files
  "Paths under `root` that git tracks or would track (.gitignore respected),
  or nil outside git."
  [root]
  (some-> (git root "ls-files" "-z" "--cached" "--others" "--exclude-standard") paths))

(defn exclude-view!
  "Keeps a view's records, .clodolt/, out of the Git repository `dir` is the
  root of, if any: in its .git/info/exclude, which is not committed."
  [dir]
  (when (.isDirectory (io/file dir ".git"))
    (let [f (io/file dir ".git" "info" "exclude")]
      (when-let [text (excluding (when (.isFile f) (slurp f)))]
        (io/make-parents f)
        (spit f text)))))

(def folder
  "How git keeps a folder, for `robertluo.clodolt/connect` to a directory."
  {:files files :linked exclude-view!})

(defn email
  "git's user.email, or nil."
  []
  (some-> (git "." "config" "--get" "user.email") str/trim not-empty))
