(ns robertluo.clodolt.git
  "Working beside git, where a project's folder is also a Git repository.
  CloDolt is the version control and needs no git; this is for those who
  reach others through it: a change exported into a clone is committed and
  pushed there, and what a pull brought is synced into a change.

  Core finds it through `clodolt/folder.edn` (`robertluo.clodolt.folder`)."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]))

(defn- git
  "What git answers to `args` in `dir`, or nil when it fails or is not there."
  [dir & args]
  (try (let [{:keys [exit out]} (apply shell/sh "git" (concat args [:dir (str dir)]))]
         (when (zero? exit) out))
       (catch java.io.IOException _ nil)))

(defn files
  "Paths under `root` that git tracks or would track (.gitignore respected),
  or nil outside git."
  [root]
  (some->> (git root "ls-files" "-z" "--cached" "--others" "--exclude-standard")
           (#(str/split % #"\x00"))
           (remove str/blank?)))

(defn exclude-view!
  "Keeps a view's records, .clodolt/, out of the Git repository `dir` is the
  root of, if any: in its .git/info/exclude, which is not committed."
  [dir]
  (when (.isDirectory (io/file dir ".git"))
    (let [f (io/file dir ".git" "info" "exclude")
          text (if (.isFile f) (slurp f) "")]
      (when-not (some #{".clodolt/"} (str/split-lines text))
        (io/make-parents f)
        (spit f (str text (when (and (seq text) (not (str/ends-with? text "\n"))) "\n") ".clodolt/\n"))))))

(defn email
  "git's user.email, or nil."
  []
  (some-> (git "." "config" "--get" "user.email") str/trim not-empty))
