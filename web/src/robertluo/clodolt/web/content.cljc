(ns robertluo.clodolt.web.content
  "What a file of no code holds, as a page shows it: text, a picture or neither.
  Pure."
  (:require [clojure.string :as str]))

(defn size [bs] #?(:clj (alength ^bytes bs) :cljs (.-length bs)))

(defn size-label
  {:examples {[5] "5 B", [2048] "2 KB", [3145728] "3.0 MB"}}
  [n]
  (cond (< n 1024) (str n " B")
        (< n (* 1024 1024)) (str (quot (+ n 512) 1024) " KB")
        :else (str (/ (Math/round (/ n 104857.6)) 10.0) " MB")))

(defn text
  "The text of bytes `bs`, or nil when they are not UTF-8 text."
  [bs]
  #?(:clj (try (when-not (some zero? bs)
                 (str (.decode (.newDecoder java.nio.charset.StandardCharsets/UTF_8) (java.nio.ByteBuffer/wrap bs))))
               (catch java.nio.charset.CharacterCodingException _ nil))
     :cljs (try (when-not (.includes bs 0) (.decode (js/TextDecoder. "utf-8" #js {:fatal true}) bs))
                (catch :default _ nil))))

(defn- ending [path] (some-> (re-find #"\.([^./]+)$" (or path "")) second str/lower-case))

(defn picture-type
  "The media type of the picture at `path`, by its name; nil for what is none."
  {:examples {["a/b.PNG"] "image/png", ["b.svg"] "image/svg+xml", ["png"] nil, ["a.md"] nil}}
  [path]
  ({"png" "image/png" "jpg" "image/jpeg" "jpeg" "image/jpeg" "gif" "image/gif" "webp" "image/webp"
    "avif" "image/avif" "bmp" "image/bmp" "ico" "image/x-icon" "svg" "image/svg+xml"} (ending path)))

(defn markdown? {:examples {["a/README.md"] true, ["md"] false}} [path]
  (contains? #{"md" "markdown"} (ending path)))

(defn- base64 [bs]
  #?(:clj (.encodeToString (java.util.Base64/getEncoder) ^bytes bs)
     ;; in pieces: a call takes only so many arguments
     :cljs (js/btoa (str/join (for [i (range 0 (.-length bs) 8192)]
                                (.apply js/String.fromCharCode nil (.subarray bs i (+ i 8192))))))))

(defn shown
  "File `a` with its `:asset/text`, where it is text, and its `:asset/picture`,
  an address that holds it, where it is one: a script in it does not run there. Of
  pictures only an SVG is text too."
  [{:asset/keys [path content] :as a}]
  (when a
    (let [p (picture-type path), t (when (contains? #{nil "image/svg+xml"} p) (text content))]
      (cond-> a t (assoc :asset/text t) p (assoc :asset/picture (str "data:" p ";base64," (base64 content)))))))

(defn lines
  "How many lines `text` has, the last one ended or not."
  {:examples {["a\nb"] 2, ["a\nb\n"] 2, [""] 1, ["a\n\n"] 2}}
  [text]
  (let [n (count (re-seq #"\n" text))] (max 1 (if (str/ends-with? text "\n") n (inc n)))))
