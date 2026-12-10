#!/usr/bin/env snabb
;; Where the cursor lands after wide text, as Ghostty draws it.
;;
;;   snabb test/width_session.clj [-- CMD...]   (default: snabb -cp src -m skal.main)
;;
;; Runs skal in a pseudo-terminal (bench/pty.clj), types lines of the hard
;; cases (CJK, emoji ZWJ sequences, flags, keycaps, skin tones, combining
;; marks), and replays everything skal wrote through libghostty-vt, the library
;; Ghostty draws with, grapheme clustering on (mode 2027), by build/ghostty-probe
;; (test/ghostty/probe.zig; $GHOSTTY_PROBE names another). skal puts the
;; cursor by its own measure of the text (skal.width); Ghostty puts the text by
;; its own. They agree when the cursor sits just after the last character
;; drawn, and on a character's first cell after each Left. Exit 2 without
;; the probe.
(ns width-session
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(load-file (str root "/bench/pty.clj"))

(def probe (or (System/getenv "GHOSTTY_PROBE") (str root "/build/ghostty-probe")))
(def cols 120)
(def rows 40)
(def spacer-tail 2)
(def spacer-head 3)

(defn- b [^String s] (String. (.getBytes s "UTF-8") "ISO-8859-1"))

(defn screen
  "What libghostty-vt shows after the bytes skal wrote: {:cursor [x y] :cells
  [row [col [codepoint wide]]]}."
  [s]
  (let [r (p/sh {:in (java.io.ByteArrayInputStream. (.getBytes (str (:buf s)) "ISO-8859-1"))}
                probe "screen" (str cols) (str rows))]
    (when-not (zero? (:exit r)) (throw (ex-info (str "ghostty-probe: " (:err r)) {})))
    (json/parse-string (:out r) true)))

(defn- cell [scr x y] (get-in scr [:cells y x]))

(defn width
  "Columns of s, as Ghostty measures it."
  [s]
  (parse-long (str/trim (:out (p/sh {:in (str (json/generate-string s) "\n")} probe "oracle")))))

(defn settle
  "Reads until skal has written nothing for quiet seconds."
  ([s] (settle s 0.4 10.0))
  ([s quiet] (settle s quiet 10.0))
  ([s quiet limit]
   (let [end (+ (pty/now) limit)]
     (loop []
       (when (< (pty/now) end)
         (when (try (pty/pump s quiet)
                    (catch Exception e (if (::pty/eof (ex-data e)) false (throw e))))
           (recur)))))))

(defn starts-of
  "Columns of row from after on where a drawn character begins."
  [scr row after]
  (for [x (range after cols)
        :let [[cp wide] (cell scr x row)]
        :when (and (pos? cp) (not (#{spacer-tail spacer-head} wide)))]
    x))

(def lines
  ["echo 日本語 x"
   "echo 👨‍👩‍👧 🇸🇪 ❤️ 1️⃣ 👍🏻 x"
   "echo é ｱ 한 क्ष λ … │ x"])

(defn check [cmd env text fails]
  (let [s (pty/session cmd {:extra-env env})]
    (try
      (pty/wait-for s (b "\u00a0  "))
      (settle s)
      (pty/send! s (b text))
      (pty/wait-for s " x" 10.0 0)
      (settle s)
      (let [scr (screen s)
            [cx cy] (:cursor scr)
            ;; The last x typed: the cursor must be just after it.
            last (last (filter #(= (int \x) (first (cell scr % cy))) (range cols)))]
        (when (or (nil? last) (not= cx (inc last)))
          (swap! fails conj (format "%s: cursor at column %d, the last x at %s" (pr-str text) cx (if last last "None"))))
        ;; Each Left: the cursor on the first cell of a character (or the
        ;; input's start), never inside one, and never moving right.
        (let [first-col (if last (inc (- last (width text))) 0)
              starts (conj (set (starts-of scr cy (max 0 first-col))) (max 0 first-col))]
          (loop [k 0 prev cx]
            (when (< k (count (re-seq #"[\s\S]" text)))
              (pty/send! s "\u001b[D")
              (settle s 0.15)
              (let [[x y] (:cursor (screen s))]
                (if (or (not= y cy) (> x prev) (and (not (starts x)) (not= x prev)))
                  (swap! fails conj (format "%s: after %d Left the cursor is at column %d row %d, not on a character (starts %s)"
                                            (pr-str text) (inc k) x y (vec (sort starts))))
                  (recur (inc k) x)))))))
      (finally (pty/close! s)))))

(defn -main [& args]
  (when-not (fs/executable? probe)
    (binding [*out* *err*] (println "no ghostty-probe: zig build ghostty-probe -Dghostty-vt=$(guix build libghostty-vt)"))
    (System/exit 2))
  (let [cmd (if-let [i (some #(when (= "--" (nth args %)) %) (range (count args)))]
              (vec (drop (inc i) args))
              ["snabb" "-cp" (str root "/src") "-m" "skal.main"])
        ;; No init.clj and no history: the built-in λ prompt, no suggestions.
        env {"XDG_CONFIG_HOME" (str (fs/create-temp-dir)) "XDG_DATA_HOME" (str (fs/create-temp-dir))}
        fails (atom [])]
    (doseq [text lines] (check cmd env text fails))
    (doseq [f @fails] (println "width session:" f))
    (println "width session" (if (seq @fails) "FAILED" "ok"))
    (System/exit (if (seq @fails) 1 0))))

(apply -main *command-line-args*)
