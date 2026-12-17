(ns skal.width-test
  "skal.width against Ghostty: random text of the hard cases (emoji ZWJ
  sequences, variation selectors, flags, skin tones, keycaps, Hangul jamo,
  Indic conjuncts, combining marks, C0/C1 controls, valid & malformed escape
  sequences, any code point) measures as libghostty-vt measures it
  (build/ghostty-probe oracle, test/ghostty/probe.zig; $GHOSTTY_PROBE names
  another). Skipped when there is no probe."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.pbt :as pbt]
            [skal.width :as w]))

(defn- cp-str [cp] (String. (Character/toChars cp)))

(defn- prepend?
  "Prepend marks (Arabic number signs and a few more), which Ghostty joins
  to the character after them. skal.width does not when that character is
  printable ASCII, a gap it accepts for some thirty rare code points."
  [cp]
  (= 3 (bit-and (bit-shift-right (@#'w/props cp) 2) 15)))

(def ^:private gen-plain-piece
  "Pieces without escape sequences (for boundary & grapheme cluster tests)."
  (gen/frequency
   [[6 (gen/fmap str (gen/elements (map char (range 0x20 0x7f))))]
    [8 (gen/elements ["λ" "é" "\u0301" "\u093E" "日" "本" "ｱ" "한" "\u1100" "\u1161" "\u11A8"
                      "😀" "👍" "\uD83C\uDFFB" "\u200D" "❤" "\uFE0F" "\uFE0E" "\u20E3" "#" "1"
                      "\uD83C\uDDF8" "\uD83C\uDDEA" "👨" "👩" "👧" "\u0915" "\u094D" "\u0937"
                      "\u00AD" "\u200B" "\uFE00" "\u2764" "\u263A" "©" "\uE0067" "🏴" "│" "─" "…"])]
    [2 (gen/elements ["\u0000" "\u0007" "\t" "\n" "\r" "\u001f" "\u007F" "\u0080" "\u0085" "\u009b"])]
    [3 (gen/fmap cp-str
                 (gen/such-that #(not (or (<= 0xD800 % 0xDFFF) (prepend? %))) (gen/choose 0xA0 0x10FFFF) 100))]]))

(def ^:private gen-piece
  "[text escape?]: a piece of text, or a valid escape sequence (no columns)."
  (gen/frequency
   [[16 (gen/fmap (fn [s] [s false]) gen-plain-piece)]
    [3 (gen/fmap (fn [s] [s true])
                 (gen/elements ["\u001b[31m" "\u001b[1;36m" "\u001b[0m" "\u001b[?25h"
                                "\u001b]133;A\u0007" "\u001b]7;file://h/日\u001b\\"]))]]))

(def ^:private gen-malformed-esc
  "Truncated or malformed escape sequences plus controls."
  (gen/elements ["\u001b" "\u001b[" "\u001b[1" "\u001b[1;3" "\u001b]133;A"
                 "\u001b(" "\u0000" "\u001f" "\u0080" "\u009b" "\u009b31m"]))

(def ^:private gen-text (gen/vector gen-piece 0 24))
(def ^:private gen-plain-text (gen/fmap #(apply str %) (gen/vector gen-plain-piece 0 20)))

(defn- text [pieces] (apply str (map first pieces)))
(defn- segments
  "The text of pieces between escape sequences: skal.width measures each on
  its own (a cluster does not join across an escape)."
  [pieces]
  (map #(apply str (map first %)) (remove (comp second first) (partition-by second pieces))))

(def ^:private probe
  (or (System/getenv "GHOSTTY_PROBE")
      (str (fs/path (fs/parent (fs/parent (fs/parent (fs/absolutize *file*)))) "build" "ghostty-probe"))))

(defn- oracle
  "A running ghostty-probe oracle, or nil without the probe."
  []
  (when (fs/executable? probe)
    (let [proc (p/process [probe "oracle"] {:err :inherit})
          in (io/writer (:in proc))
          out (io/reader (:out proc))]
      (.write in (str (json/generate-string "a") "\n"))
      (.flush in)
      (when (.readLine out)
        {:proc proc
         :width (fn [s] (.write in (str (json/generate-string s) "\n")) (.flush in) (parse-long (.readLine out)))}))))

(deftest widths-match-ghostty
  (if-let [{:keys [proc width]} (oracle)]
    (try
      (testing "the hard cases by name"
        (doseq [s ["👨‍👩‍👧" "❤️" "☺\uFE0F" "1️⃣" "🇸🇪" "🇸🇪🇸" "👍🏻" "क्ष" "e\u0301" "한" "\u1100\u1161\u11A8" "日本語" "λ"
                   "🏴\uDB40\uDC67\uDB40\uDC62\uDB40\uDC65\uDB40\uDC6E\uDB40\uDC67\uDB40\uDC7F"]]
          (is (= (width s) (w/display-width s)) s)))
      (pbt/check!
       (prop/for-all [ps gen-text]
         (pbt/reached! (some second ps) :has-escape)
         (pbt/reached! (some #(and (not (second %)) (> (w/display-width (first %)) 1)) ps) :wide-char)
         (= (reduce + (map width (segments ps))) (w/display-width (text ps))))
       {:trials 250 :ns 'skal.width-test :reach #{:has-escape :wide-char}})
      (finally (p/destroy proc)))
    (println "widths-match-ghostty: skipped, no build/ghostty-probe (zig build ghostty-probe -Dghostty-vt=$(guix build libghostty-vt))")))

(deftest malformed-escapes-and-controls-are-total
  (pbt/check!
   (prop/for-all [parts (gen/vector (gen/one-of [gen-malformed-esc gen-plain-piece]) 0 20)
                  n (gen/choose 0 30)]
     (let [s (apply str parts)
           dw (w/display-width s)
           c (w/cut s n)]
       (pbt/reached! (str/includes? s "\u001b") :esc)
       (pbt/reached! (str/includes? s "\u0000") :nul)
       (and (integer? dw) (<= 0 dw)
            (str/starts-with? s c)
            (<= (w/display-width c) n))))
   {:trials 200 :ns 'skal.width-test :reach #{:esc :nul}}))

(deftest printable-ascii-is-its-length
  (pbt/check!
   (prop/for-all [s (gen/fmap str/join (gen/vector (gen/elements (map char (range 0x20 0x7f)))))]
     (= (count s) (w/display-width s)))
   {:trials 200 :ns 'skal.width-test}))

(deftest cut-keeps-whole-clusters-that-fit
  (pbt/check!
   (prop/for-all [s gen-plain-text
                  n (gen/choose 0 30)]
     (let [c (w/cut s n)
           cw (w/display-width c)
           full? (<= (w/display-width s) n)]
       (pbt/reached! full? :fits-all)
       (pbt/reached! (and (not full?) (pos? n)) :trimmed)
       (pbt/reached! (and (not full?) (< cw n)) :wide-boundary-gap)
       (and (str/starts-with? s c)
            (<= cw n)
            (if full?
              (= s c)
              ;; Exact maximality: adding the next grapheme cluster would exceed n.
              (let [nxt-end (w/next-boundary s (count c))]
                (> (w/display-width (subs s 0 nxt-end)) n))))))
   {:trials 250 :ns 'skal.width-test :reach #{:fits-all :trimmed :wide-boundary-gap}}))

(defn- not-low-surrogate? [^String s i]
  (or (>= i (count s))
      (let [c (int (.charAt s i))]
        (not (<= 0xDC00 c 0xDFFF)))))

(deftest left-and-right-step-by-whole-characters
  (pbt/check!
   (prop/for-all [s gen-plain-text]
     (let [n (count s)
           rights (vec (take-while #(< % n) (iterate #(w/next-boundary s %) 0)))
           lefts (vec (reverse (take-while pos? (iterate #(w/prev-boundary s %) n))))
           bounds (if (pos? n) (conj rights n) [0])]
       (pbt/reached! (some #(<= 0xD800 (int %) 0xDBFF) s) :has-surrogate)
       (and (= rights (if (pos? n) (vec (cons 0 (butlast lefts))) []))
            (every? #(not-low-surrogate? s %) bounds)
            (= (w/display-width s)
               (reduce + 0 (map (fn [[a b]] (w/display-width (subs s a b)))
                                (partition 2 1 bounds)))))))
   {:trials 250 :ns 'skal.width-test :reach #{:has-surrogate}}))

(deftest repeated-and-cached-across-evictions
  ;; Crosses the 64-slot hash cache with >80 distinct non-ASCII strings and verifies
  ;; cached results always match fresh measurements.
  (pbt/check!
   (prop/for-all [xs (gen/vector (gen/fmap #(str "\u001b[1;36m" % "\u001b[0m λ") gen-plain-text) 80 96)]
     (let [first-pass (mapv w/display-width xs)
           second-pass (mapv w/display-width xs)
           fresh-pass (mapv #(@#'w/measure %) xs)]
       (and (= first-pass second-pass)
            (= first-pass fresh-pass))))
   {:trials 15 :max-size 20 :ns 'skal.width-test}))
