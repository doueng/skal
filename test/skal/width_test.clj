(ns skal.width-test
  "skal.width against Ghostty: random text of the hard cases (emoji ZWJ
  sequences, variation selectors, flags, skin tones, keycaps, Hangul jamo,
  Indic conjuncts, combining marks, controls, escape sequences, any code
  point) measures as libghostty-vt measures it (build/ghostty-probe oracle,
  test/ghostty/probe.zig; $GHOSTTY_PROBE names another). Skipped when there
  is no probe."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.width :as w]))

(def ^:private budget {:seeds [1 2 3] :trials 300})

(defn- cp-str [cp] (String. (Character/toChars cp)))

(defn- prepend?
  "Prepend marks (Arabic number signs and a few more), which Ghostty joins
  to the character after them. skal.width does not when that character is
  printable ASCII, a gap it accepts for some thirty rare code points."
  [cp]
  (= 3 (bit-and (bit-shift-right (@#'w/props cp) 2) 15)))

(def ^:private gen-piece
  "[text escape?]: a piece of text, or an escape sequence (no columns)."
  (gen/frequency
   [[6 (gen/fmap (fn [c] [(str c) false]) (gen/elements (map char (range 0x20 0x7f))))]
    [8 (gen/fmap (fn [s] [s false])
                 (gen/elements ["λ" "é" "\u0301" "\u093E" "日" "本" "ｱ" "한" "\u1100" "\u1161" "\u11A8"
                                "😀" "👍" "\uD83C\uDFFB" "\u200D" "❤" "\uFE0F" "\uFE0E" "\u20E3" "#" "1"
                                "\uD83C\uDDF8" "\uD83C\uDDEA" "👨" "👩" "👧" "\u0915" "\u094D" "\u0937"
                                "\u00AD" "\u200B" "\uFE00" "\u2764" "\u263A" "©" "\uE0067" "🏴" "│" "─" "…"]))]
    [2 (gen/fmap (fn [s] [s false]) (gen/elements ["\t" "\n" "\r" "\u0085" "\u007F"]))]
    [2 (gen/fmap (fn [s] [s true]) (gen/elements ["\u001b[31m" "\u001b[1;36m" "\u001b[0m" "\u001b[?25h"
                                                  "\u001b]133;A\u0007" "\u001b]7;file://h/日\u001b\\"]))]
    [3 (gen/fmap (fn [cp] [(cp-str cp) false])
                 (gen/such-that #(not (or (<= 0xD800 % 0xDFFF) (prepend? %))) (gen/choose 0xA0 0x10FFFF) 100))]]))

(def ^:private gen-text (gen/vector gen-piece 0 24))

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

(defn- check [prop]
  (doseq [seed (:seeds budget)]
    (let [r (tc/quick-check (:trials budget) prop :seed seed)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

(deftest widths-match-ghostty
  (if-let [{:keys [proc width]} (oracle)]
    (try
      (testing "the hard cases by name"
        (doseq [s ["👨‍👩‍👧" "❤️" "☺\uFE0F" "1️⃣" "🇸🇪" "🇸🇪🇸" "👍🏻" "क्ष" "e\u0301" "한" "\u1100\u1161\u11A8" "日本語" "λ"
                   "🏴\uDB40\uDC67\uDB40\uDC62\uDB40\uDC65\uDB40\uDC6E\uDB40\uDC67\uDB40\uDC7F"]]
          (is (= (width s) (w/display-width s)) s)))
      (check (prop/for-all [ps gen-text]
               (= (reduce + (map width (segments ps))) (w/display-width (text ps)))))
      (finally (p/destroy proc)))
    (println "widths-match-ghostty: skipped, no build/ghostty-probe (zig build ghostty-probe -Dghostty-vt=$(guix build libghostty-vt))")))

(deftest printable-ascii-is-its-length
  (check (prop/for-all [s (gen/fmap str/join (gen/vector (gen/elements (map char (range 0x20 0x7f)))))]
           (= (count s) (w/display-width s)))))

(deftest cut-keeps-whole-clusters-that-fit
  (check (prop/for-all [ps gen-text n (gen/choose 0 30)]
           (let [s (text ps) c (w/cut s n) cw (w/display-width c)]
             (and (str/starts-with? s c)
                  (<= cw n)
                  (if (<= (w/display-width s) n) (= s c) (>= cw (dec n))))))))

(deftest left-and-right-step-by-whole-characters
  (check (prop/for-all [ps gen-text]
           (let [s (text ps) n (count s)
                 rights (take-while #(< % n) (iterate #(w/next-boundary s %) 0))
                 lefts (reverse (take-while pos? (iterate #(w/prev-boundary s %) n)))]
             (and (= rights (if (pos? n) (cons 0 (butlast lefts)) ()))
                  (every? #(<= 0 (w/display-width (subs s 0 %))) rights))))))

(deftest repeated-and-cached
  (testing "the same text measures the same, from the cache too"
    (let [s (str "\u001b[1;36m" "engstrand@laptop ~/projects/skal (main)" "\u001b[0m λ ")]
      (is (= 42 (w/display-width s) (w/display-width (str s)) (w/display-width s))))))
