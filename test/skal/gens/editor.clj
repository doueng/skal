(ns skal.gens.editor
  "Generators for the line editor and keys (test.check style: generators live apart
  from the properties in skal.edit-property-test, which judge them).
  gen-session yields {:buf :cur :history :steps :ring-size}, a starting line and
  a run of steps, each [:type text] or [:act action]. gen-chord yields a key chord
  map for skal.keys."
  (:require [clojure.test.check.generators :as gen]
            [skal.edit :as e]
            [skal.keys :as k]
            [skal.width :as width]))

(def ^:private text-pieces
  (gen/frequency
   [[6 (gen/elements ["a" "b" "c" "X" "Y" "0" "9" "_" "!" "$"])]
    [3 (gen/return " ")]
    [2 (gen/elements ["/" "\n" "(" ")" "-" "."])]
    [2 (gen/elements ["λ" "日" "é" "e\u0301" "😀" "👍🏻"])]]))

(def gen-text
  (gen/fmap #(apply str %) (gen/vector text-pieces 0 20)))

(def gen-nonempty-piece
  (gen/fmap #(apply str %) (gen/vector text-pieces 1 4)))

(defn- boundaries
  "Valid grapheme cluster boundaries in s (including 0 and (count s))."
  [^String s]
  (let [n (count s)]
    (loop [i 0 acc [0]]
      (if (>= i n)
        acc
        (let [j (width/next-boundary s i)]
          (recur j (conj acc j)))))))

(def gen-step
  (gen/frequency
   [[3 (gen/fmap (fn [t] [:type t]) gen-nonempty-piece)]
    [12 (gen/fmap (fn [a] [:act a]) (gen/elements (sort (keys e/actions))))]]))

(def gen-session
  (gen/let [buf gen-text
            cur (gen/elements (boundaries buf))
            history (gen/vector gen-text 0 6)
            steps (gen/vector gen-step 1 45)
            ring-size (gen/elements [1 3 10 15])]
    {:buf buf :cur cur :history history :steps steps :ring-size ring-size}))

(def gen-chord
  (gen/let [key (gen/frequency
                 [[6 (gen/fmap str (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789.,/-=;[]\\^_?+")))]
                  [3 (gen/elements (sort k/named-keys))]])
            ctrl gen/boolean alt gen/boolean shift gen/boolean]
    (cond-> {:key key} ctrl (assoc :ctrl true) alt (assoc :alt true) shift (assoc :shift true))))

(def gen-csi-or-garbage
  "Arbitrary terminal byte strings including valid, boundary, and malformed CSI sequences."
  (gen/one-of
   [(gen/elements ["" "\u001b" "\u001b[" "\u001b[9999999u" "\u001b[99999999999999999999999u"
                   "\u001b[1;0A" "\u001b[1;9A" "\u001b[97;0u" "\u001b[27;0;97~"
                   "\u001b[27;5;9999999~" "\u001b[55296u" "\u001b[65u" "\u001b[65;5u"
                   "\u001b[Z" "\u001bOA" "\u001b[2;0~" "+" "A" "a" "\r" "\t" "\u007f" "\u0000"])
    (gen/let [code (gen/one-of [(gen/choose 0 127) (gen/choose 0xD800 0xE000) (gen/choose 0x10FFFE 0x120000)])
              m (gen/choose 0 12)]
      (str "\u001b[" code ";" m "u"))
    (gen/let [m (gen/choose 0 12)
              f (gen/elements ["A" "B" "C" "D" "H" "F" "Z" "X"])]
      (str "\u001b[1;" m f))
    gen/string-ascii]))
