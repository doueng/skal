;; A small terminal emulator for tests: feeds the bytes a program wrote and
;; keeps the screen they leave, for the escapes skal's editor writes (cursor
;; moves, erase, SGR, modes, OSC). Every character takes one column.
(ns vt
  (:require [clojure.string :as str]))

(def ^:private token
  ;; A CSI, an OSC, any other escape with the character after it, or one character.
  #"\x1b\[([0-9;?]*)([ -/]*)([@-~])|\x1b\][^\x07\x1b]*(?:\x07|\x1b\\)|\x1b[\s\S]?|[\s\S]")

(defn- blank [cols] (vec (repeat cols " ")))

(defn screen
  ([] (screen 40 120))
  ([rows cols]
   {:rows rows :cols cols :grid (vec (repeat rows (blank cols))) :r 0 :c 0
    ;; the cursor sits past the last column
    :pending false}))

(defn- lf [{:keys [r rows cols] :as s}]
  (if (= r (dec rows))
    (update s :grid #(conj (subvec % 1) (blank cols)))
    (update s :r inc)))

(defn- put [s ch]
  (let [s (if (:pending s) (-> s (assoc :c 0) lf (assoc :pending false)) s)
        {:keys [r c cols]} s
        s (assoc-in s [:grid r c] ch)]
    (if (= c (dec cols)) (assoc s :pending true) (update s :c inc))))

(defn- erase-from [row c cols] (into (subvec row 0 c) (repeat (- cols c) " ")))

(defn- csi [{:keys [rows cols r c] :as s} params final]
  (let [ps (if (seq params)
             (mapv #(if (re-matches #"\d+" %) (parse-long %) 0)
                   (str/split (str/replace params #"^\?+" "") #";" -1))
             [])
        p0 (get ps 0)
        n (if (and p0 (pos? p0)) p0 1)
        s (assoc s :pending false)]
    (case final
      "A" (assoc s :r (max 0 (- r n)))
      "B" (assoc s :r (min (dec rows) (+ r n)))
      "C" (assoc s :c (min (dec cols) (+ c n)))
      "D" (assoc s :c (max 0 (- c n)))
      "G" (assoc s :c (min (dec cols) (dec n)))
      "H" (let [p1 (get ps 1)]
            (assoc s
                   :r (min (dec rows) (dec (if (and p0 (pos? p0)) p0 1)))
                   :c (min (dec cols) (dec (if (and p1 (pos? p1)) p1 1)))))
      "J" (case (or p0 0)
            0 (-> s
                  (update-in [:grid r] erase-from c cols)
                  (update :grid (fn [g] (into (subvec g 0 (inc r)) (repeat (- rows r 1) (blank cols))))))
            (2 3) (assoc s :grid (vec (repeat rows (blank cols))))
            s)
      "K" (case (or p0 0)
            0 (update-in s [:grid r] erase-from c cols)
            2 (assoc-in s [:grid r] (blank cols))
            s)
      ;; m, h, l, q, n, c, u and the rest change no cells.
      s)))

(defn feed
  "The screen after TEXT, a string, is written to it."
  [s text]
  (reduce (fn [{:keys [c cols] :as s} [tok params _ final]]
            (cond final (csi s params final)
                  (str/starts-with? tok "\u001b") s
                  :else
                  (case tok
                    "\r" (assoc s :c 0 :pending false)
                    "\n" (-> s lf (assoc :pending false))
                    "\b" (assoc s :c (max 0 (dec c)) :pending false)
                    "\t" (assoc s :c (min (dec cols) (* 8 (inc (quot c 8)))))
                    (if (>= (.codePointAt ^String tok 0) 32) (put s tok) s))))
          s
          (re-seq token text)))

(defn rstrip
  "S without trailing whitespace as Python's str.rstrip counts it: with the
  no-break space, which skal's prompt ends in."
  [s]
  (str/replace s #"[\s\x1c-\x1f\x85\xa0\x{1680}\x{2000}-\x{200a}\x{2028}\x{2029}\x{202f}\x{205f}\x{3000}]+$" ""))

(defn lines
  "The screen's rows, trailing blanks and blank rows at the end dropped."
  [s]
  (let [ls (mapv #(rstrip (apply str %)) (:grid s))]
    (loop [ls ls] (if (and (seq ls) (= "" (peek ls))) (recur (pop ls)) ls))))
