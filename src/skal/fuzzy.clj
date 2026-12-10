(ns skal.fuzzy
  "fzf's matching for Ctrl+R: a query is terms apart by spaces, all of
  which must match. A term is fuzzy (its letters in order, gaps allowed),
  'exact, ^prefix, suffix$, ^equal$, or after ! one that must not match
  (!text is exact; !'text fuzzy), and a | between words takes either,
  matched ignoring case unless the term has a capital (fzf's smart case).
  Not here: fzf's 'word-boundary' terms and its folding of accents.

  Scores are fzf's (src/algo/algo.go, FuzzyMatchV1 and calculateScore):
  16 a letter, -3 to open a gap and -1 to widen it, and a bonus for a
  letter that starts a word (8), starts a camelCase hump or number (7),
  is punctuation (8), or follows another match (4, or the bonus its run
  began with); a term's first letter's bonus counts twice. These are
  --scheme=history's: a space and / , : ; | are equal boundaries, and
  equal scores keep the newer line first. fzf's default --algo=v2 finds
  the best-scoring place for the letters; this is --algo=v1, the first
  place shrunk to its shortest, which fzf also uses on long lines: v2's
  table per line is too slow interpreted."
  (:require [clojure.string :as str]))

(def ^:private score-match 16)
(def ^:private gap-start -3)
(def ^:private gap-extension -1)
(def ^:private bonus-boundary 8)
(def ^:private bonus-non-word 8)
(def ^:private bonus-camel (+ bonus-boundary gap-extension))
(def ^:private bonus-consecutive (- (+ gap-start gap-extension)))
(def ^:private bonus-boundary-white bonus-boundary)
(def ^:private bonus-boundary-delimiter bonus-boundary)

(defn- char-class
  "fzf's classes, in its order: :white :non-word :delimiter :lower :upper
  :letter :number."
  [c]
  (let [c (char c)]
    (cond (Character/isWhitespace c) :white
          (Character/isLowerCase c) :lower
          (Character/isUpperCase c) :upper
          (Character/isDigit c) :number
          (Character/isLetter c) :letter
          (#{\/ \, \: \; \|} c) :delimiter
          :else :non-word)))

(defn- bonus
  "The bonus for a letter of class cls after one of class prev."
  [prev cls]
  (cond
    (and (not= cls :white) (= prev :white)) bonus-boundary-white
    (and (not= cls :white) (= prev :delimiter)) bonus-boundary-delimiter
    (and (not= cls :white) (= prev :non-word)) bonus-boundary
    (or (and (= prev :lower) (= cls :upper)) (and (not= prev :number) (= cls :number))) bonus-camel
    (#{:non-word :delimiter} cls) bonus-non-word
    (= cls :white) bonus-boundary-white
    :else 0))

(defn- score-span
  "fzf's calculateScore: the score of pat matched in text (folded as pat
  is) within [from, to), and the matched indices."
  [^String text ^String folded ^String pat from to]
  (let [m (count pat)]
    (loop [i from, pi 0, score 0, gap? false, run 0, first-bonus 0
           prev (if (pos? from) (char-class (.charAt text (dec from))) :white)
           pos (transient [])]
      (if (or (>= i to) (>= pi m))
        [score (persistent! pos)]
        (let [cls (char-class (.charAt text i))]
          (if (= (.charAt folded i) (.charAt pat pi))
            (let [b (bonus prev cls)
                  fb (cond (zero? run) b
                           (and (>= b bonus-boundary) (> b first-bonus)) b
                           :else first-bonus)
                  b (if (zero? run) b (max b fb bonus-consecutive))]
              (recur (inc i) (inc pi) (+ score score-match (if (zero? pi) (* 2 b) b))
                     false (inc run) fb cls (conj! pos i)))
            (recur (inc i) pi (+ score (if gap? gap-extension gap-start))
                   true 0 0 cls pos)))))))

(defn- fuzzy
  "FuzzyMatchV1: the first place pat's letters appear in order, shrunk from
  its end back to the shortest such run, scored; nil when they don't."
  [text ^String folded ^String pat]
  (let [m (count pat)]
    (if (zero? m)
      [0 []]
      (when-let [end (loop [i 0 at 0]
                       (if (= i m)
                         at
                         (let [j (.indexOf folded (int (.charAt pat i)) (int at))]
                           (when (>= j 0) (recur (inc i) (inc j))))))]
        (let [start (loop [i (dec m) at (dec end)]
                      (let [j (.lastIndexOf folded (int (.charAt pat i)) (int at))]
                        (if (zero? i) j (recur (dec i) (dec j)))))]
          (score-span text folded pat start end))))))

(defn fold
  "s in lower case, letter for letter so indices stay the same."
  [^String s]
  (let [a (.toCharArray s)]
    (dotimes [i (alength a)] (aset a i (Character/toLowerCase (aget a i))))
    (String. a)))

(defn- term
  "A query word as fzf's parseTerms reads it, {:kind :fuzzy|:exact|:prefix
  |:suffix|:equal :not? :pat :fold?}, or nil when nothing is left of it."
  [w]
  (let [fold? (= w (fold w))
        w (if fold? (fold w) w)
        [not? kind w] (if (str/starts-with? w "!") [true :exact (subs w 1)] [false :fuzzy w])
        [kind w] (if (and (not= w "$") (str/ends-with? w "$")) [:suffix (subs w 0 (dec (count w)))] [kind w])
        [kind w] (cond (str/starts-with? w "'") [(if not? :fuzzy :exact) (subs w 1)]
                       (str/starts-with? w "^") [(if (= kind :suffix) :equal :prefix) (subs w 1)]
                       :else [kind w])]
    (when (seq w) {:kind kind :not? not? :pat w :fold? fold?})))

(defn parse
  "A query's terms in sets: a line must match some term of every set.
  Words apart by spaces are sets of one; a | between words joins them in
  one set; a backslash before a space keeps it in the word."
  [q]
  (let [words (map #(str/replace % "\t" " ") (str/split (str/replace (str/trim q) "\\ " "\t") #" +"))]
    (loop [[w & more :as ws] words sets [] set [] new? false bar? false]
      (cond
        (empty? ws) (cond-> sets (seq set) (conj set))
        (and (= w "|") (seq set) (not bar?)) (recur more sets set false true)
        :else (if-let [t (term w)]
                (if new?
                  (recur more (conj sets set) [t] true false)
                  (recur more sets (conj set t) true false))
                (recur more sets set new? false))))))

(defn- exact-at
  "Where pat is in hay as fzf's exact match takes it: the first place that
  starts a word, else the first place at all; nil when it is not there."
  [^String text ^String hay ^String pat]
  (loop [i (.indexOf hay pat) best nil best-bonus -1]
    (if (neg? i)
      best
      (let [b (if (zero? i) bonus-boundary-white (bonus (char-class (.charAt text (dec i))) (char-class (.charAt text i))))
            [best best-bonus] (if (> b best-bonus) [i b] [best best-bonus])]
        (if (>= b bonus-boundary) best (recur (.indexOf hay pat (int (inc i))) best best-bonus))))))

(defn- match-term
  "[score indices] where one term is in text, or nil; ! is not heeded here."
  [{:keys [kind pat fold?]} ^String text ^String lower]
  (let [^String hay (if fold? lower text)
        n (count pat)
        at (fn [i] (score-span text hay pat i (+ i n)))]
    (case kind
      :fuzzy (fuzzy text hay pat)
      :exact (some-> (exact-at text hay pat) at)
      :prefix (when (.startsWith hay ^String pat) (at 0))
      :suffix (when (.endsWith hay ^String pat) (at (- (count hay) n)))
      :equal (when (= hay pat) (at 0)))))

(defn match
  "{:score :pos} when text matches a term of every set, the first that
  does, pos the matched indices in order; nil when a set fails. lower is
  (fold text), given to save folding it again at each key."
  ([sets text] (match sets text (fold text)))
  ([sets text lower]
   (loop [ss sets score 0 pos []]
     (if-let [s (first ss)]
       ;; fzf's extendedMatch: the first term found counts; a ! term not
       ;; found lets the set pass with 0 unless a later term is found.
       (when-let [[sc p] (reduce (fn [acc t]
                                   (let [m (match-term t text lower)]
                                     (cond (and m (:not? t)) acc
                                           m (reduced m)
                                           (:not? t) [0 []]
                                           :else acc)))
                                 nil s)]
         (recur (next ss) (+ score sc) (into pos p)))
       {:score score :pos (vec (distinct (sort pos)))}))))

(defn candidates
  "History lines (oldest first) as Ctrl+R searches them: newest first, each
  once, with its lower case."
  [lines]
  (let [seen (java.util.HashSet.)]
    (into [] (comp (filter #(.add seen %)) (map (fn [l] {:line l :lower (fold l)})))
          (rseq (vec lines)))))

(defn search
  "The candidates matching query as [{:line :score :pos}], best first and,
  at equal scores, newest first; for a blank query all of them, newest first."
  [cands query]
  (let [terms (parse query)]
    (if (empty? terms)
      (mapv (fn [{:keys [line]}] {:line line :score 0 :pos []}) cands)
      (->> cands
           (keep-indexed (fn [i {:keys [line lower]}]
                           (when-let [m (match terms line lower)]
                             (assoc m :line line :i i))))
           (sort-by (juxt (comp - :score) :i))
           (mapv #(dissoc % :i))))))
