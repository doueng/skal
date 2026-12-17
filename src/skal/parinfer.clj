(ns skal.parinfer
  "Clojure at the prompt, the parinfer way, from one reader scan (scan):
  indentation says where each form ends. Enter inside an open form starts a
  new line indented under it (indent); Enter on a blank line closes every open
  form where its indentation ends and runs the line (close). Unlike parinfer's
  indent mode this only inserts closers, so it never drops one you typed. =
  in normal mode formats lines (reindent) in Clojure's community style, as
  Tern indents, and typing keeps brackets paired (type-char, delete-back)."
  (:require [clojure.string :as str]))

(def ^:private closer {\( \) \[ \] \{ \}})

(defn- delim? [c] (or (Character/isWhitespace (char c)) (= c \,) (#{\( \) \[ \] \{ \} \" \;} c)))

(defn scan
  "The reader state at pos in s: :stack, the open forms outermost first, each
  {:open i :ch \\( :kids [{:start :end :kind :atom|:coll|:string}]}, and
  where pos falls: :in-string?, :in-comment? with :comment where it starts,
  :escape? (right after a backslash that takes the next character)."
  [^String s pos]
  (let [pos (min pos (count s))
        add (fn [stack kid] (if (seq stack) (update-in stack [(dec (count stack)) :kids] conj kid) stack))]
    (loop [i 0 stack []]
      (if (>= i pos)
        {:stack stack}
        (let [c (.charAt s i)]
          (cond
            (= c \;) (let [e (or (str/index-of s "\n" i) (count s))]
                       (if (>= e pos) {:stack stack :in-comment? true :comment i} (recur e stack)))
            (= c \") (let [e (loop [j (inc i)]
                               (cond (>= j (count s)) nil
                                     (= \\ (.charAt s j)) (recur (+ j 2))
                                     (= \" (.charAt s j)) (inc j)
                                     :else (recur (inc j))))]
                        (if (or (nil? e) (>= e pos))
                          ;; pos inside: after a backslash when an odd run of them ends there.
                          {:stack stack :in-string? (or (nil? e) (< pos e))
                           :escape? (and (or (nil? e) (< pos e))
                                         (odd? (count (take-while #(= \\ %) (reverse (subs s (inc i) pos))))))}
                          (recur e (add stack {:start i :end e :kind :string}))))
            (#{\( \[ \{} c) (recur (inc i) (conj stack {:open i :ch c :kids []}))
            ;; A closer that does not match the open form is ignored.
            (#{\) \] \}} c) (if (and (seq stack) (= c (closer (:ch (peek stack)))))
                              (let [f (peek stack)]
                                (recur (inc i) (add (pop stack) {:start (:open f) :end (inc i) :kind :coll})))
                              (recur (inc i) stack))
            (or (Character/isWhitespace c) (= c \,)) (recur (inc i) stack)
            :else (let [e (loop [j (if (= c \\) (+ i 2) (inc i))]
                            (if (and (< j (count s)) (not (delim? (.charAt s j)))) (recur (inc j)) j))]
                    (if (and (= c \\) (= pos (inc i)))
                      {:stack stack :escape? true}
                      (recur (min e (max pos (inc i)) (count s))
                             (if (> e pos) stack (add stack {:start i :end e :kind :atom})))))))))))


(defn- line-start-of [^String s i]
  (if-let [j (str/last-index-of s "\n" (dec i))] (if (< j i) (inc j) 0) 0))

(defn- col [s i] (- i (line-start-of s i)))

(defn- indent-of [^String line] (count (take-while #(or (= \space %) (= \tab %)) line)))

(defn- leading-closers
  "Leading closing delimiters on line (after indentation), as a vector of chars."
  [^String line]
  (vec (take-while #(#{\) \] \}} %) (drop-while #(or (= \space %) (= \tab %)) line))))

(defn- append-closers
  "Line with closers added at the end of its code, before a comment."
  [^String line comment closers]
  (if (empty? closers)
    line
    (let [cut (if comment (count (str/trimr (subs line 0 comment))) (count (str/trimr line)))]
      (str (subs line 0 cut) (apply str closers) (subs line cut)))))

(defn- line-offsets [lines] (vec (reductions + 0 (map #(inc (count %)) lines))))

(defn- line-info
  "Line i of lines, whose text is text: :comment, where a ; comment starts
  in it; :closes?, whether it holds code and starts outside a string, so its
  indentation closes forms; :code?, whether it holds code and ends outside a
  string, so closers can go at its end."
  [text lines offs i]
  (let [line (nth lines i)
        start (scan text (offs i))
        end (scan text (+ (offs i) (count line)))
        cmt (when (:in-comment? end) (- (:comment end) (offs i)))
        code? (not (str/blank? (subs line 0 (or cmt (count line)))))]
    {:start start :comment cmt
     :closes? (and code? (not (:in-string? start)))
     :code? (and code? (not (:in-string? end)))}))

(defn close
  "s with each open form closed at the end of the last line before a line
  indented at or left of its opening bracket, or at the very end. nil when a
  string is still open."
  [s]
  (loop [lines (vec (str/split s #"\n" -1)) i 0 last-code nil]
    (let [text (str/join "\n" lines)
          offs (line-offsets lines)]
      (if (= i (count lines))
        (let [st (scan text (count text))]
          (when-not (:in-string? st)
            (let [closers (map (comp closer :ch) (rseq (:stack st)))]
              (str/join "\n" (cond-> lines last-code (update (:i last-code) append-closers (:comment last-code) closers))))))
        (let [{:keys [start comment closes? code?]} (line-info text lines offs i)
              line (nth lines i)
              ;; The forms opened at or right of this line's indentation end above it,
              ;; except any forms that leading closers on this line close themselves.
              shut (when (and closes? last-code)
                     (let [k (indent-of line)
                           raw-shut (vec (drop-while #(< (col text (:open %)) k) (:stack start)))
                           lead (leading-closers line)]
                       (if (empty? lead)
                         (rseq raw-shut)
                         (let [rstack (vec (rseq (:stack start)))
                               s (count raw-shut)
                               l (count lead)
                               matches? (fn [m]
                                          (and (<= (+ m l) (count rstack))
                                               (every? (fn [idx]
                                                         (= (nth lead idx) (closer (:ch (nth rstack (+ m idx))))))
                                                       (range l))))
                               base (max 0 (- s l))
                               m (or (first (filter matches? (range base -1 -1)))
                                     (first (filter matches? (range (inc base) (inc s)))))]
                           (if m (take m (rseq raw-shut)) ())))))]
          (recur (cond-> lines (seq shut) (update (:i last-code) append-closers (:comment last-code) (map (comp closer :ch) shut)))
                 (inc i)
                 (if code? {:i i :comment comment} last-code)))))))

;; ------------------------------------------------------------ indentation

;; Forms whose body is indented two spaces, as in Clojure's community style.
;; The same table as Tern's (src/lisp/lisp.zig), so both indent alike.
(def body-forms
  #{"def" "defn" "defn-" "defmacro" "defmethod" "defmulti" "defonce" "defprotocol"
    "defrecord" "deftype" "deftest" "defspec" "fn" "let" "letfn" "loop"
    "binding" "when" "when-not" "when-let" "when-some" "when-first" "if-let" "if-some"
    "if" "if-not" "do" "doseq" "dotimes" "doto" "for" "case"
    "cond" "condp" "cond->" "cond->>" "try" "catch" "finally" "ns"
    "with-open" "with-redefs" "testing" "comment" "future" "locking" "reify" "proxy"
    "extend-type" "extend-protocol" "go" "go-loop" "thread" "while" "with-out-str"})

(defn- body-form? [^String sym]
  (let [bare (if-let [i (str/last-index-of sym "/")] (subs sym (inc i)) sym)]
    (or (contains? body-forms bare) (str/starts-with? bare "def") (str/starts-with? bare "with-"))))


(defn want-indent
  "The column for the line starting at ls in s, from the forms before it:
  two in for a body form such as defn or let, under the first argument when
  it shares the head's line, else one in; one in under [ or {; 0 outside."
  [^String s ls]
  (if-let [{:keys [open ch kids]} (peek (:stack (scan s ls)))]
    (let [ocol (col s open)
          [head second] kids]
      (cond (not= ch \() (inc ocol)
            (or (nil? head) (not= :atom (:kind head))) (inc ocol)
            :else (let [sym (subs s (:start head) (:end head))]
                    (cond (body-form? sym) (+ ocol 2)
                          (str/starts-with? sym ":") (inc ocol)
                          (and second (= (line-start-of s (:start second)) (line-start-of s (:start head))))
                          (col s (:start second))
                          :else (inc ocol)))))
    0))

(defn indent
  "Spaces to start a new line after s, by want-indent."
  [s]
  (want-indent (str s "\n") (inc (count s))))


;; ------------------------------------------------------------ = in normal mode

(defn form-lines
  "[from to], the lines of the top-level form that line l is in or starts,
  or [l l] outside any form. An unclosed form runs to the last line."
  [s l]
  (let [lines (vec (str/split s #"\n" -1))
        offs (line-offsets lines)
        open-after? (fn [i] (and (<= 0 i)
                                 (let [e (scan s (+ (offs i) (count (nth lines i))))]
                                   (or (seq (:stack e)) (:in-string? e)))))
        from (loop [i l] (if (open-after? (dec i)) (recur (dec i)) i))
        to (loop [i l] (if (and (< i (dec (count lines))) (open-after? i)) (recur (inc i)) i))]
    [from to]))

(defn- join-closer-lines
  "[lines to]: each line from..to that only closes forms joined to the code
  line above it, when that is at or after from, as parinfer keeps closers."
  [lines from to]
  (loop [lines lines i 0 last-code nil dropped 0]
    (if (= i (count lines))
      [lines (- to dropped)]
      (let [text (str/join "\n" lines)
            line (nth lines i)
            {:keys [start comment code?]} (line-info text lines (line-offsets lines) i)
            closers (when (and (not (:in-string? start)) (re-matches #"\s*[\)\]\}]+\s*" line)) (str/trim line))]
        (if (and closers last-code (<= from (:i last-code)) (<= (+ i dropped) to))
          (recur (-> lines
                     (update (:i last-code) append-closers (:comment last-code) [closers])
                     (as-> v (into (subvec v 0 i) (subvec v (inc i)))))
                 i
                 (cond-> last-code (:comment last-code) (update :comment + (count closers)))
                 (inc dropped))
          (recur lines (inc i) (if code? {:i i :comment comment} last-code) dropped))))))

(defn reindent
  "s with lines from..to formatted: each line that only closes forms joins
  the code line above it, each line starts at want-indent and loses trailing
  spaces. Lines inside a multi-line string keep their text. Returns the new
  text; line from keeps its index."
  [s from to]
  (let [lines (vec (str/split s #"\n" -1))
        [lines to] (join-closer-lines lines from (min to (dec (count lines))))]
    (loop [l from lines lines]
      (if (> l to)
        (str/join "\n" lines)
        (let [offs (line-offsets lines)
              text (str/join "\n" lines)
              start-in-string? (:in-string? (scan text (offs l)))
              line (nth lines l)
              end-in-string? (:in-string? (scan text (+ (offs l) (count line))))
              line (cond-> line (not end-in-string?) str/trimr)
              line (cond start-in-string? line
                         (str/blank? line) ""
                         :else (str (apply str (repeat (want-indent text (offs l)) \space)) (str/triml line)))]
          (recur (inc l) (assoc lines l line)))))))

;; ------------------------------------------------------------ balanced typing

(def ^:private opener-of {\) \( \] \[ \} \{})

(defn type-char
  "Typing c at cur in buf, keeping forms balanced: ( [ { and \" insert their
  pair when a space, a closer or the end follows; a closer or \" steps over
  the same character just after the cursor. Returns {:buf :cur}, or nil to
  insert c as it is: in a comment, after a backslash, or anything else."
  [^String buf cur c]
  (let [{:keys [in-string? in-comment? escape?]} (scan buf cur)
        nxt (when (< cur (count buf)) (.charAt buf cur))
        free? (or (nil? nxt) (Character/isWhitespace (char nxt)) (opener-of nxt))
        ins (fn [t] {:buf (str (subs buf 0 cur) t (subs buf cur)) :cur (inc cur)})]
    (cond
      (or in-comment? escape?) nil
      in-string? (when (and (= c \") (= nxt \")) {:buf buf :cur (inc cur)})
      (and (closer c) free?) (ins (str c (closer c)))
      (and (= c \") free?) (ins "\"\"")
      (and (opener-of c) (= nxt c)) {:buf buf :cur (inc cur)}
      :else nil)))

(defn delete-back
  "Backspace between an empty pair, () [] {} or \"\", deletes both. Returns
  {:buf :cur}, or nil for a plain Backspace."
  [^String buf cur]
  (when (and (pos? cur) (< cur (count buf)))
    (let [a (.charAt buf (dec cur)) b (.charAt buf cur)
          {:keys [in-string? in-comment? escape?]} (scan buf (dec cur))]
      (when (and (not (or in-string? in-comment? escape?))
                 (or (= b (closer a)) (= a b \")))
        {:buf (str (subs buf 0 (dec cur)) (subs buf (inc cur))) :cur (dec cur)}))))
