(ns skal.screen
  "Drawing the line being edited, as a pure function: from the prompt's last
  line, the buffer, the cursor, colour spans, an autosuggestion and lines
  below (a completion menu or a search) to the one string that redraws them
  in place, and where it leaves the cursor. Rows count from the prompt's
  last line, the first row the editor owns."
  (:require [clojure.string :as str]
            [skal.width :as width]))

(def esc "\u001b")

(def ^:private cols width/display-width)

(defn- shown
  "How a buffer character is drawn: a tab as a space, other controls as ^X."
  [c]
  (cond (= c \tab) " "
        (< (int c) 32) (str "^" (char (+ 64 (int c))))
        :else (str c)))

(defn style-of
  "A vector, one SGR string or nil per character of buf, from spans [start
  end sgr]: the span starting first wins where two overlap."
  [buf spans]
  (let [n (count buf)]
    (loop [v (transient (vec (repeat n nil))) i 0 [[s e sgr] & more] (sort-by first spans)]
      (cond
        (nil? s) (persistent! v)
        (< s i) (recur v i more)
        :else (let [e (min e n)]
                (recur (reduce #(assoc! %1 %2 sgr) v (range s e)) (max i e) more))))))

(defn- shown-text
  "s as drawn: tabs as spaces, other controls as ^X."
  [s]
  (str/replace s #"[\x00-\x1f]" #(shown (first %))))

(defn- paint
  "Characters a to b of buf with their styles, a run of one style at a time
  (bb interprets each step, and a key redraws the line)."
  [^String buf styles a b]
  (let [sb (StringBuilder.)]
    (loop [i a]
      (if (>= i b)
        (str sb)
        (let [st (nth styles i)
              j (loop [j (inc i)] (if (and (< j b) (= st (nth styles j))) (recur (inc j)) j))]
          (when st (.append sb ^String st))
          (.append sb ^String (shown-text (subs buf i j)))
          (when st (.append sb (str esc "[0m")))
          (recur j))))))

(defn- text-cols
  "Columns characters a to b of buf take as drawn: one pass, not a regex per
  character (4 ms a key on bb for an 80-character line)."
  [buf a b]
  (width/display-width (shown-text (subs buf a b))))

(defn- one-row
  "What of a suggestion draws after the buffer: its first line with controls
  as ^X, and … when more lines follow. Drawn raw, a newline in it moved the
  cursor a row that the redraw did not count, so each key left a line."
  [s]
  (let [[l more] (str/split s #"\n" 2)]
    (not-empty (str (shown-text (str/trimr l)) (when (not (str/blank? more)) "…")))))

(defn- rows-of
  "Rows w columns take on a terminal width columns wide."
  [w width]
  (max 1 (quot (+ w (dec width)) width)))

(def ^:private el (str esc "[K"))

(defn- eol
  "What ends a line w columns wide on a terminal width columns wide before
  the next: ESC[K, which clears what the old frame left after it; nothing
  when the line fills its last row, where ESC[K would erase the last
  character (the cursor waits on it to wrap)."
  [w width]
  (if (and (pos? w) (zero? (mod w width))) "" el))

(defn over
  "Lines s (ending in newlines, as a prompt's head) drawn over what is
  there: each line cleared after its text."
  [s width]
  (let [width (max 1 width)]
    (str/replace s #"([^\n]*)\n" #(str (%1 1) (eol (cols (%1 1)) width) "\n"))))

(defn render
  "The redraw. opts: :prompt (the prompt's last line), :cont (the prompt of
  each further line), :buf, :cur, :spans, :suggestion (dim text after the
  buffer, or nil), :below (lines under the input), :width, :prev-row (the
  row the cursor was left on by the last draw, 0 for a fresh prompt).
  Returns {:out string :row the cursor's row :rows rows drawn}."
  [{:keys [prompt cont buf cur spans suggestion below width prev-row] :or {cont "" spans [] prev-row 0}}]
  (let [width (max 1 width)
        buf (str buf)
        suggestion (some-> suggestion one-row)
        styles (style-of buf spans)
        starts (loop [i 0 acc [0]] (let [j (str/index-of buf "\n" i)] (if j (recur (inc j) (conj acc (inc j))) acc)))
        ends (conj (mapv dec (rest starts)) (count buf))
        nlines (count starts)
        sb (StringBuilder.)
        ;; Back to the first row and over the old frame in place: each line
        ;; ends with ESC[K and one ESC[J follows the last, so no terminal
        ;; frame ever shows the input erased (an ESC[J first did).
        _ (.append sb (str "\r" (when (pos? prev-row) (str esc "[" prev-row "A"))))
        ;; Each logical line: its prefix and text; widths decide the rows.
        layout (loop [k 0 row 0 acc []]
                 (if (= k nlines)
                   acc
                   (let [a (starts k) b (ends k)
                         pre (if (zero? k) prompt cont)
                         last? (= k (dec nlines))
                         sug (when (and last? suggestion) suggestion)
                         w (+ (cols pre) (text-cols buf a b) (if sug (cols sug) 0))
                         full? (and (pos? w) (zero? (mod w width)))
                         rows (if (and last? full?) (inc (quot w width)) (rows-of w width))]
                     (.append sb ^String pre)
                     (.append sb ^String (paint buf styles a b))
                     (when sug (.append sb (str esc "[2m" sug esc "[0m")))
                     (cond last? (do (when full? (.append sb " \r")) (.append sb el))
                           :else (.append sb (str (eol w width) "\n")))
                     (recur (inc k) (+ row rows) (conj acc {:a a :b b :row row :pre pre})))))
        input-rows (let [{:keys [row]} (peek layout)
                         k (dec nlines)
                         w (+ (cols (:pre (peek layout))) (text-cols buf (starts k) (ends k)) (if suggestion (cols suggestion) 0))]
                     (+ row (if (and (pos? w) (zero? (mod w width))) (inc (quot w width)) (rows-of w width))))
        below (vec (remove nil? below))
        _ (doseq [l below] (.append sb (str "\n" (width/cut (str l) (dec width)) esc "[0m" el)))
        _ (.append sb (str esc "[J"))
        end-row (+ (dec input-rows) (count below))
        ;; The cursor: its logical line, and the columns before it there.
        k (or (last (keep-indexed (fn [i s] (when (<= s cur) i)) starts)) 0)
        {:keys [row pre a]} (layout k)
        cw (+ (cols pre) (text-cols buf a (min cur (count buf))))
        crow (+ row (quot cw width))
        ccol (mod cw width)]
    (when (> end-row crow) (.append sb (str esc "[" (- end-row crow) "A")))
    (.append sb "\r")
    (when (pos? ccol) (.append sb (str esc "[" ccol "C")))
    {:out (str sb) :row crow :rows (inc end-row)}))

(defn- fit
  "s cut to w columns, with … in the last when it is longer."
  [s w]
  (cond (<= (cols s) w) s
        (< w 1) ""
        :else (str (width/cut s (dec w)) "…")))

(def desc-cap "Columns a description takes at most in the pager." 40)

(defn pager-layout
  "How fish's pager lays out items ({:name :desc}) on a terminal width
  columns wide: :ncol columns of :cw columns each (the name padded to :nw,
  then the description), 2 apart, filled down each column first, :nrow rows."
  [items width]
  (let [n (count items)
        nw (reduce max 1 (map (comp cols :name) items))
        dw (reduce max 0 (map #(if-let [d (:desc %)] (min desc-cap (cols d)) 0) items))
        cw (+ nw (if (pos? dw) (+ 4 dw) 0))
        avail (max 1 (dec width))
        ncol (max 1 (min n (quot (+ avail 2) (+ cw 2))))]
    {:ncol ncol :nrow (quot (+ n (dec ncol)) ncol) :nw nw :dw dw :cw (min cw avail)}))

(defn pager-lines
  "The completion pager, as fish draws it: items ({:name :desc}) in columns,
  each name followed by its description in parentheses, dim; the one at
  index sel (or none, nil) in reverse video. At most page rows show; when
  there are more, the page holding sel does and a last line says which rows."
  [items sel width page]
  (when (seq items)
    (let [{:keys [ncol nrow nw dw cw]} (pager-layout items width)
          page (max 1 page)
          n (count items)
          top (if sel (* page (quot (mod sel nrow) page)) 0)
          rows (range top (min nrow (+ top page)))
          cell (fn [i]
                 (let [{:keys [name desc]} (nth items i)
                       name (fit name cw)
                       pad (fn [s w] (str s (apply str (repeat (max 0 (- w (cols s))) \space))))
                       room (- cw nw 4)
                       d (when (and desc (pos? dw) (pos? room)) (fit desc (min room dw)))
                       sel? (= i sel)]
                   (str (when sel? (str esc "[7m"))
                        (pad name nw)
                        (when d (str (when-not sel? (str esc "[2m")) "  (" d ")" (when-not sel? (str esc "[0m"))))
                        (when sel? (str esc "[0m")))))
          line (fn [r]
                 (let [is (for [c (range ncol) :let [i (+ r (* c nrow))] :when (< i n)] i)]
                   (str/trimr
                    (apply str (map-indexed (fn [k i]
                                              (let [s (cell i)]
                                                (if (< k (dec (count is)))
                                                  (str s (apply str (repeat (max 0 (- (+ cw 2) (cols s))) \space)))
                                                  s)))
                                            is)))))]
      (cond-> (mapv line rows)
        (> nrow page)
        (conj (str esc "[2m" "rows " (inc top) " to " (last (map inc rows)) " of " nrow esc "[0m"))))))

(defn- hit-line
  "One Ctrl+R hit in cols columns: its line on one row (a newline as ↵),
  the matched letters bold, scrolled so the last of them shows, … where it
  is cut; in reverse video when chosen."
  [{:keys [line pos]} chosen? cols-room]
  (let [n (count line)
        hits (set pos)
        last-hit (if (seq pos) (peek pos) 0)
        room (max 4 cols-room)
        clusters (loop [i 0 acc (transient [])]
                   (if (>= i n)
                     (persistent! acc)
                     (let [j (width/next-boundary line i)
                           raw (subs line i j)
                           s (if (and (= 1 (- j i)) (= \newline (.charAt raw 0)))
                               "↵"
                               (shown-text raw))
                           w (cols s)
                           hit? (boolean (some hits (range i j)))]
                       (recur j (conj! acc {:i i :j j :s s :w w :hit? hit?})))))
        nc (count clusters)
        total-w (reduce + 0 (map :w clusters))
        last-ci (or (last (keep-indexed (fn [idx {:keys [i j]}] (when (and (<= i last-hit) (< last-hit j)) idx)) clusters))
                    (dec nc))
        w-thru-hit (if (pos? nc) (reduce + 0 (map :w (subvec clusters 0 (inc (max 0 last-ci))))) 0)
        from-ci (if (and (> total-w room) (>= w-thru-hit (- room 1)))
                  (let [target-w (max 1 (- room 3))]
                    (loop [idx (max 0 last-ci) acc-w 0]
                      (let [nw (+ acc-w (:w (nth clusters idx)))]
                        (cond
                          (> nw target-w) (min (inc idx) (max 0 last-ci))
                          (zero? idx) 0
                          :else (recur (dec idx) nw)))))
                  0)
        lead? (pos? from-ci)
        avail (- room (if lead? 1 0))
        tail-w (if (< from-ci nc) (reduce + 0 (map :w (subvec clusters from-ci))) 0)
        cut? (> tail-w avail)
        budget (if cut? (max 0 (dec avail)) avail)
        end-ci (loop [idx from-ci used 0]
                 (if (>= idx nc)
                   idx
                   (let [cw (:w (nth clusters idx))]
                     (if (> (+ used cw) budget)
                       idx
                       (recur (inc idx) (+ used cw))))))
        on (if chosen? (str esc "[7;1m") (str esc "[1;36m"))
        off (if chosen? (str esc "[22m") (str esc "[22;39m"))
        sb (StringBuilder.)]
    (.append sb (if chosen? (str esc "[7m> ") "  "))
    (when lead? (.append sb "…"))
    (doseq [idx (range from-ci end-ci)]
      (let [{:keys [s hit?]} (nth clusters idx)]
        (.append sb (if hit? (str on s off) s))))
    (when cut? (.append sb "…"))
    (when chosen? (.append sb (str esc "[0m")))
    (str sb)))

(defn search-lines
  "Ctrl+R's lines under the buffer, as fzf draws them: the query and how
  many lines match of how many, then the hits best first, the chosen one
  marked, at most page rows in all, from :top and always the chosen one."
  [{:keys [query hits cands sel top]} width page]
  (let [rows (max 1 (dec page))
        sel (or sel 0)
        top (min (or top 0) sel)
        top (if (>= sel (+ top rows)) (- sel (dec rows)) top)]
    (into [(str "history> " query "_" esc "[2m  " (count hits) "/" (count cands) esc "[0m")]
          (map-indexed (fn [k h] (hit-line h (= (+ top k) sel) (- width 3))))
          (take rows (drop top hits)))))
