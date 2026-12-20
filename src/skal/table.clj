(ns skal.table
  "Draws values for the terminal. A seq of maps is a table, a map a
  key/value table, a seq of other things a numbered list, anything else is
  pprinted. Only max-rows items are realized, so endless seqs are safe."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [skal.width :refer [display-width cut]]
            [skal.lscolors :as lscolors]
            [skal.state :as st])
  (:import [java.time Instant ZoneId LocalDateTime]
           [java.time.format DateTimeFormatter]))

(def ^:private size-keys #{:size :mem :rss :used :avail :free :total :mem-total :mem-available :swap-used :bytes})

(defn human-size [n]
  (let [n (double n)]
    (loop [n n [u & us] ["B" "KiB" "MiB" "GiB" "TiB" "PiB"]]
      (if (and (>= (Math/abs n) 1024) (seq us))
        (recur (/ n 1024) us)
        (if (= u "B") (str (long n) " B") (format "%.1f %s" n u))))))

(def ^:private dt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm"))

(defn cell
  "Text of one table cell."
  [k v]
  (cond (nil? v) ""
        (and (number? v) (size-keys k)) (human-size v)
        (instance? Instant v) (.format dt (LocalDateTime/ofInstant v (ZoneId/systemDefault)))
        (keyword? v) (name v)
        (string? v) (str/replace v #"[\n\t]" " ")
        (double? v) (let [s (format "%.2f" v)] (str/replace s #"\.?0+$" ""))
        :else (str/replace (pr-str v) #"\n" " ")))

(defn- right? [k v] (number? v))

(defn- pad [s w right]
  (let [n (display-width s)]
    (cond (> n w) (let [c (if (> w 1) (str (cut s (dec w)) "…") (cut s w))]
                    (str c (apply str (repeat (- w (display-width c)) \space))))
          right (str (apply str (repeat (- w n) \space)) s)
          :else (str s (apply str (repeat (- w n) \space))))))

(defn- fit-widths
  "Shrinks the widest columns until the row fits in width (water-filling in
  O(cols^2) rather than O(max-cell-width))."
  [widths width]
  (if (empty? widths)
    []
    (let [gaps (* 2 (dec (count widths)))]
      (loop [ws (vec widths)]
        (let [total (+ gaps (reduce + 0 ws))
              mx (reduce max 0 ws)]
          (if (or (<= total width) (<= mx 4))
            ws
            (let [idxs (filterv #(= mx (ws %)) (range (count ws)))
                  k (count idxs)
                  second-mx (reduce (fn [acc w] (if (< w mx) (max acc w) acc)) 4 ws)
                  step (- mx second-mx)
                  excess (- total width)]
              (if (<= (* k step) excess)
                (recur (reduce #(assoc %1 %2 second-mx) ws idxs))
                (let [q (quot excess k)
                      r (rem excess k)
                      split-at-i (- k r)]
                  (reduce-kv (fn [v pos idx]
                               (assoc v idx (- mx (if (>= pos split-at-i) (inc q) q))))
                             ws idxs))))))))))

(defn- style [color code s] (if color (str "\u001b[" code "m" s "\u001b[0m") s))

(def ^:private file-types #{:file :dir :link :fifo :socket :block :char})

(defn- name-code
  "The SGR code GNU ls draws row's :name in, when row is a file as ls
  and the ls -l parser give it (a :type and a mode string), else nil."
  [tbl r]
  (let [{:keys [name type mode]} r]
    (when (and (string? name) (file-types type) (string? mode))
      (lscolors/code tbl {:name name :type type
                          :exec? (and (= type :file) (boolean (re-find #"x" mode)))}))))

(defn- ls-table
  "The LS_COLORS table of skal's environment, the one its programs get:
  setenv! LS_COLORS recolours ls as it does GNU ls."
  []
  (lscolors/table (get @st/env "LS_COLORS")))

(defn- name-styles
  "For each row, the code its :name cell is drawn in (or nil): none
  without color or a :name column."
  [rows cols color]
  (when (and color (some #{:name} cols))
    (let [tbl (ls-table)]
      (mapv #(name-code tbl %) rows))))

(defn- style-padded
  "A padded left-aligned cell with only its text in code, so the padding
  stays plain and the line's width does not change."
  [code s]
  (if code
    (let [t (str/trimr s)] (str "\u001b[" code "m" t "\u001b[0m" (subs s (count t))))
    s))

(def column-order
  "Columns that built-ins share come first, in this order; others follow
  in the order they first appear."
  [:# :key :job :pid :ppid :name :kind :path :filesystem :type :state :user :group :size :mem :used :avail :use% :cpu-s :threads :modified :mode :mount :target :command :value])

(defn columns [rows]
  (let [seen (into [] (comp (mapcat keys) (distinct)) rows)
        rank (zipmap column-order (range))]
    (sort-by #(get rank % (+ 1000 (.indexOf ^java.util.List seen %))) seen)))

(defn row-format
  "The header lines and a fn [i row] -> line for a table whose columns and
  widths come from rows, a sample; later rows are cut to those widths and
  keys they add are not shown. For a table that streams in."
  [rows {:keys [width color index]}]
  (let [cols (vec (columns rows))
        cells (fn [r] (mapv #(cell % (get r %)) cols))
        rights (mapv (fn [k] (boolean (some #(right? k (get % k)) rows))) cols)
        rights (if index (into [true] rights) rights)
        heads (mapv #(if (keyword? %) (name %) (str %)) (if index (into [:#] cols) cols))
        widths (mapv (fn [i] (reduce max (display-width (heads i))
                                     (map #(display-width ((if index (into ["999"] (cells %)) (cells %)) i)) rows)))
                     (range (count heads)))
        widths (fit-widths widths (or width 120))
        name-i (.indexOf ^java.util.List (if index (into [:#] cols) cols) :name)
        tbl (when (and color (<= 0 name-i)) (ls-table))
        line (fn [cs code] (str/trimr (str/join "  " (map-indexed (fn [i c] (cond->> (pad c (widths i) (rights i)) (= i name-i) (style-padded code))) cs))))]
    {:header [(style color "1;32" (line heads nil))
              (style color "2" (str/join "  " (map #(apply str (repeat % \─)) widths)))]
     :row (fn [i r] (line (if index (into [(str i)] (cells r)) (cells r)) (when tbl (name-code tbl r))))}))

(defn item-line
  "One item of a streamed seq that is not a map: strings as they are, others
  numbered."
  [i x color]
  (if (string? x) x (str (style color "2" (pad (str i) 3 true)) "  " (cell nil x))))

(defn table-rows
  "Lines of a table of maps (already realized, at most max-rows)."
  [rows {:keys [width color index kv]}]
  (let [cols (vec (columns rows))
        cells (mapv (fn [r] (mapv #(if (and kv (= % :value)) (cell (:key r) (get r %)) (cell % (get r %))) cols)) rows)
        rights (mapv (fn [k] (boolean (and (not kv) (some #(right? k (get % k)) rows)))) cols)
        cols* (if index (into [:#] cols) cols)
        cells (if index (vec (map-indexed (fn [i c] (into [(str i)] c)) cells)) cells)
        rights (if index (into [true] rights) rights)
        heads (mapv #(if (keyword? %) (name %) (str %)) cols*)
        widths (mapv (fn [i] (reduce max (display-width (heads i)) (map #(display-width (% i)) cells))) (range (count cols*)))
        widths (fit-widths widths (or width 120))
        name-i (.indexOf ^java.util.List cols* :name)
        codes (or (name-styles rows cols color) (repeat nil))
        line (fn [cs code] (str/join "  " (map-indexed (fn [i c] (cond->> (pad c (widths i) (rights i)) (= i name-i) (style-padded code))) cs)))]
    (concat [(style color "1;32" (str/trimr (line heads nil)))
             (style color "2" (str/join "  " (map #(apply str (repeat % \─)) widths)))]
            (map (comp str/trimr line) cells codes))))

(defn render
  "The text to show for value v. opts: :width (columns), :max-rows,
  :color (ANSI styles)."
  [v {:keys [width max-rows color] :or {width 120 max-rows 1000} :as opts}]
  (cond
    (nil? v) nil
    (and (map? v) (empty? v)) "{}"
    (map? v)
    (if (and (seq v) (every? map? (vals v)) (<= (count v) max-rows))
      (str/join "\n" (table-rows (map (fn [[k m]] (assoc m :key k)) v) opts))
      (str/join "\n" (table-rows (map (fn [[k x]] {:key k :value x}) v) (assoc opts :kv true))))
    (or (seq? v) (sequential? v) (set? v))
    (let [items (doall (take (inc max-rows) v))
          more? (> (count items) max-rows)
          items (take max-rows items)
          tail (when more? (style color "2" (str "… more (showing " max-rows ")")))]
      (cond (empty? items) (style color "2" "(empty)")
            (every? map? items) (str/join "\n" (cond-> (vec (table-rows items (assoc opts :index true))) tail (conj tail)))
            (every? string? items) (str/join "\n" (cond-> (vec items) tail (conj tail)))
            :else (str/join "\n" (cond-> (vec (map-indexed (fn [i x] (str (style color "2" (pad (str i) (count (str (count items))) true)) "  " (cell nil x))) items)) tail (conj tail)))))
    (string? v) v
    :else (str/trimr (with-out-str (pp/pprint v)))))
