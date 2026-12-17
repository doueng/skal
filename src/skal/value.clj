(ns skal.value
  "Where values meet bytes. Bytes from a program become a lazy seq of lines;
  values going to a program become text: a string as is, a seq of strings as
  lines, maps as one JSON object per line. from and to convert formats."
  (:require [cheshire.core :as json]
            [clojure.data.csv :as csv]
            [clojure.edn :as edn]
            [clojure.string :as str])
  (:import [java.io BufferedReader InputStreamReader OutputStream BufferedOutputStream]
           [java.nio.charset StandardCharsets]))

(defn- line-bytes ^bytes [x]
  (.getBytes (str (cond (string? x) x
                        (map? x) (json/generate-string x)
                        (keyword? x) (name x)
                        :else (pr-str x))
                  "\n")
             StandardCharsets/UTF_8))

(defn write-value!
  "Writes v to out as text by the rules above, then closes out. A reader that
  goes away early (EPIPE) ends the write quietly."
  [v ^OutputStream out]
  (let [o (BufferedOutputStream. out 65536)]
    (try
      (cond (nil? v) nil
            (bytes? v) (.write o ^bytes v)
            (string? v) (.write o (.getBytes (if (or (= "" v) (str/ends-with? v "\n")) ^String v (str v "\n")) StandardCharsets/UTF_8))
            (map? v) (.write o (line-bytes v))
            (instance? java.io.InputStream v) (with-open [^java.io.InputStream i v] (.transferTo i o))
            (or (sequential? v) (seq? v) (set? v)) (doseq [x v] (.write o (line-bytes x)))
            :else (.write o (line-bytes v)))
      (.flush o)
      (catch java.io.IOException _ nil)
      (finally (try (.close o) (catch Exception _ nil))))))

(defn value->string [v]
  (let [b (java.io.ByteArrayOutputStream.)] (write-value! v b) (.toString b "UTF-8")))

(defn reader-lines
  "Lazy seq of the lines of reader r. on-end runs once when the lines run
  out or reading fails; it may throw to report a failed program."
  [^BufferedReader r on-end]
  ;; core's line-seq is compiled into bb; a lazy-seq written here is
  ;; interpreted per line (9x slower) and concat for an end hook doubles the
  ;; time. So on-end is nil for program output: skal.exec checks exit codes
  ;; when the line is done instead.
  (if on-end
    (concat (line-seq r) (lazy-seq (try (.close r) (catch Exception _ nil)) (on-end) nil))
    (line-seq r)))

(defn stream-reader ^BufferedReader [^java.io.InputStream in]
  (BufferedReader. (InputStreamReader. in StandardCharsets/UTF_8) 65536))

;; ------------------------------------------------------------ formats

(defn- text-of [x]
  (cond (string? x) x
        (nil? x) ""
        (or (seq? x) (sequential? x)) (str/join "\n" x)
        (instance? java.io.InputStream x) (slurp x)
        :else (str x)))

(defn- csv-maps [rows]
  (let [[hdr & rows] rows
        ks (map (comp keyword #(str/replace (str/lower-case (str/trim %)) #"\s+" "-")) hdr)]
    (map #(zipmap ks %) rows)))

(defn- strip-toml-comment
  "Removes a # comment outside single or double quotes."
  [^String line]
  (let [n (count line)]
    (loop [i 0 q nil]
      (if (>= i n)
        line
        (let [c (.charAt line i)]
          (cond
            q (cond (and (= q \") (= c \\)) (recur (+ i 2) q)
                    (= c q) (recur (inc i) nil)
                    :else (recur (inc i) q))
            (or (= c \") (= c \')) (recur (inc i) c)
            (= c \#) (subs line 0 i)
            :else (recur (inc i) nil)))))))

(defn- split-toml-array
  "Splits the inside of a TOML [...] array on top-level commas, respecting
  quotes and nested brackets. Throws ex-info on unclosed quote or bracket."
  [^String body]
  (let [n (count body)]
    (loop [i 0 start 0 depth 0 q nil acc []]
      (if (>= i n)
        (cond
          q (throw (ex-info "unclosed string in TOML array" {:body body}))
          (not (zero? depth)) (throw (ex-info "unclosed bracket in TOML array" {:body body}))
          :else (let [tail (str/trim (subs body start))]
                  (if (str/blank? tail) acc (conj acc tail))))
        (let [c (.charAt body i)]
          (cond
            q (cond (and (= q \") (= c \\)) (recur (+ i 2) start depth q acc)
                    (= c q) (recur (inc i) start depth nil acc)
                    :else (recur (inc i) start depth q acc))
            (or (= c \") (= c \')) (recur (inc i) start depth c acc)
            (= c \[) (recur (inc i) start (inc depth) nil acc)
            (= c \]) (if (pos? depth)
                       (recur (inc i) start (dec depth) nil acc)
                       (throw (ex-info "unexpected ] in TOML array" {:body body})))
            (and (= c \,) (zero? depth))
            (let [item (str/trim (subs body start i))]
              (if (str/blank? item)
                (throw (ex-info "empty element in TOML array" {:body body}))
                (recur (inc i) (inc i) depth nil (conj acc item))))
            :else (recur (inc i) start depth nil acc)))))))

(defn- toml-value [s]
  (let [s (str/trim s)]
    (cond
      (str/starts-with? s "\"")
      (if (and (>= (count s) 2) (str/ends-with? s "\""))
        (try
          (let [v (edn/read-string s)]
            (if (string? v) v (throw (ex-info (str "invalid TOML string: " s) {:value s}))))
          (catch Exception e
            (throw (ex-info (str "invalid TOML string: " s) {:value s} e))))
        (throw (ex-info (str "unclosed TOML string: " s) {:value s})))
      (str/starts-with? s "'")
      (if (and (>= (count s) 2) (str/ends-with? s "'"))
        (subs s 1 (dec (count s)))
        (throw (ex-info (str "unclosed TOML literal string: " s) {:value s})))
      (re-matches #"[+-]?\d+" s) (or (parse-long s) s)
      (re-matches #"[+-]?\d+\.\d+([eE][+-]?\d+)?" s) (parse-double s)
      (#{"true" "false"} s) (= "true" s)
      (str/starts-with? s "[")
      (if (and (>= (count s) 2) (str/ends-with? s "]"))
        (mapv toml-value (split-toml-array (subs s 1 (dec (count s)))))
        (throw (ex-info (str "unclosed TOML array: " s) {:value s})))
      :else s)))

(defn parse-toml
  "A small TOML reader: tables, dotted table headers, key = value with
  strings, numbers, booleans and flat arrays. Enough for config files."
  [text]
  (loop [[l & ls] (str/split-lines (or text "")) path [] m {}]
    (if (nil? l)
      m
      (let [l (str/trim (strip-toml-comment l))]
        (cond (str/blank? l) (recur ls path m)
              (and (str/starts-with? l "[[") (str/ends-with? l "]]"))
              (let [inner (str/trim (subs l 2 (- (count l) 2)))]
                (when (str/blank? inner)
                  (throw (ex-info "empty TOML array-of-tables header" {:line l})))
                (let [p (mapv (comp keyword str/trim) (str/split inner #"\."))
                      cur (get-in m p)]
                  (when (and (some? cur) (not (vector? cur)))
                    (throw (ex-info "TOML path conflict" {:path p})))
                  (recur ls (conj p (count cur)) (update-in m p (fnil conj []) {}))))
              (and (str/starts-with? l "[") (str/ends-with? l "]"))
              (let [inner (str/trim (subs l 1 (dec (count l))))]
                (when (str/blank? inner)
                  (throw (ex-info "empty TOML table header" {:line l})))
                (recur ls (mapv (comp keyword str/trim) (str/split inner #"\.")) m))
              (str/includes? l "=")
              (let [[k v] (str/split l #"=" 2)
                    ks (mapv (comp keyword str/trim #(str/replace % "\"" "")) (str/split (str/trim k) #"\."))
                    _ (when (some #(= "" (name %)) ks)
                        (throw (ex-info (str "empty TOML key in: " l) {:line l})))
                    full-path (into path ks)
                    val (toml-value v)
                    m' (try
                         (assoc-in m full-path val)
                         (catch ClassCastException e
                           (throw (ex-info (str "TOML key conflict at " full-path) {:path full-path} e))))]
                (recur ls path m'))
              :else (throw (ex-info (str "invalid TOML line: " l) {:line l})))))))

(defn from
  "Parses text (a string, a seq of lines or a stream) in format fmt:
  :json, :jsonl, :edn, :csv, :tsv, :toml, :lines. Keys become keywords.
  As a command: some-cmd | from json"
  ([fmt] (fn [in] (from fmt in)))
  ([fmt in]
   (case (keyword (name fmt))
     :json (json/parse-string (text-of in) true)
     :jsonl (map #(json/parse-string % true) (remove str/blank? (if (string? in) (str/split-lines in) in)))
     :edn (edn/read-string (text-of in))
     :csv (csv-maps (csv/read-csv (text-of in)))
     :tsv (csv-maps (csv/read-csv (text-of in) :separator \tab))
     :toml (parse-toml (text-of in))
     :lines (if (string? in) (str/split-lines in) in)
     (throw (ex-info (str "from: unknown format " fmt) {:formats [:json :jsonl :edn :csv :tsv :toml :lines]})))))

(defn to
  "Prints value v in format fmt: :json, :jsonl, :edn, :csv, :tsv. Returns a string."
  ([fmt] (fn [v] (to fmt v)))
  ([fmt v]
   (case (keyword (name fmt))
     :json (json/generate-string v {:pretty true})
     :jsonl (str/join (map #(str (json/generate-string %) "\n") v))
     :edn (with-out-str (clojure.pprint/pprint v))
     (:csv :tsv) (let [ks (into [] (comp (mapcat keys) (distinct)) v)
                       w (java.io.StringWriter.)]
                   (csv/write-csv w (cons (map name ks) (map (fn [m] (map #(let [x (get m %)] (if (keyword? x) (name x) (str x))) ks)) v))
                                  :separator (if (= :tsv (keyword (name fmt))) \tab \,))
                   (str w))
     (throw (ex-info (str "to: unknown format " fmt) {})))))
