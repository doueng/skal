(ns skal.surface-property-test
  "Property-based tests for uncovered skal surfaces (vi, std, sgtg2, value/TOML,
  parsers, complete, screen/hit-line, prompt, table/row-format, errors/distance)
  plus scale probes guarding algorithmic complexity and memory caps."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.complete :as complete]
            [skal.edit :as edit]
            [skal.errors :as errors]
            [skal.parsers :as parsers]
            [skal.pbt :as pbt]
            [skal.prompt :as prompt]
            [skal.screen :as screen]
            [skal.sgtg2 :as sgtg2]
            [skal.state :as st]
            [skal.std :as std]
            [skal.table :as table]
            [skal.value :as value]
            [skal.vi :as vi]
            [skal.width :as width])
  (:import [java.time Instant]))

;; ---------------------------------------------------------------- 1. skal.vi

(def ^:private gen-vi-buf
  (gen/fmap #(apply str %)
            (gen/vector (gen/frequency [[6 (gen/elements (seq "abcxyz "))]
                                        [2 (gen/return \newline)]
                                        [1 (gen/elements (seq "().,_09"))]])
                        0 30)))

(def ^:private gen-vi-key
  (gen/elements ["h" "l" " " "0" "^" "$" "w" "W" "b" "B" "e" "E"
                 "f" "F" "t" "T" ";" "," "d" "c" "y" "=" "x" "X" "D" "C" "s" "S"
                 "r" "~" "p" "P" "i" "a" "I" "A" "o" "O"
                 "0" "1" "2" "3" "9" "a" "b" "c" "x"]))

(deftest vi-stateful-invariants-and-huge-counts
  (pbt/check!
   (prop/for-all [buf gen-vi-buf
                  ks (gen/vector gen-vi-key 1 40)]
     (let [st0 (vi/clamp (edit/state buf (min (count buf) 0)))
           states (reductions vi/step st0 ks)]
       (pbt/reached! (some #(some? (:vi-find %)) states) :used-find)
       (pbt/reached! (some #(str/includes? (:buf %) "\n") states) :multiline)
       (pbt/reached! (some #(not= buf (:buf %)) states) :edited)
       (every? edit/ok? states)))
   {:trials 200 :max-size 40 :ns 'skal.surface-property-test
    :reach #{:used-find :multiline :edited}})
  ;; Huge counts (20 digits) must cap cleanly without Long overflow or CPU hang
  (pbt/check!
   (prop/for-all [buf gen-vi-buf
                  op (gen/elements ["l" "h" "w" "b" "x" "dd" "fa"])]
     (let [digits (repeat 20 "9")
           st0 (vi/clamp (edit/state buf 0))
           st1 (reduce vi/step st0 digits)
           st2 (reduce vi/step st1 (map str op))]
       (and (<= (get-in st1 [:vi :count]) 10000)
            (edit/ok? st2))))
   {:trials 60 :ns 'skal.surface-property-test}))

(deftest vi-find-char-dt-and-empty-line-dollar-oracles
  ;; f/F/t/T actually find characters (char vs string bug) and dt handles adjacent target
  (pbt/check!
   (prop/for-all [pre (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc")) 1 6))
                  mid (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc")) 0 6))
                  post (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc")) 0 6))]
     (let [buf (str pre mid "z" post)
           z-idx (+ (count pre) (count mid))
           st-f (-> (edit/state buf 0) (vi/step "f") (vi/step "z"))
           st-t (-> (edit/state buf 0) (vi/step "t") (vi/step "z"))
           st-dt (-> (edit/state buf 0) (vi/step "d") (vi/step "t") (vi/step "z"))
           st-F (-> (edit/state buf (dec (count buf))) (vi/step "F") (vi/step "z"))]
       (pbt/reached! (empty? mid) :adjacent)
       (pbt/reached! (seq mid) :non-adjacent)
       (and (= z-idx (:cur st-f))
            (= (dec z-idx) (:cur st-t))
            (= (str "z" post) (:buf st-dt))
            (if (> (dec (count buf)) z-idx) (= z-idx (:cur st-F)) true))))
   {:trials 150 :ns 'skal.surface-property-test :reach #{:adjacent :non-adjacent}})
  ;; d$, c$, y$ on an empty line inside a multi-line buffer never delete/yank the newline
  (pbt/check!
   (prop/for-all [before (gen/elements ["" "foo\n" "a\nb\n"])
                  after (gen/elements ["\nbar" "\n" "\nx\ny"])
                  op (gen/elements ["d" "c" "y"])]
     (let [buf (str before after)
           cur (count before)
           st (-> (edit/state buf cur) (vi/step op) (vi/step "$"))]
       (pbt/reached! op)
       (and (= buf (:buf st))
            (empty? (:kill st))
            (edit/ok? st))))
   {:trials 80 :ns 'skal.surface-property-test :reach #{"d" "c" "y"}}))

;; ---------------------------------------------------------------- 2. skal.std

(deftest std-rename-select-window-transpose-and-where-invariants
  ;; (rename :a :a rows) == rows
  (pbt/check!
   (prop/for-all [rows (gen/vector (gen/map (gen/elements [:a :b :c]) (gen/one-of [gen/small-integer (gen/return nil)]) {:max-elements 3}) 0 15)
                  k (gen/elements [:a :b :c])]
     (= rows (vec (std/rename k k rows))))
   {:trials 120 :ns 'skal.surface-property-test})
  ;; Dotted select preserves keys/paths whose value is nil, omits absent keys
  (pbt/check!
   (prop/for-all [b-present? gen/boolean
                  b-val (gen/one-of [gen/small-integer (gen/return nil)])
                  s-val (gen/one-of [gen/small-integer (gen/return nil)])]
     (let [row (cond-> {:size s-val :a {}}
                 b-present? (assoc-in [:a :b] b-val))
           got (std/select :a.b :size :missing row)]
       (pbt/reached! (and b-present? (nil? b-val)) :dotted-nil)
       (pbt/reached! (not b-present?) :dotted-absent)
       (and (= s-val (:size got))
            (contains? got :size)
            (not (contains? got :missing))
            (if b-present?
              (and (contains? got :a.b) (= b-val (:a.b got)))
              (not (contains? got :a.b))))))
   {:trials 100 :ns 'skal.surface-property-test :reach #{:dotted-nil :dotted-absent}})
  ;; window rejects n <= 0 and partitions accurately for n > 0
  (pbt/check!
   (prop/for-all [n (gen/choose -5 0)
                  xs (gen/vector gen/small-integer 0 10)]
     (try (doall (std/window n xs)) false
          (catch clojure.lang.ExceptionInfo _ true)))
   {:trials 50 :ns 'skal.surface-property-test})
  (pbt/check!
   (prop/for-all [n (gen/choose 1 10)
                  xs (gen/vector gen/small-integer 0 25)]
     (let [ws (vec (std/window n xs))]
       (and (= xs (vec (apply concat ws)))
            (every? #(<= 1 (count %) n) ws))))
   {:trials 100 :ns 'skal.surface-property-test})
  ;; transpose is an involution on maps
  (pbt/check!
   (prop/for-all [m (gen/map (gen/elements [:a :b :c :d]) (gen/one-of [gen/small-integer gen/string-ascii (gen/return nil)]) {:max-elements 5})]
     (= m (std/transpose (std/transpose m))))
   {:trials 120 :ns 'skal.surface-property-test})
  ;; where handles mixed-type comparisons without ClassCastException and scalar/nil `in`
  (pbt/check!
   (prop/for-all [rows (gen/vector (gen/hash-map :v (gen/one-of [gen/small-integer (gen/elements ["a" "10" :k true nil])])) 0 20)
                  op (gen/elements [">" ">=" "<" "<=" "=" "!=" "in"])
                  rhs (gen/one-of [gen/small-integer (gen/elements ["a" :k nil [1 2 "a"] #{:k} ""])])]
     (pbt/reached! op)
     (vector? (vec (std/where :v op rhs rows))))
   {:trials 150 :ns 'skal.surface-property-test :reach #{">" ">=" "<" "<=" "=" "!=" "in"}}))

;; ---------------------------------------------------------------- 3. skal.sgtg2

(def ^:private gen-sgtg2-val
  (gen/one-of
   [(gen/return (Instant/now))
    (gen/return #"foo\d+")
    (gen/return 1/3)
    (gen/return inc)
    (gen/return Double/NaN)
    (gen/return Double/POSITIVE_INFINITY)
    (gen/vector (gen/hash-map :name (gen/elements ["a" "b"]) :size (gen/choose 0 100) :modified (gen/return (Instant/now))) 0 10)
    (gen/map (gen/elements [:a :b]) (gen/one-of [gen/small-integer gen/string-ascii (gen/return nil)]) {:max-elements 4})]))

(deftest sgtg2-snapshot-roundtrip-and-infinite-seq-bounds
  (pbt/check!
   (prop/for-all [v1 gen-sgtg2-val
                  v2 gen-sgtg2-val
                  v3 (gen/one-of [gen/small-integer (gen/elements ["ok" :k [1 2 3]])])]
     (let [edn-s (sgtg2/encode-value-snapshot {:v1 v1 :v2 v2 :v3 v3})
           parsed (edn/read-string edn-s)
           tmp (str (fs/create-temp-file {:prefix "skal-sgtg2-" :suffix ".edn"}))]
       (pbt/reached! (instance? Instant v1) :instant)
       (pbt/reached! (instance? java.util.regex.Pattern v1) :regex)
       (pbt/reached! (ratio? v1) :ratio)
       (pbt/reached! (fn? v1) :fn-val)
       (try
         (sgtg2/persist-values! {:v1 v1 :v2 v2 :v3 v3} tmp)
         (let [restored (sgtg2/restore-values! tmp)]
           (and (<= (count (.getBytes edn-s "UTF-8")) sgtg2/max-value-bytes)
                (map? parsed)
                (= parsed restored)
                (= v3 (:v3 restored))))
         (finally (fs/delete-if-exists tmp)))))
   {:trials 60 :ns 'skal.surface-property-test :reach #{:instant :regex :ratio :fn-val}})
  ;; Infinite lazy seqs terminate quickly in both encode-value-snapshot and table->desc
  (let [inf-rows (repeat {:name "x" :size 42})
        desc (sgtg2/table->desc inf-rows {:max-rows 10})
        snap (sgtg2/encode-value-snapshot {:v1 inf-rows :v2 (range) :v3 :ok})
        parsed (edn/read-string snap)]
    (is (= 10 (get-in desc [:table :vis-rows])))
    (is (<= (count (.getBytes snap "UTF-8")) sgtg2/max-value-bytes))
    (is (= :ok (:v3 parsed)))))

;; ---------------------------------------------------------------- 4. skal.value & skal.parsers

(def ^:private gen-csv-token
  (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abcXYZ019_- ")) 1 8)))

(deftest value-from-to-roundtrips
  (pbt/check!
   (prop/for-all [rows (gen/vector (gen/hash-map :name gen-csv-token :n gen/small-integer :ok gen/boolean) 1 12)]
     (and (= rows (value/from :json (value/to :json rows)))
          (= rows (value/from :edn (value/to :edn rows)))
          (= (mapv #(-> % (update :n str) (update :ok str)) rows)
             (vec (value/from :csv (value/to :csv rows))))
          (= (mapv #(-> % (update :n str) (update :ok str)) rows)
             (vec (value/from :tsv (value/to :tsv rows))))))
   {:trials 100 :ns 'skal.surface-property-test}))

(def ^:private gen-toml-str
  (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc019 ,-_:/")) 0 10)))

(deftest value-parse-toml-accept-and-reject
  ;; Accept direction: valid TOML with strings, quoted commas in arrays, ints, bools, tables
  (pbt/check!
   (prop/for-all [title gen-toml-str
                  items (gen/vector gen-toml-str 0 4)
                  port (gen/choose 1 65535)
                  flag gen/boolean]
     (let [arr (str "[" (str/join ", " (map pr-str items)) "]")
           src (str "title = " (pr-str title) " # comment\n"
                    "[server]\n"
                    "port = " port "\n"
                    "enabled = " flag "\n"
                    "items = " arr "\n")
           got (value/parse-toml src)]
       (pbt/reached! (some #(str/includes? % ",") items) :quoted-comma)
       (= {:title title :server {:port port :enabled flag :items items}} got)))
   {:trials 120 :ns 'skal.surface-property-test :reach #{:quoted-comma}})
  ;; Reject direction: malformed TOML throws ex-info (never StringIndexOutOfBounds / ClassCast)
  (pbt/check!
   (prop/for-all [bad (gen/elements ["a = [" "a = [1, 2" "a = [\"unclosed" "a = \"unclosed"
                                     "a = 'unclosed" "[]" "[[]]" "just-garbage"
                                     "a = 1\n[a]\nb = 2" "= 1"])]
     (try (value/parse-toml bad) false
          (catch clojure.lang.ExceptionInfo _ true)))
   {:trials 50 :ns 'skal.surface-property-test}))

(deftest parsers-are-total-on-empty-and-garbage
  (pbt/check!
   (prop/for-all [txt (gen/one-of
                       [(gen/elements ["" "   " "\n\n" "garbage" "a:b" "# comment\n" "A B\n1"])
                        (gen/fmap #(apply str %) (gen/vector (gen/frequency [[4 gen/char-ascii] [2 (gen/elements (seq " :\n=#\"'"))]]) 0 40))])]
     (every? (fn [f]
               (let [r (f txt)]
                 (or (map? r) (vector? r) (seq? r) (doall r) true)))
             [parsers/columns parsers/df parsers/passwd parsers/pairs parsers/git-status]))
   {:trials 150 :max-size 40 :ns 'skal.surface-property-test}))

;; ---------------------------------------------------------------- 5. complete, screen, prompt, table, errors

(deftest complete-path-candidates-never-throws
  (pbt/check!
   (prop/for-all [w (gen/one-of [(gen/elements ["~" "~/" "." "/" "/nonexistent_xyz_999/" "" "foo/bar"])
                                 (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "~abc/.")) 0 12))])]
     (pbt/reached! (= "~" w) :tilde)
     (vector? (vec (complete/path-candidates w))))
   {:trials 100 :ns 'skal.surface-property-test :reach #{:tilde}}))

(deftest screen-hit-line-respects-display-width-for-cjk-and-emoji
  (pbt/check!
   (prop/for-all [line (gen/fmap #(apply str %)
                                 (gen/vector (gen/elements ["a" "b" "日" "本" "😀" "e\u0301" "\n" "\t"]) 1 35))
                  w (gen/choose 10 60)
                  chosen? gen/boolean]
     (let [n (count line)
           pos (vec (distinct (sort (filter #(< % n) [0 (quot n 2) (max 0 (dec n))]))))
           lines (screen/search-lines {:query "x" :sel (if chosen? 0 1) :cands [line]
                                       :hits [{:line line :pos pos}]} w 5)
           rendered (second lines)
           dw (width/display-width rendered)]
       (pbt/reached! (str/includes? line "日") :cjk)
       (pbt/reached! (str/includes? line "😀") :emoji)
       (<= dw (dec w))))
   {:trials 180 :max-size 30 :ns 'skal.surface-property-test :reach #{:cjk :emoji}}))

(deftest prompt-cwd-respects-home-directory-boundary
  (let [old-cwd @st/cwd
        h (str/replace (st/home) #"/+$" "")]
    (try
      (pbt/check!
       (prop/for-all [suffix (gen/elements ["" "/tmp-sub" "2" "2/proj" "-extra/a"])]
         (let [dir (str h suffix)]
           (reset! st/cwd dir)
           ;; Ensure no .git ancestor intercepts by testing outside git or checking non-git behavior
           (let [got (with-redefs [prompt/git-root (constantly nil)] (prompt/prompt-cwd))]
             (pbt/reached! (= "" suffix) :exact-home)
             (pbt/reached! (str/starts-with? suffix "/") :under-home)
             (pbt/reached! (and (seq suffix) (not (str/starts-with? suffix "/"))) :sibling-prefix)
             (cond
               (= "" suffix) (= "~" got)
               (str/starts-with? suffix "/") (= (str "~" suffix) got)
               :else (= dir got)))))
       {:trials 60 :ns 'skal.surface-property-test :reach #{:exact-home :under-home :sibling-prefix}})
      (finally (reset! st/cwd old-cwd)))))

(deftest table-row-format-handles-non-keyword-keys
  (pbt/check!
   (prop/for-all [k (gen/elements [:a "str-key" 1 42 'sym nil])
                  v (gen/one-of [gen/small-integer (gen/elements ["x" "日本語" nil])])
                  idx? gen/boolean]
     (let [{:keys [header row]} (table/row-format [{k v}] {:width 80 :index idx?})]
       (and (= 2 (count header))
            (string? (row 0 {k v})))))
   {:trials 80 :ns 'skal.surface-property-test}))

(defn- naive-osa-distance
  "Full n x m Optimal String Alignment reference for verifying banded errors/distance."
  [^String a ^String b limit]
  (let [n (count a) m (count b)]
    (if (> (Math/abs (- n m)) limit)
      (inc limit)
      (let [d (make-array Long/TYPE (inc n) (inc m))]
        (doseq [i (range (inc n))] (aset d i 0 (long i)))
        (doseq [j (range (inc m))] (aset d 0 j (long j)))
        (doseq [i (range 1 (inc n)) j (range 1 (inc m))]
          (let [cost (if (= (.charAt a (dec i)) (.charAt b (dec j))) 0 1)
                v (min (inc (aget d (dec i) j)) (inc (aget d i (dec j))) (+ cost (aget d (dec i) (dec j))))
                v (if (and (> i 1) (> j 1)
                           (= (.charAt a (dec i)) (.charAt b (- j 2)))
                           (= (.charAt a (- i 2)) (.charAt b (dec j))))
                    (min v (inc (aget d (- i 2) (- j 2))))
                    v)]
            (aset d i j (long v))))
        (min (aget d n m) (inc limit))))))

(deftest errors-distance-matches-full-osa-reference
  (pbt/check!
   (prop/for-all [a (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abcd")) 0 10))
                  b (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abcd")) 0 10))
                  limit (gen/choose 0 5)]
     (let [got (errors/distance a b limit)
           ref (naive-osa-distance a b limit)]
       (pbt/reached! (<= got limit) :within-limit)
       (pbt/reached! (> got limit) :over-limit)
       (and (= ref got)
            (= got (errors/distance b a limit)))))
   {:trials 250 :max-size 20 :ns 'skal.surface-property-test
    :reach #{:within-limit :over-limit}}))

;; ---------------------------------------------------------------- 6. Scale probes

(deftest scale-probes
  ;; 1) table/fit-widths & render on a 100 KB cell finishes fast without O(W) hang
  (let [big (apply str (repeat 100000 "x"))
        t0 (System/nanoTime)
        out (table/render [{:a big :b "ok"}] {:width 80})
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (is (< ms 2000) (str "table/render on 100 KB cell took " ms " ms"))
    (is (every? #(<= (width/display-width %) 80) (str/split-lines out))))

  ;; 2) errors/distance with limit=2 on 20,000-char strings uses O(limit) memory and stays fast
  (let [s1 (apply str (repeat 20000 "a"))
        s2 (str s1 "b")
        s3 (apply str (repeat 20000 "b"))
        t0 (System/nanoTime)
        d1 (errors/distance s1 s2 2)
        d2 (errors/distance s1 s3 2)
        ms (/ (- (System/nanoTime) t0) 1e6)]
    (is (= 1 d1))
    (is (= 3 d2))
    (is (< ms 2000) (str "errors/distance on 20k strings took " ms " ms")))

  ;; 3) std/top across the n=4096 heap vs n=4097 sort boundary matches reference
  (let [rows (vec (for [i (range 4200)] {:id i :k (mod (* i 7919) 10000)}))
        top-4096 (std/top 4096 :k rows)
        top-4097 (std/top 4097 :k rows)
        ref (vec (sort-by :k #(compare %2 %1) rows))]
    (is (= 4096 (count top-4096)))
    (is (= 4097 (count top-4097)))
    (is (= (mapv :k (take 4096 ref)) (mapv :k top-4096)))
    (is (= (mapv :k (take 4097 ref)) (mapv :k top-4097))))

  ;; 4) sgtg2 snapshot > 4 MiB truncates cleanly <= 4 MiB and preserves :v2/:v3
  (let [huge (apply str (repeat (* 5 1024 1024) "z"))
        edn-s (sgtg2/encode-value-snapshot {:v1 huge :v2 {:keep 42} :v3 [1 2 3]})
        parsed (edn/read-string edn-s)]
    (is (<= (count (.getBytes edn-s "UTF-8")) sgtg2/max-value-bytes))
    (is (true? (:truncated parsed)))
    (is (= {:keep 42} (:v2 parsed)))
    (is (= [1 2 3] (:v3 parsed)))))
