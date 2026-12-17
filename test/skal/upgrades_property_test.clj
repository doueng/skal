(ns skal.upgrades-property-test
  "Property-based tests covering transducer fusion equivalence, std/top
  reference oracle, live preview safety (accept & reject), unit-literal & ?
  rewriting, syntax highlighter totality/quotes/reject spans, and TUI explorer
  state machine / access-path / TimSort / paging / filtering round-trips."
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.exec :as exec]
            [skal.explore :as explore]
            [skal.highlight :as highlight]
            [skal.ipc :as ipc]
            [skal.parse :as parse]
            [skal.pbt :as pbt]
            [skal.preview :as preview]
            [skal.state :as st]
            [skal.std :as std]))

(defn- ensure-user-api! []
  (when-not (fs/directory? @st/cwd)
    (reset! st/cwd (System/getProperty "user.dir")))
  (binding [*ns* (create-ns 'user)]
    (refer-clojure)
    (require '[skal.api :refer :all])))

(defn- run-val [cmd]
  (ensure-user-api!)
  (let [res (exec/run-pipeline (get-in (parse/parse cmd) [:items 0 :pipeline])
                               {:mode :capture :cmd cmd})]
    (try (if (seq? (:value res)) (vec (:value res)) (:value res))
         (finally (when-let [c (:cleanup res)] (c))))))

;; ---------------------------------------------------------------- 1. Transducer fusion & std/top oracle

(def ^:private gen-row
  (gen/let [n (gen/elements ["alpha" "beta" "gamma" "delta" "eps"])
            size (gen/frequency [[4 (gen/choose 0 5000)] [1 (gen/return nil)]])
            tag (gen/elements [:file :dir :link nil])
            score (gen/one-of [(gen/choose -100 100) (gen/return nil)])
            sub (gen/one-of [(gen/choose 0 99) (gen/return nil)])]
    {:name n :size size :tag tag :score score :a {:b sub}}))

(def ^:private gen-table
  (gen/vector gen-row 0 22))

(def ^:private gen-xform-stage
  (gen/one-of
   [(gen/let [op (gen/elements [">" ">=" "<" "<=" "=" "!="])
              v (gen/choose 0 4000)]
      {:kind :where-cmp
       :cmd (str "where :size " op " " v)
       :fn (fn [rows] (vec (std/where :size op v rows)))})
    (gen/let [pat (gen/elements ["^a" "e" "a$"])]
      {:kind :where-re
       :cmd (str "where :name =~ " pat)
       :fn (fn [rows] (vec (std/where :name "=~" pat rows)))})
    (gen/let [v (gen/choose 0 4000)]
      {:kind :qmark
       :cmd (str "? (and :size (> :size " v "))")
       :fn (fn [rows] (vec (filter #(and (:size %) (> (:size %) v)) rows)))})
    (gen/let [ks (gen/not-empty (gen/vector (gen/elements [:name :size :tag :score :a.b]) 1 4))]
      (let [ks (vec (distinct ks))]
        {:kind :select
         :cmd (str "select " (str/join " " (map pr-str ks)))
         :fn (fn [rows] (vec (apply std/select (conj ks rows))))}))
    (gen/let [k (gen/elements [:tag :score])]
      {:kind :reject
       :cmd (str "reject " (pr-str k))
       :fn (fn [rows] (vec (std/reject k rows)))})
    (gen/return {:kind :compact :cmd "compact :tag" :fn (fn [rows] (vec (std/compact :tag rows)))})
    (gen/return {:kind :uniq :cmd "uniq" :fn (fn [rows] (vec (std/uniq rows)))})
    (gen/return {:kind :uniq-by :cmd "uniq-by :name" :fn (fn [rows] (vec (std/uniq-by :name rows)))})
    (gen/return {:kind :default :cmd "default :score 0" :fn (fn [rows] (vec (std/default :score 0 rows)))})
    (gen/return {:kind :rename :cmd "rename :score :pts" :fn (fn [rows] (vec (std/rename :score :pts rows)))})
    (gen/let [sub (gen/elements ["a" "e" "be" "zzz"])]
      {:kind :find-text :cmd (str "find-text " sub) :fn (fn [rows] (vec (std/find-text sub rows)))})
    (gen/let [n (gen/choose 0 10)]
      {:kind :take :cmd (str "take " n) :fn (fn [rows] (vec (take n rows)))})
    (gen/let [n (gen/choose 0 6)]
      {:kind :drop :cmd (str "drop " n) :fn (fn [rows] (vec (drop n rows)))})]))

(def ^:private gen-sink-stage
  (gen/one-of
   [(gen/return nil)
    (gen/return {:kind :length :cmd "length" :fn count})
    (gen/return {:kind :sum :cmd "sum :size" :fn #(std/sum :size %)})
    (gen/return {:kind :count-by :cmd "count-by :tag" :fn #(vec (std/count-by :tag %))})
    (gen/let [n (gen/choose 1 5)]
      {:kind :top :cmd (str "top " n " :size") :fn #(vec (std/top n :size %))})]))

(deftest transducer-fusion-matches-reference
  (ensure-user-api!)
  (pbt/check!
   (prop/for-all [rows gen-table
                  stages (gen/vector gen-xform-stage 1 4)
                  sink gen-sink-stage]
     (doseq [s stages] (pbt/reached! (:kind s)))
     (pbt/reached! (if sink (:kind sink) :no-sink))
     (pbt/reached! (some #(nil? (:size %)) rows) :nil-size)
     (let [cmd (str (pr-str rows) " | "
                    (str/join " | " (map :cmd (cond-> stages sink (conj sink)))))
           got (run-val cmd)
           want (let [mid (reduce (fn [acc s] ((:fn s) acc)) rows stages)]
                  (if sink ((:fn sink) mid) mid))]
       (if (= :top (:kind sink))
         ;; On equal :size ties, heap vs sort order of tied rows may differ; keys must match.
         (= (mapv :size want) (mapv :size got))
         (= want got))))
   {:trials 50 :max-size 25 :ns 'skal.upgrades-property-test
    :reach #{:where-cmp :where-re :select :reject :compact :uniq :uniq-by :default :rename :take :drop :length :sum :count-by :top :no-sink :nil-size}}))

(deftest transducer-fusion-respects-shadowed-vars
  (ensure-user-api!)
  (let [u (the-ns 'user)
        old (ns-resolve u 'length)]
    (try
      (intern u 'length (fn [rows] (+ 1000 (count rows))))
      (let [cmd "[{:size 10} {:size 20}] | where :size > 0 | length"
            res (exec/run-pipeline (get-in (parse/parse cmd) [:items 0 :pipeline])
                                   {:mode :capture :cmd cmd})]
        (is (= 1002 (:value res))))
      (finally
        (ns-unmap u 'length)
        (when old (binding [*ns* u] (refer 'skal.api :only '[length])))))))

(deftest std-top-matches-independent-sort-reference
  (pbt/check!
   (prop/for-all [rows (gen/vector (gen/let [id gen/small-integer
                                             sz (gen/one-of [(gen/choose -500 500) (gen/return nil)])]
                                     {:id id :size sz})
                                   0 50)
                  n (gen/choose 0 30)]
     (let [got (vec (std/top n :size rows))
           ref (vec (take n (sort-by :size #(compare %2 %1) rows)))
           row-freqs (frequencies rows)]
       (pbt/reached! (zero? n) :n-zero)
       (pbt/reached! (> n (count rows)) :n-gt-count)
       (pbt/reached! (some #(nil? (:size %)) rows) :has-nil)
       (and (= (count ref) (count got))
            (= (mapv :size ref) (mapv :size got))
            (every? (fn [[r cnt]] (<= cnt (get row-freqs r 0))) (frequencies got)))))
   {:trials 150 :max-size 40 :ns 'skal.upgrades-property-test
    :reach #{:n-zero :n-gt-count :has-nil}}))

;; ---------------------------------------------------------------- 2. Live preview safety (accept & reject)

(def ^:private gen-safe-source
  (gen/elements ["ls" "ps" "df" "env" "jobs" "history" "alias" "sys" "which foo" "dirh"]))

(def ^:private gen-safe-where-op
  (gen/elements ["=" "!=" ">" ">=" "<" "<=" "eq" "ne" "gt" "ge" "lt" "le"
                 "like" "not-like" "=~" "!~" "in" "starts-with" "ends-with"]))

(def ^:private gen-safe-transform
  (gen/one-of
   [(gen/let [op gen-safe-where-op]
      [:where op (str "where :size " op " 10")])
    (gen/return [:where-1 "where :name"])
    (gen/elements [[:select "select :name :size"]
                   [:reject "reject :mode"]
                   [:column "column :name"]
                   [:columns "columns"]
                   [:sort-desc "sort-desc :size"]
                   [:top "top 5 :size"]
                   [:uniq "uniq"]
                   [:uniq-by "uniq-by :name"]
                   [:count-by "count-by :type"]
                   [:group-rows "group-rows :type"]
                   [:sum "sum :size"]
                   [:avg "avg :size"]
                   [:stats "stats :size"]
                   [:rename "rename :name :file"]
                   [:compact "compact :size"]
                   [:enumerate "enumerate"]
                   [:find-text "find-text foo"]
                   [:transpose "transpose"]
                   [:length "length"]
                   [:default "default :size 0"]
                   [:flatten-rows "flatten-rows :xs"]
                   [:window "window 3"]
                   [:take "take 5"]
                   [:drop "drop 1"]
                   [:first "first"]
                   [:last "last"]
                   [:reverse "reverse"]
                   [:count "count"]
                   [:sort "sort"]
                   [:kw ":name :size"]])]))

(deftest preview-accepts-all-safe-pipelines
  (ensure-user-api!)
  (let [old @st/aliases]
    (try
      (reset! st/aliases {})
      (pbt/check!
       (prop/for-all [src gen-safe-source
                      xf (gen/vector gen-safe-transform 0 3)]
         (pbt/reached! (first (str/split src #"\s+")))
         (doseq [x xf]
           (if (= :where (first x))
             (pbt/reached! (str "op:" (second x)))
             (pbt/reached! (first x))))
         (let [line (str/join " | " (cons src (map peek xf)))]
           (true? (preview/safe-pipeline? (parse/parse line)))))
       {:trials 180 :max-size 30 :ns 'skal.upgrades-property-test
        :reach #{"ls" "ps" "df" "env" "jobs" "history" "alias" "sys" "which" "dirh"
                 "op:=~" "op:!~" "op:>" "op:in" :select :where-1 :kw}})
      (finally
        (reset! st/aliases old)))))

(def ^:private gen-unsafe-cmd
  (gen/one-of
   [(gen/let [s (gen/elements ["ls" "ps" "df"])
              sub (gen/elements ["echo hi" "id" "pwd"])]
      [:sub (str s " $(" sub ")")])
    (gen/let [s (gen/elements ["ls" "ps"])
              expr (gen/elements ["(+ 1 2)" "(println :x)" "#(do true)"])]
      [:clj (str s " | where " expr)])
    (gen/let [op (gen/elements [">" ">>" "2>" "&>"])]
      [:redir (str "ls " op " /tmp/skal-preview-never")])
    (gen/return [:assign "FOO=bar ls"])
    (gen/let [k (gen/elements ["x" "ls" "foo"])]
      [:alias-mut (str "alias " k "=echo")])
    (gen/let [cmd (gen/elements ["rm -rf /tmp/x" "touch /tmp/x" "sh -c true"
                                 "ls | ? (> :size 0)"
                                 "ls | insert :k (constantly 1)"
                                 "ls | update-col :size inc"
                                 "ls | where :size evil-fn 5"
                                 "ls | where :size ~ foo"
                                 "open /dev/zero"
                                 "open /dev/null"
                                 "ls && echo hi"
                                 "ls ; echo hi"
                                 "select :name"])]
      [:disallowed cmd])]))

(deftest preview-never-accepts-unsafe-pipelines
  (ensure-user-api!)
  (pbt/check!
   (prop/for-all [[tag line] gen-unsafe-cmd]
     (pbt/reached! tag)
     (not (preview/safe-pipeline? (parse/parse line))))
   {:trials 80 :max-size 20 :ns 'skal.upgrades-property-test
    :reach #{:sub :clj :redir :assign :alias-mut :disallowed}})
  (let [old @st/aliases]
    (try
      (swap! st/aliases assoc "ls" "echo hijacked")
      (is (not (preview/safe-pipeline? (parse/parse "ls | select :name"))))
      (finally
        (reset! st/aliases old)))))

;; ---------------------------------------------------------------- 3. Unit-literal & ? rewriting

(def ^:private gen-byte-unit
  (gen/let [n (gen/one-of [(gen/choose 1 999) (gen/elements [0.5 1.5 2.25 10.75])])
            u (gen/elements ["b" "kb" "mb" "gb" "tb" "kib" "mib" "gib" "tib" "KB" "MiB" "GiB" "TiB"])]
    [n u (str n u)]))

(def ^:private gen-dur-unit
  (gen/let [n (gen/one-of [(gen/choose 1 999) (gen/elements [0.5 1.5 2.5])])
            u (gen/elements ["ms" "s" "m" "h" "d" "w"])]
    [n u (str n u)]))

(def ^:private gen-unit-str
  (gen/one-of
   [(gen/fmap #(nth % 2) gen-byte-unit)
    (gen/fmap #(nth % 2) gen-dur-unit)
    (gen/fmap #(str % "M") (gen/choose 1 999))]))

(deftest unit-literals-preserve-strings-and-comments
  (ensure-user-api!)
  (pbt/check!
   (prop/for-all [u gen-unit-str]
     (let [rows [{:name u} {:name "other"}]
           got-q (run-val (str (pr-str rows) " | ? (= :name " (pr-str u) ")"))
           got-c (run-val (str "(+ 1 ; " u "\n 2)"))]
       (pbt/reached! (str/includes? u ".") :decimal)
       (pbt/reached! (str/ends-with? u "M") :bigdec-suffix)
       (and (= [{:name u}] got-q)
            (= 3 got-c))))
   {:trials 60 :max-size 20 :ns 'skal.upgrades-property-test
    :reach #{:decimal :bigdec-suffix}}))

(deftest unit-literals-preserve-bigdecimals
  (ensure-user-api!)
  (pbt/check!
   (prop/for-all [m-int (gen/choose 0 9999)]
     (let [got-m (run-val (str "(+ " m-int "M 0)"))]
       (and (instance? java.math.BigDecimal got-m)
            (= (bigdec m-int) got-m))))
   {:trials 40 :max-size 20 :ns 'skal.upgrades-property-test}))

(deftest bare-unit-literals-evaluate-accurately
  (ensure-user-api!)
  (let [byte-mult {"b" 1 "kb" 1e3 "mb" 1e6 "gb" 1e9 "tb" 1e12
                   "kib" 1024 "mib" 1048576 "gib" 1073741824 "tib" 1099511627776}]
    (pbt/check!
     (prop/for-all [[n u s] gen-byte-unit]
       (pbt/reached! (str/lower-case u))
       (let [got (run-val (str "(+ " s " 0)"))
             want (long (* (double n) (byte-mult (str/lower-case u))))]
         (= want got)))
     {:trials 60 :max-size 20 :ns 'skal.upgrades-property-test
      :reach #{"b" "kb" "tb" "gib" "tib"}}))
  (pbt/check!
   (prop/for-all [[_ u s] gen-dur-unit]
     (pbt/reached! u)
     (let [got (run-val (str "(identity " s ")"))]
       (instance? java.time.Instant got)))
   {:trials 40 :max-size 20 :ns 'skal.upgrades-property-test
    :reach #{"ms" "s" "m" "h" "d" "w"}}))

;; ---------------------------------------------------------------- 4. Highlighter totality, quotes, reject & spans

(def ^:private gen-balanced-clj
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/fmap #(str "(" (str/join " " %) ")") (gen/vector inner 1 4))
       (gen/fmap #(str "[" (str/join " " %) "]") (gen/vector inner 0 3))
       (gen/fmap #(str "{" (str/join " " (mapcat (fn [k v] [k v]) (range (count %)) %)) "}") (gen/vector inner 0 3))
       (gen/fmap #(str "#{" (str/join " " %) "}") (gen/vector inner 0 3))
       (gen/fmap #(str "#(" (str/join " " %) ")") (gen/vector inner 1 3))
       (gen/fmap #(str "'" %) inner)]))
   (gen/elements ["a" "inc" "1" "10kb" ":k" "\"a ' ( b\"" "'sym" "'foo/bar"
                  "\\(" "\\)" "\\\"" "\\;" "; comment ) ]\n1"])))

(def ^:private gen-any-line
  (gen/one-of
   [gen-balanced-clj
    (gen/fmap #(str/join " | " %)
              (gen/vector (gen/elements ["ls" "where :size > 10kb" "select :name"
                                         "echo \"hi \\\" there\"" "echo 'a ( b'"
                                         "echo $HOME" "echo \\)" "echo hi # )"
                                         "unknown_cmd_xyz"])
                          1 4))
    gen/string-ascii]))

(deftest highlighter-spans-in-bounds
  (pbt/check!
   (prop/for-all [line gen-any-line
                  cur (gen/choose -1 120)]
     (let [n (count line)
           sp (highlight/spans line (min cur n))]
       (pbt/reached! (seq sp) :has-spans)
       (pbt/reached! (= :clj (parse/classify line)) :clj)
       (pbt/reached! (= :shell (parse/classify line)) :shell)
       (and (vector? sp)
            (every? (fn [[s e sgr]]
                      (and (integer? s) (integer? e) (string? sgr)
                           (<= 0 s) (< s e) (<= e n)))
                    sp))))
   {:trials 120 :max-size 20 :ns 'skal.upgrades-property-test
    :reach #{:has-spans :clj :shell}}))

(deftest highlighter-balanced-clj-never-flags-bad
  (pbt/check!
   (prop/for-all [form (gen/fmap #(str "(list 'x " % ")") gen-balanced-clj)]
     (pbt/reached! (str/includes? form "\\(") :char-open)
     (pbt/reached! (str/includes? form "\\)") :char-close)
     (pbt/reached! (str/includes? form "\\\"") :char-quote)
     (pbt/reached! (str/includes? form ";") :comment)
     (pbt/reached! (str/includes? form "#{") :set-lit)
     (pbt/reached! (str/includes? form "#(") :fn-lit)
     (let [sp (highlight/spans form -1)]
       (not (some (fn [[_ _ sgr]] (= "\u001b[31;4m" sgr)) sp))))
   {:trials 180 :max-size 15 :ns 'skal.upgrades-property-test
    :reach #{:char-open :char-close :char-quote :comment :set-lit :fn-lit}}))

(deftest highlighter-rejects-unbalanced-closers-and-pins-token-sgr
  (pbt/check!
   (prop/for-all [bad (gen/elements ["(+ 1 2))" "(+ 1 2]" "[1 2)" "{:a 1)" "(+ 1])"])]
     (let [sp (highlight/spans bad -1)]
       (boolean (some (fn [[_ _ sgr]] (= "\u001b[31;4m" sgr)) sp))))
   {:trials 40 :ns 'skal.upgrades-property-test})
  ;; Exact token SGR checks on structured lines
  (let [sp (set (highlight/spans "ls | where :size > 10kb # note" -1))]
    (is (contains? sp [0 2 "\u001b[1;36m"]) "data command ls")
    (is (contains? sp [3 4 "\u001b[1;33m"]) "pipe operator")
    (is (contains? sp [11 16 "\u001b[36m"]) "keyword :size")
    (is (contains? sp [19 23 "\u001b[35m"]) "unit literal 10kb")
    (is (contains? sp [24 30 "\u001b[2m"]) "shell # comment")))

;; ---------------------------------------------------------------- 5. Explorer state machine, TimSort & access-path

(def ^:private gen-map-key
  (gen/elements [:name :size :meta "foo bar" "k-1" 0 nil 'sym-key]))

(def ^:private gen-explore-val
  (gen/one-of
   [(gen/vector
     (gen/let [nm (gen/elements ["alpha" "beta" "gamma"])
               sz (gen/choose 1 500)
               extra (gen/elements ["x" "y"])]
       {:name nm :size sz "extra col" extra :nested {:a sz :b nm}})
     1 8)
    (gen/map gen-map-key (gen/one-of [gen/small-integer (gen/elements ["v1" "v2"]) (gen/return {:inner 42})])
             {:min-elements 1 :max-elements 6})
    (gen/vector (gen/one-of [gen/small-integer (gen/elements ["a" "b"])]) 0 8)
    (gen/set (gen/one-of [gen/small-integer (gen/elements ["x" "y" :k])]) {:min-elements 1 :max-elements 6})
    (gen/return [])
    (gen/elements [42 "hello" :kw true])]))

(def ^:private gen-explore-key
  (gen/elements ["j" "k" "h" "l" "g" "G" "s" :enter "u" :backspace :pgdn :pgup :ctrl-d :ctrl-u "/" :esc]))

(defn- expected-focused-val [st]
  (let [frames (:stack st)
        cur (peek frames)
        view (:view cur)
        visible (#'explore/apply-view cur)
        sel (when (< (:row cur) (count visible)) (nth visible (:row cur)))
        col-k (when (< (:col cur) (count (:cols view))) (nth (:cols view) (:col cur)))]
    (if (nil? sel)
      (:raw view)
      (case (:kind view)
        :table (get (:row sel) col-k)
        :map (:value (:row sel))
        :seq (:value (:row sel))
        :scalar (:raw view)))))

(deftest explorer-state-machine-and-access-path-roundtrip
  (pbt/check!
   (prop/for-all [v gen-explore-val
                  ks (gen/vector gen-explore-key 0 25)
                  page-rows (gen/choose 1 15)
                  w (gen/choose 20 140)
                  h (gen/choose 8 40)
                  root-name (gen/elements ["*1" "*2" "data"])]
     (pbt/reached! (set? v) :set-val)
     (pbt/reached! (= [] v) :empty-vec)
     (pbt/reached! (some #(= "/" %) ks) :filter-key)
     (pbt/reached! (some #{:pgdn :pgup} ks) :paging)
     (let [st (reduce (fn [s k]
                        (if (:done s) s (explore/step-key s k page-rows)))
                      (explore/init-state v root-name)
                      ks)
           frame-str (explore/render-frame st w h)
           path-str (explore/access-path st)
           evaluated (binding [*ns* (create-ns 'skal.explore-eval-tmp)]
                       (refer-clojure)
                       (intern *ns* (symbol root-name) v)
                       (eval (read-string path-str)))
           want (expected-focused-val st)
           ;; Test y (yank) and q (quit) transitions when not filtering or done
           st-open (if (:filtering? st) (explore/step-key st :esc page-rows) st)
           st-y (explore/step-key (assoc st-open :done nil) "y" page-rows)
           st-q (explore/step-key (assoc st-open :done nil) "q" page-rows)]
       (and (string? frame-str)
            (pos? (count frame-str))
            (= want evaluated)
            (= [:yank (explore/access-path st-open)] (:done st-y))
            (= [:quit] (:done st-q)))))
   {:trials 80 :max-size 15 :ns 'skal.upgrades-property-test
    :reach #{:set-val :empty-vec :filter-key :paging}}))

(deftest explorer-mixed-type-sort-is-transitive-past-timsort-threshold
  (pbt/check!
   (prop/for-all [rows (gen/vector
                        (gen/let [v (gen/one-of [gen/small-integer
                                                 (gen/double* {:infinite? false :NaN? false :min -100.0 :max 100.0})
                                                 (gen/elements ["10" "2" "a" :kw true false nil {:x 1} [1 2]])])]
                          {:val v})
                        35 60)]
     (let [st0 (explore/init-state rows "*1")
           st-desc (explore/step-key st0 "s" 10)
           st-asc (explore/step-key st-desc "s" 10)
           v-desc (#'explore/apply-view (peek (:stack st-desc)))
           v-asc (#'explore/apply-view (peek (:stack st-asc)))
           cmp #'explore/safe-val-compare]
       (and (= (count rows) (count v-desc) (count v-asc))
            (every? (fn [[a b]] (<= (cmp (:val (:row a)) (:val (:row b))) 0)) (partition 2 1 v-asc))
            (every? (fn [[a b]] (>= (cmp (:val (:row a)) (:val (:row b))) 0)) (partition 2 1 v-desc))
            (string? (explore/render-frame st-desc 80 20)))))
   {:trials 40 :max-size 20 :ns 'skal.upgrades-property-test}))

;; ---------------------------------------------------------------- 6. Flat IPC vs stdout race property

(deftest flat-ipc-vs-stdout-race-free
  (when (ipc/flat-available?)
    (let [snabb (or (System/getenv "SNABB_BIN")
                  (let [bb-path (some-> (fs/which "snabb") str)]
                    (when (and bb-path (find-ns 'snabb.flat)) bb-path)))]
      (when (and snabb (fs/exists? snabb))
        (dotimes [i 12]
          (let [mode (mod i 3)]
            (case mode
              0 (let [cmd (str "[{:x " i "} {:x " (+ i 10) "}] | " snabb
                               " -e '(let [in (snabb.flat/read-fd (parse-long (System/getenv \"SKAL_DATA_FD\")))] (snabb.flat/write-fd (parse-long (System/getenv \"SKAL_OUT_FD\")) (mapv #(update % :x inc) in)) nil)'"
                               " | sum :x")]
                  (is (= (+ (* 2 i) 12) (run-val cmd))))
              1 (let [cmd (str snabb " -e 'nil' | count")]
                  (is (= 0 (run-val cmd))))
              2 (let [cmd (str snabb " -e '(dotimes [k 2500] (println (str \"row-\" k \"-\" (apply str (repeat 32 \"a\")))))' | count")]
                  (is (= 2500 (run-val cmd)))))))))))
