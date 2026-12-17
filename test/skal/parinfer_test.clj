(ns skal.parinfer-test
  "Enter on a blank line closes forms from their indentation: examples, and
  properties over generated forms, body-forms, strings with parens/newlines,
  char literals, sets, closer-only lines, tabs, partial ranges, and balanced typing."
  (:require [clojure.pprint :as pp]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [skal.parinfer :as pi]
            [skal.pbt :as pbt]))

(deftest closes-by-indentation
  (is (= "(->> (ls)\n  (filter :dir?)\n  (map :name))" (pi/close "(->> (ls)\n  (filter :dir?)\n  (map :name)")))
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)))" (pi/close "(defn f [x]\n  (let [y 1]\n    (+ x y")))
  (is (= "(def a 1)\n(def b 2)" (pi/close "(def a 1\n(def b 2")))
  (is (= "(map inc ; hi\n  [1 2])" (pi/close "(map inc ; hi\n  [1 2")))
  (is (= "(a (b) [c])" (pi/close "(a (b) [c]")))
  (is (= "(str \"(\" \\( 1)" (pi/close "(str \"(\" \\( 1")))
  (is (nil? (pi/close "(str \"abc")))
  (is (= "(str \"a\nb\" x)" (pi/close "(str \"a\nb\" x")))
  (is (= "(a\n  (b \"x\n(\" c))" (pi/close "(a\n  (b \"x\n(\" c")))
  ;; Closers on their own indented lines stay valid without double-closing
  (is (= "(let [x 1]\n  (+ x 2)\n)" (pi/close "(let [x 1]\n  (+ x 2)\n)")))
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)\n  )\n)"
         (pi/close "(defn f [x]\n  (let [y 1]\n    (+ x y\n  )\n)"))))

(deftest indents-under-the-open-form
  (is (= 5 (pi/indent "(->> (ls)")))
  (is (= 2 (pi/indent "(defn f [x]")))
  (is (= 2 (pi/indent "(when-let [x (f)]")))
  (is (= 1 (pi/indent "(foo")))
  (is (= 1 (pi/indent "(:a")))
  (is (= 6 (pi/indent "(let [a 1\n      b")))
  (is (= 1 (pi/indent "{:a 1")))
  (is (= 0 (pi/indent "(done)")))
  (is (= 0 (pi/indent "(str \"(\" \\( 1) ; ("))))

(deftest reindent-formats-lines
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)))"
         (pi/reindent "(defn f [x]\n(let [y 1]\n(+ x y)\n)\n)" 0 4)))
  (is (= "(map inc\n     [1 2])" (pi/reindent "(map inc   \n       [1 2])" 0 1)))
  (is (= "(foo) ; hi" (pi/reindent "(foo ; hi\n)" 0 1)))
  (is (= "(a [1]) ; one" (pi/reindent "(a [1 ; one\n]\n)" 0 2)))
  (is (= "(str \"a  \n   b\"\n     c)" (pi/reindent "(str \"a  \n   b\"\nc)" 0 2)))
  (is (= "(a\n b)\n(c\nd)" (pi/reindent "(a\nb)\n(c\nd)" 0 1)))
  (is (= [0 1] (pi/form-lines "(a\n b)\n(c\n d" 1)))
  (is (= [2 3] (pi/form-lines "(a\n b)\n(c\n d" 2))))

(defn- type-out
  "Text typed one character at a time with balanced typing."
  [text]
  (:buf (reduce (fn [{:keys [buf cur]} c]
                  (or (pi/type-char buf cur c) {:buf (str (subs buf 0 cur) c (subs buf cur)) :cur (inc cur)}))
                {:buf "" :cur 0} text)))

(deftest balanced-typing
  (is (= {:buf "()" :cur 1} (pi/type-char "" 0 \()))
  (is (= {:buf "(a)" :cur 3} (pi/type-char "(a)" 2 \))))
  (is (= {:buf "(\"\")" :cur 2} (pi/type-char "()" 1 \")))
  (is (= {:buf "(\"ab\")" :cur 5} (pi/type-char "(\"ab\")" 4 \")))
  (is (nil? (pi/type-char "\"a\"" 2 \()))
  (is (nil? (pi/type-char "; x" 3 \()))
  (is (nil? (pi/type-char "\\" 1 \()))
  (is (nil? (pi/type-char "\"a\\\"" 3 \")))
  (is (nil? (pi/type-char "(a" 1 \()))
  (is (nil? (pi/type-char "(a" 2 \))))
  (is (= {:buf "" :cur 0} (pi/delete-back "()" 1)))
  (is (= {:buf "" :cur 0} (pi/delete-back "\"\"" 1)))
  (is (nil? (pi/delete-back "\"(\")" 3)))
  (is (nil? (pi/delete-back "(a)" 3))))

;; Balanced text: forms holding atoms, strings (with parens/newlines), char literals, sets, body-forms, comments.
(def text-gen
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/let [[o c] (gen/elements [["(" ")"] ["[" "]"] ["{" "}"] ["#{" "}"] ["#(" ")"]])
                 xs (gen/vector inner 0 4)]
         (str o (str/join " " xs) c))
       (gen/let [bf (gen/elements (sort pi/body-forms))
                 body (gen/vector inner 1 3)]
         (str "(" bf " " (str/join " " body) ")"))]))
   (gen/one-of [(gen/fmap str gen/keyword) (gen/fmap pr-str gen/symbol) (gen/fmap pr-str gen/small-integer)
                (gen/elements ["\"(\"" "\"a)b\"" "\"line1\n(line2\"" "\\(" "\\)" "\\\"" "\"x\\\"y\"" "#\"[(]\"" "; c)\n" "\\space"])])))

(deftest typing-balanced-text-gives-it-back
  (pbt/check!
   (prop/for-all [s text-gen]
     (pbt/reached! (str/includes? s "#{") :set)
     (pbt/reached! (str/includes? s "\\(") :char-lit)
     (pbt/reached! (str/includes? s "\n") :multiline-str)
     (= s (type-out s)))
   {:trials 250 :max-size 30 :ns 'skal.parinfer-test
    :reach #{:set :char-lit :multiline-str}}))

(deftest type-char-and-delete-back-roundtrip
  (pbt/check!
   (prop/for-all [prefix (gen/elements ["" " " "(foo " "[a " "{:k "])
                  suffix (gen/elements ["" " " ")" "]" "}" "\n"])
                  opener (gen/elements [\( \[ \{ \"])]
     (let [buf (str prefix suffix)
           cur (count prefix)
           typed (pi/type-char buf cur opener)
           undone (when typed (pi/delete-back (:buf typed) (:cur typed)))]
       (pbt/reached! opener)
       (and (some? typed)
            (= {:buf buf :cur cur} undone))))
   {:trials 120 :max-size 20 :ns 'skal.parinfer-test
    :reach #{\( \[ \{ \"}}))

;; Always produces a collection form (no top-level atom discards!), including strings with parens/newlines,
;; char literals, sets, and body-form symbols.
(def ^:private atom-gen
  (gen/one-of [gen/symbol
               (gen/elements (map symbol ["let" "defn" "when" "for" "cond" "try" "do"]))
               gen/keyword
               gen/small-integer
               (gen/elements ["(a)" "b)" "x\n(y" \a \( \) \"])]))

(def coll-form-gen
  (let [inner-gen (gen/recursive-gen
                   (fn [inner]
                     (gen/one-of [(gen/list inner)
                                  (gen/vector inner)
                                  (gen/set inner)
                                  (gen/fmap #(into {} %) (gen/vector (gen/tuple gen/keyword inner) 0 3))]))
                   atom-gen)]
    (gen/one-of [(gen/not-empty (gen/list inner-gen))
                 (gen/not-empty (gen/vector inner-gen))
                 (gen/not-empty (gen/set inner-gen))
                 (gen/not-empty (gen/fmap #(into {} %) (gen/vector (gen/tuple gen/keyword inner-gen) 1 3)))])))

(defn- strip-line-closers
  "Drops trailing closing brackets on one line without stripping a char literal like \\)."
  [^String line]
  (loop [end (count line)]
    (if (and (pos? end)
             (#{\) \] \}} (.charAt line (dec end)))
             (not (and (>= end 2) (= \\ (.charAt line (- end 2))))))
      (recur (dec end))
      (subs line 0 end))))

(defn- strip-trailing-closers
  "Each line without the closers that end it (outside multiline strings)."
  [s]
  (let [lines (vec (str/split s #"\n" -1))]
    (str/join
     "\n"
     (map-indexed
      (fn [i line]
        (let [prefix (str/join "\n" (subvec lines 0 (inc i)))]
          (if (:in-string? (pi/scan prefix (count prefix)))
            line
            (strip-line-closers line))))
      lines))))

(deftest pprinted-forms-close-back
  (pbt/check!
   (prop/for-all [f coll-form-gen]
     (binding [pp/*print-right-margin* 30]
       (let [text (str/trimr (with-out-str (pp/pprint f)))]
         (pbt/reached! (set? f) :set-form)
         (pbt/reached! (str/includes? text "\n") :multiline)
         (pbt/reached! (str/includes? text "\"") :has-string)
         (= text (pi/close (strip-trailing-closers text))))))
   {:trials 180 :max-size 25 :ns 'skal.parinfer-test
    :reach #{:set-form :multiline :has-string}}))

(deftest close-preserves-closers-on-their-own-indented-lines
  (pbt/check!
   (prop/for-all [bf (gen/elements (sort pi/body-forms))
                  indent-closer (gen/elements ["" "  " "\t"])
                  inner (gen/elements ["(+ x 1)" "[1 2 3]" "{:a 1}"])]
     (let [src (str "(" bf " [x]\n  " inner "\n" indent-closer ")")
           closed (pi/close src)]
       (pbt/reached! (= "\t" indent-closer) :tab-indent)
       (and (string? closed)
            (= (read-string src) (read-string closed)))))
   {:trials 100 :ns 'skal.parinfer-test :reach #{:tab-indent}}))

(deftest close-returns-nil-on-unclosed-string
  (pbt/check!
   (prop/for-all [pre (gen/elements ["(str " "(let [x " "(defn f []\n  "])
                  body (gen/elements ["abc" "a\nb" "x)y" "foo\\\""])]
     (nil? (pi/close (str pre "\"" body))))
   {:trials 60 :ns 'skal.parinfer-test}))

(deftest reindent-preserves-semantics-and-is-idempotent
  (pbt/check!
   (prop/for-all [f coll-form-gen
                  pad (gen/elements ["   " "\t" "  \t "])]
     (binding [pp/*print-right-margin* 30]
       (let [text (str/replace (str/trimr (with-out-str (pp/pprint f))) #"\n" (str "\n" pad))
             n (dec (count (str/split text #"\n" -1)))
             once (pi/reindent text 0 n)
             twice (pi/reindent once 0 n)]
         (pbt/reached! (str/includes? pad "\t") :has-tab)
         (and (= (read-string text) (read-string once))
              (= once twice)))))
   {:trials 150 :max-size 25 :ns 'skal.parinfer-test
    :reach #{:has-tab}}))

(deftest reindent-pins-want-indent-and-partial-ranges
  (pbt/check!
   (prop/for-all [bf (gen/elements (sort pi/body-forms))
                  arg (gen/elements ["[x]" "x" "1"])
                  body (gen/elements ["(+ 1 2)" ":ok" "x"])]
     (let [form1 (str "(" bf " " arg "\n" body ")")
           form2 "(other\n   untouched)"
           combined (str form1 "\n" form2)
           ;; Partial reindent of only lines 0..1 must leave lines 2..3 intact
           partial (pi/reindent combined 0 1)
           ls (str/split partial #"\n" -1)]
       (and (= 2 (pi/want-indent form1 (inc (str/index-of form1 "\n"))))
            (= (str "  " body ")") (nth ls 1))
            (= "(other" (nth ls 2))
            (= "   untouched)" (nth ls 3)))))
   {:trials 100 :ns 'skal.parinfer-test}))
