(ns skal.parinfer-test
  "Enter on a blank line closes forms from their indentation: examples, and
  a property over generated forms laid out by clojure.pprint."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [skal.parinfer :as pi]))

(deftest closes-by-indentation
  (is (= "(->> (ls)\n  (filter :dir?)\n  (map :name))" (pi/close "(->> (ls)\n  (filter :dir?)\n  (map :name)")))
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)))" (pi/close "(defn f [x]\n  (let [y 1]\n    (+ x y")))
  ;; A line back at column 0 ends the form above it.
  (is (= "(def a 1)\n(def b 2)" (pi/close "(def a 1\n(def b 2")))
  ;; Closers go before a comment; typed closers stay.
  (is (= "(map inc ; hi\n  [1 2])" (pi/close "(map inc ; hi\n  [1 2")))
  (is (= "(a (b) [c])" (pi/close "(a (b) [c]")))
  ;; Strings and char literals do not count.
  (is (= "(str \"(\" \\( 1)" (pi/close "(str \"(\" \\( 1")))
  (is (nil? (pi/close "(str \"abc")))
  ;; A line that ends a multi-line string takes the closers, not the line inside it.
  (is (= "(str \"a\nb\" x)" (pi/close "(str \"a\nb\" x")))
  (is (= "(a\n  (b \"x\n(\" c))" (pi/close "(a\n  (b \"x\n(\" c"))))

(deftest indents-under-the-open-form
  ;; Clojure's community style, as Tern indents: under the first argument
  ;; on the head's line, two in for a body form, one in otherwise.
  (is (= 5 (pi/indent "(->> (ls)")))
  (is (= 2 (pi/indent "(defn f [x]")))
  (is (= 2 (pi/indent "(when-let [x (f)]")))
  (is (= 1 (pi/indent "(foo")))
  (is (= 1 (pi/indent "(:a")))
  (is (= 6 (pi/indent "(let [a 1\n      b")))
  (is (= 1 (pi/indent "{:a 1")))
  (is (= 0 (pi/indent "(done)")))
  ;; Brackets in strings, comments and char literals do not count.
  (is (= 0 (pi/indent "(str \"(\" \\( 1) ; ("))))

(deftest reindent-formats-lines
  (is (= "(defn f [x]\n  (let [y 1]\n    (+ x y)))"
         (pi/reindent "(defn f [x]\n(let [y 1]\n(+ x y)\n)\n)" 0 4)))
  (is (= "(map inc\n     [1 2])" (pi/reindent "(map inc   \n       [1 2])" 0 1)))
  ;; A closer after a comment goes before it.
  (is (= "(foo) ; hi" (pi/reindent "(foo ; hi\n)" 0 1)))
  (is (= "(a [1]) ; one" (pi/reindent "(a [1 ; one\n]\n)" 0 2)))
  ;; Lines inside a string keep their text, spaces included.
  (is (= "(str \"a  \n   b\"\n     c)" (pi/reindent "(str \"a  \n   b\"\nc)" 0 2)))
  ;; Only the lines asked for.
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
  ;; Plain in a string, a comment, after a backslash, or before a word.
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

;; Balanced text: forms holding atoms, strings, char literals and comments with brackets.
(def text-gen
  (gen/recursive-gen
   (fn [inner] (gen/let [[o c] (gen/elements [["(" ")"] ["[" "]"] ["{" "}"] ["#{" "}"] ["#(" ")"]])
                         xs (gen/vector inner 0 4)]
                 (str o (str/join " " xs) c)))
   (gen/one-of [(gen/fmap str gen/keyword) (gen/fmap pr-str gen/symbol) (gen/fmap pr-str gen/small-integer)
                (gen/elements ["\"(\"" "\"a)b\"" "\\(" "\\)" "\\\"" "\"x\\\"y\"" "#\"[(]\"" "; c)\n" "\\space"])])))

(deftest typing-balanced-text-gives-it-back
  ;; Typing (or a paste that arrives as keys) never changes balanced text.
  (doseq [seed [1 2 3]]
    (let [r (tc/quick-check 300 (prop/for-all [s text-gen] (= s (type-out s))) :seed seed :max-size 30)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

;; Forms of symbols, keywords and numbers in lists, vectors and maps.
(def form-gen
  (gen/recursive-gen
   (fn [inner] (gen/one-of [(gen/list inner) (gen/vector inner)
                            (gen/fmap #(into {} %) (gen/vector (gen/tuple gen/keyword inner) 0 3))]))
   (gen/one-of [gen/symbol gen/keyword gen/small-integer])))

(defn- strip-trailing-closers
  "Each line without the closers that end it, as a person typing with
  parinfer would leave them."
  [s]
  (str/join "\n" (map #(str/replace % #"[\)\]\}]+$" "") (str/split-lines s))))

(defn check [form]
  (binding [pp/*print-right-margin* 30]
    (let [text (str/trimr (with-out-str (pp/pprint form)))]
      ;; Only forms: pprint lays a top-level atom on one line with no closers.
      (or (not (coll? form))
          (= text (pi/close (strip-trailing-closers text)))))))

(deftest pprinted-forms-close-back
  (doseq [seed [1 2 3]]
    (let [r (tc/quick-check 200 (prop/for-all [f form-gen] (check f)) :seed seed :max-size 30)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))

(deftest reindent-keeps-the-code
  ;; Formatting changes only whitespace: the forms read the same, and a
  ;; second pass changes nothing.
  (doseq [seed [1 2 3]]
    (let [r (tc/quick-check 200
                            (prop/for-all [f form-gen]
                              (binding [pp/*print-right-margin* 30]
                                (let [text (str/replace (str/trimr (with-out-str (pp/pprint f))) #"\n" "\n   ")
                                      n (count (str/split-lines text))
                                      once (pi/reindent text 0 n)]
                                  (and (= (read-string text) (read-string once))
                                       (= once (pi/reindent once 0 n))
                                       (every? #(not (str/ends-with? % " ")) (str/split-lines once))))))
                            :seed seed :max-size 30)]
      (is (:pass? r) (pr-str (select-keys r [:seed :shrunk]))))))
