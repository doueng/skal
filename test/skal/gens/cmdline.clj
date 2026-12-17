(ns skal.gens.cmdline
  "Generators for command lines (test.check style: generators live apart from the
  properties in skal.parse-property-test, which judge them).
  gen-case yields {:items [{:stages [stage ...] :then op} ...]} where each stage
  is either {:op :cmd :assigns [...] :words [...] :redirs [...]} or {:op :clj :src s}."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]))

(def gen-plain
  "A word part without any shell meaning (including UTF-8)."
  (gen/fmap #(apply str %)
            (gen/not-empty
             (gen/vector (gen/frequency
                          [[8 (gen/elements (seq "abcxyzABC019_-.,+@%/"))]
                           [2 (gen/elements [\λ \日 \é \ö])]])
                         1 7))))

(def gen-quoted-single
  "Text safe inside single quotes (no ')."
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements (seq "ab |&;<>()$*?#~\"\\ λ日")) 0 7)))

(def gen-quoted-double
  "Text that may appear inside double quotes (escaped by render)."
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements (seq "ab |&;<>()$*?#~'\"\\ λ日")) 0 7)))

(def gen-var-name
  (gen/elements ["HOME" "FOO" "BAR_1" "?"]))

(def gen-glob-str
  (gen/elements ["*.clj" "a?b" "a[0-9]*" "src/*.zig"]))

(def gen-part
  (gen/frequency
   [[6 (gen/fmap (fn [s] [:plain s]) gen-plain)]
    [2 (gen/fmap (fn [s] [:single s]) gen-quoted-single)]
    [2 (gen/fmap (fn [s] [:double s]) gen-quoted-double)]
    [1 (gen/fmap (fn [s] [:escaped s]) (gen/elements [" " "|" "&" ";" "$" "(" "'" "\"" "*"]))]
    [1 (gen/fmap (fn [v] [:var v]) gen-var-name)]
    [1 (gen/fmap (fn [g] [:glob g]) gen-glob-str)]]))

(def gen-word (gen/not-empty (gen/vector gen-part 1 3)))

(def gen-assign
  (gen/let [k (gen/elements ["FOO" "BAR" "X_1"])
            v gen-plain]
    [k v]))

(def gen-redir
  (gen/let [kind (gen/elements [:> :>> :< :2> :&> :dup])
            target gen-plain]
    {:kind kind :target target}))

(def gen-cmd-stage
  (gen/let [cmd gen-plain
            assigns (gen/frequency [[4 (gen/return [])] [1 (gen/vector gen-assign 1 2)]])
            args (gen/vector gen-word 0 4)
            redirs (gen/frequency [[4 (gen/return [])] [1 (gen/vector gen-redir 1 2)]])]
    {:op :cmd
     :assigns assigns
     :words (into [[[:plain (str "c" cmd)]]] args)
     :redirs redirs}))

(def gen-clj-stage
  (gen/elements [{:op :clj :src "(inc 1)" :form '(inc 1)}
                 {:op :clj :src "(count [1 2])" :form '(count [1 2])}
                 {:op :clj :src "#(str %)" :form nil}]))

(def gen-stage
  (gen/frequency [[5 gen-cmd-stage] [1 gen-clj-stage]]))

(def gen-pipeline
  ;; Avoid leading Clojure stage followed by nothing (classify would treat as :clj)
  (gen/one-of
   [(gen/not-empty (gen/vector gen-cmd-stage 1 3))
    (gen/let [first-s gen-cmd-stage
              more (gen/vector gen-stage 1 2)]
      (into [first-s] more))]))

(def gen-case
  (gen/let [pipes (gen/not-empty (gen/vector gen-pipeline 1 3))
            ops (gen/vector (gen/elements [:and :or :seq]) (count pipes))
            bg gen/boolean]
    {:items (mapv (fn [p op i] {:stages p :then (if (= i (dec (count pipes))) (when bg :bg) op)})
                  pipes ops (range))}))

(defn- dq [s] (str/replace s #"([\"\\$])" "\\\\$1"))

(defn render-part [[k s]]
  (case k
    :plain s
    :single (str "'" s "'")
    :double (str "\"" (dq s) "\"")
    :escaped (str "\\" s)
    :var (if (= s "?") "$?" (str "${" s "}"))
    :glob s))

(defn render-redir [{:keys [kind target]}]
  (case kind
    :> (str "> " target)
    :>> (str ">> " target)
    :< (str "< " target)
    :2> (str "2> " target)
    :&> (str "&> " target)
    :dup "2>&1"))

(defn render-stage [st]
  (if (= :clj (:op st))
    (:src st)
    (str/join " "
              (concat
               (for [[k v] (:assigns st)] (str k "=" v))
               (for [w (:words st)] (apply str (map render-part w)))
               (for [r (:redirs st)] (render-redir r))))))

(defn render
  "Source text of a generated case."
  [{:keys [items]}]
  (str/join " "
            (for [{:keys [stages then]} items]
              (str (str/join " | " (map render-stage stages))
                   (case then :and " &&" :or " ||" :seq ";" :bg " &" nil "")))))

(def gen-text
  "Any text, including broken quotes, parens, newlines, and UTF-8, for totality checks."
  (gen/fmap #(apply str %)
            (gen/vector (gen/frequency
                         [[4 gen/char-ascii]
                          [2 (gen/elements (seq "()[]{}'\"|&;<>$\\#\n\t"))]
                          [1 (gen/elements [\λ \日 \é])]])
                        0 50)))

(def gen-incomplete
  "Lines that MUST be incomplete? = true."
  (gen/one-of
   [(gen/fmap #(str "echo '" %) (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc ()|&")) 0 10)))
    (gen/fmap #(str "echo \"" %) (gen/fmap #(apply str %) (gen/vector (gen/elements (seq "abc ()|&'")) 0 10)))
    (gen/fmap #(str "(+ 1 " %) (gen/elements ["" "2" "(inc 3)" "[1 2"]))
    (gen/elements ["[1 2" "{:a 1" "(str \"unclosed" "echo ${FOO" "ls |" "ls | " "a &&" "a ||" "echo \\"])]))

(def gen-complete-invalid-shell
  "Shell lines that MUST be complete (incomplete? = false) yet fail parse with ex-info."
  (gen/elements ["| ls" "ls >" "ls >>" "ls <" "ls 2>" "ls &>" "&& ls" "|| ls" "; ls" "ls | | wc"]))

(def gen-cell
  (gen/one-of
   [gen/small-integer
    (gen/double* {:infinite? false :NaN? false :min -1e4 :max 1e4})
    gen/boolean
    (gen/fmap #(apply str %) (gen/vector (gen/frequency [[5 gen/char-alphanumeric] [1 (gen/elements [\λ \日 \é \space])]]) 0 10))
    (gen/map (gen/elements [:a :b]) gen/small-integer {:max-elements 2})
    (gen/return nil)]))

(def gen-rows
  "Seqs of non-empty flat/nested maps with keyword keys."
  (gen/vector (gen/map (gen/elements [:name :size :type :pid :user :x-y]) gen-cell {:min-elements 1 :max-elements 5}) 0 30))

(def gen-jsonl-cell
  "JSON-roundtrippable scalar/map values (no floats with precision quirks vs int)."
  (gen/one-of
   [gen/small-integer
    gen/boolean
    (gen/fmap #(apply str %) (gen/vector (gen/frequency [[5 gen/char-alphanumeric] [1 (gen/elements [\λ \日 \é])]]) 0 8))
    (gen/return nil)]))

(def gen-jsonl-rows
  (gen/vector (gen/map (gen/elements [:name :size :type :pid :user :x-y]) gen-jsonl-cell {:max-elements 5}) 0 25))

(def ^:private gen-line-char
  (gen/frequency
   [[6 (gen/elements (map char (range 0x20 0x7f)))]
    [2 (gen/elements [\λ \日 \é \tab])]]))

(def gen-lines
  "Strings without newlines or carriage returns (constructed directly, no such-that)."
  (gen/vector (gen/fmap #(apply str %) (gen/vector gen-line-char 0 16)) 0 20))
