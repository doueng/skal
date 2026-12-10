(ns skal.pager-test
  "The completion pager, key by key through skal.editor/handle, as fish's:
  Tab inserts what the candidates share, a second Tab opens the pager, Tab,
  Shift+Tab and the arrows choose with the choice shown in the line, typing
  narrows, Enter takes, Escape and Ctrl+C give the word back, and it scrolls."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [skal.complete :as c]
            [skal.edit :as e]
            [skal.editor :as editor]
            [skal.screen :as screen]
            [skal.width :as width]))

(def words ["bar" "baz" "buzz" "bin/" "bun"])

(defn- ctx
  "An editor context completing the word at the cursor from ws, by prefix;
  a value ending in / is a folder, completed without a space."
  ([] (ctx words))
  ([ws]
   {:complete (fn [buf cur]
                (let [s (c/word-start buf cur) w (subs buf s cur)]
                  {:start s
                   :candidates (vec (for [v ws :when (str/starts-with? v w)]
                                      {:value v :complete (not (str/ends-with? v "/")) :desc (str "about " v)}))}))
    :step (fn [es a] (e/step es a {:history []}))
    :enter (fn [_ _] :accept)
    :incomplete? (constantly false)
    :history (constantly [])
    :width 80 :height 24}))

(defn- keys->es
  "The editor state after typing line then the keys: a string is typed
  text, a keyword a bound action, [:ignore s] an unbound sequence."
  [line ks & [cx]]
  (reduce (fn [es k] (editor/handle es (cond (string? k) [:text k] (keyword? k) [:action k] :else k) (or cx (ctx))))
          (editor/fresh (e/state line))
          ks))

(defn- line [es] [(:buf es) (:cur es)])
(defn- chosen [es] (some-> (:comp es) :sel))
(defn- shown [es] (mapv :value (get-in es [:comp :cands])))

(def esc [:ignore "\u001b"])

(deftest first-tab-shares-second-opens
  (let [es (keys->es "echo bu" [:complete])]
    (is (= ["echo bu" 7] (line es)) "buzz and bun share nothing more")
    (is (= ["buzz" "bun"] (shown es)) "so the pager opens")
    (is (nil? (chosen es)) "with nothing chosen"))
  (let [es (keys->es "echo ba" [:complete])]
    (is (= ["echo ba" 7] (line es)))
    (is (some? (:comp es))))
  (let [es (keys->es "echo bar" [:complete])]
    (is (= ["echo bar " 9] (line es)) "one left: completed, with a space")
    (is (nil? (:comp es))))
  (let [es (keys->es "x " [:complete] (ctx ["alpha-1" "alpha-2"]))]
    (is (= "x alpha-" (:buf es)) "the first Tab inserts what they share")
    (is (nil? (:comp es)) "without the pager")
    (is (= ["alpha-1" "alpha-2"] (shown (editor/handle es [:action :complete] (ctx ["alpha-1" "alpha-2"]))))
        "which the second Tab opens")))

(deftest tab-and-shift-tab-choose-and-preview
  (let [es (keys->es "echo b" [:complete :complete])]
    (is (= 0 (chosen es)))
    (is (= ["echo bar" 8] (line es)) "the choice shows in the line")
    (is (= "echo baz" (:buf (keys->es "echo b" [:complete :complete :complete]))))
    (is (= "echo bun" (:buf (keys->es "echo b" [:complete :complete-backward]))) "Shift+Tab from none: the last")
    (is (= "echo bun" (:buf (keys->es "echo b" [:complete :complete :complete-backward]))) "and wraps")
    (is (= "echo bar" (:buf (keys->es "echo b" (concat [:complete] (repeat 6 :complete))))) "Tab wraps")))

(deftest arrows-move-in-the-grid
  (testing "five items in 2 columns of 3 rows, filled down: bar baz buzz / bin/ bun"
    (let [cx (assoc (ctx) :width 40)
          go #(chosen (keys->es "echo b" (cons :complete %) cx))]
      (is (= 2 (:ncol (screen/pager-layout (editor/pager-items (mapv (fn [v] {:value v :desc (str "about " v)}) words)) 40))))
      (is (= 0 (go [:down])) "Down from none: the first")
      (is (= 1 (go [:down :down])))
      (is (= 3 (go [:down :forward-char])) "Right: the next column")
      (is (= 0 (go [:down :forward-char :backward-char])) "Left: back")
      (is (= 1 (go [:down :forward-char :forward-char])) "Right off the end: the next row")
      (is (= 4 (go [:down :up])) "Up from the first: the last"))))

(deftest typing-narrows-the-pager
  (let [es (keys->es "echo b" [:complete "a"])]
    (is (= ["echo ba" 7] (line es)))
    (is (= ["bar" "baz"] (shown es)) "typing narrows")
    (is (nil? (chosen es))))
  (is (= ["bar" "baz" "buzz" "bin/" "bun"] (shown (keys->es "echo b" [:complete "a" :backward-delete-char])))
      "Backspace widens")
  (let [es (keys->es "echo b" [:complete :complete "u"])]
    (is (= "echo baru" (:buf es)) "typing after a choice keeps it")
    (is (nil? (:comp es)) "and closes the pager when nothing matches"))
  (let [es (keys->es "echo b" [:complete :complete :complete :complete :complete " "])]
    (is (= "echo bin/ " (:buf es)) "a space ends the word")
    (is (nil? (:comp es))))
  (let [es (keys->es "echo b" [:complete "u" :complete])]
    (is (= "echo buzz" (:buf es)) "Tab chooses among what is left")))

(deftest enter-takes-escape-gives-back
  (let [es (keys->es "echo b" [:complete :complete :complete :enter])]
    (is (= ["echo baz " 9] (line es)) "Enter takes the choice, with a space")
    (is (nil? (:done es)) "and does not run the line")
    (is (nil? (:comp es))))
  (is (= "echo bin/" (:buf (keys->es "echo b" [:complete :complete-backward :complete-backward :enter])))
      "a folder takes no space")
  (is (= [:accept "echo b"] (:done (keys->es "echo b" [:complete :enter]))) "Enter with nothing chosen runs the line")
  (doseq [k [esc :vi-cmd-mode :cancel]]
    (let [es (keys->es "echo b" [:complete :complete :complete k])]
      (is (= ["echo b" 6] (line es)) (str k " gives back the word as typed"))
      (is (nil? (:comp es)))
      (is (nil? (:done es)) "and keeps the line")
      (is (= :insert (:mode es)) "Escape leaves insert mode alone while the pager is open")))
  (let [es (keys->es "echo b" [:complete :complete :beginning-of-line])]
    (is (= ["echo bar" 0] (line es)) "another key takes the choice and acts")
    (is (nil? (:comp es))))
  (is (= ["echo b" 6] (line (keys->es "echo b" [:complete :complete :complete :enter :undo])))
      "Undo after taking one gives back the word"))

(def many (vec (for [i (range 100)] (format "file%03d" i))))

(deftest the-pager-scrolls
  (let [items (editor/pager-items (mapv (fn [v] {:value v}) many))
        lines (screen/pager-lines items nil 40 5)]
    (is (= 6 (count lines)) "a page and a line saying where it is")
    (is (str/includes? (last lines) "rows 1 to 5 of 25"))
    (is (str/starts-with? (first lines) "file000  file025"))
    (is (str/includes? (last (screen/pager-lines items 7 40 5)) "rows 6 to 10 of 25") "the page holding the choice shows")
    (is (str/includes? (str/join (screen/pager-lines items 7 40 5)) "\u001b[7mfile007")))
  (testing "Page Down moves a page of rows"
    (let [cx (assoc (ctx many) :width 40 :height 12)
          es (keys->es "echo f" [:complete :complete :complete [:ignore "\u001b[6~"]] cx)]
      (is (= (editor/pager-page 12 "echo file0") (chosen es)))
      (is (= 0 (chosen (editor/handle es [:ignore "\u001b[5~"] cx))))
      (is (= 99 (chosen (reduce #(editor/handle %1 %2 cx) es (repeat 30 [:ignore "\u001b[6~"]))))
          "down to the last row of the column, and no further"))))

(deftest descriptions-in-parentheses
  (let [ls (screen/pager-lines [{:name "ls" :desc "Files as maps."} {:name "lsblk"}] 0 80 10)]
    (is (= 1 (count ls)))
    (is (str/includes? (first ls) "(Files as maps.)"))
    (is (str/starts-with? (first ls) "\u001b[7mls   ") "the chosen one, name padded, in reverse video"))
  (let [[l] (screen/pager-lines [{:name "a" :desc (apply str (repeat 100 "x"))}] nil 30 10)]
    (is (<= (width/display-width l) 29) "a long description is cut to fit")
    (is (str/includes? l "…)"))))

(deftest the-view-draws-the-pager
  (let [es (keys->es "echo b" [:complete :complete])
        v (editor/view es {:prompt "$ " :width 80 :height 24})]
    (is (= 2 (count (:below v))) "five fit in two rows on 80 columns")
    (is (str/includes? (first (:below v)) "(about bar)"))))
