(ns skal.history-search-test
  "Ctrl+R key by key through skal.editor/handle: it searches the history
  fzf's way for what the line holds, newest first and each line once; the
  chosen line shows in the buffer; Enter takes it to edit, not to run;
  Escape, Ctrl+C and Ctrl+G give the line back; lines of several lines
  come whole."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [skal.edit :as e]
            [skal.editor :as editor]
            [skal.screen :as screen]))

(def hist
  "Oldest first."
  ["git status" "ls src" "(defn sq [x]\n  (* x x))" "git stash pop" "git status" "echo hi"])

(def ctx
  {:step (fn [es a] (e/step es a {:history hist}))
   :enter (fn [_ _] :accept)
   :incomplete? (constantly false)
   :history (constantly hist)
   :complete (fn [_ _] {:start 0 :candidates []})
   :width 80 :height 24})

(defn- keys->es
  "The state after typing line then ks: a string is typed, a keyword a
  bound action, a vector a raw key."
  [line ks]
  (reduce (fn [es k] (editor/handle es (cond (string? k) [:text k] (keyword? k) [:action k] :else k) ctx))
          (editor/fresh (e/state line))
          ks))

(defn- line [es] [(:buf es) (:cur es)])
(defn- hits [es] (mapv :line (get-in es [:search :hits])))
(defn- below [es] (:below (editor/view es {:width 80 :height 24})))

(deftest opens-on-the-history-newest-first-each-once
  (let [es (keys->es "" [:search-backward])]
    (is (= ["echo hi" "git status" "git stash pop" "(defn sq [x]\n  (* x x))" "ls src"] (hits es)))
    (is (= ["echo hi" 7] (line es)) "the newest shows in the line")
    (is (nil? (:done es)))))

(deftest the-line-is-the-query
  (let [es (keys->es "gst" [:search-backward])]
    (is (= "gst" (get-in es [:search :query])))
    (is (= ["git status" "git stash pop"] (hits es)) "fuzzy: g, then s and t")))

(deftest typing-narrows-backspace-widens
  (let [es (keys->es "" [:search-backward "g" "s" "p"])]
    (is (= ["git stash pop"] (hits es)))
    (is (= ["git stash pop" 13] (line es)))
    (is (= ["git status" "git stash pop"] (hits (keys->es "" [:search-backward "g" "s" "p" :backward-delete-char]))))
    (is (= "git " (get-in (keys->es "" [:search-backward "git s" :backward-kill-word]) [:search :query]))
        "Ctrl+W drops a word")
    (testing "nothing matches: the line as it was, the search still open"
      (let [es (keys->es "draft" [:search-backward "zzz"])]
        (is (= ["draft" 5] (line es)))
        (is (:search es))))))

(deftest moving-chooses
  (let [es (keys->es "git" [:search-backward :search-backward])]
    (is (= "git stash pop" (:buf es)) "Ctrl+R again: the next"))
  (is (= "git stash pop" (:buf (keys->es "git" [:search-backward :down]))))
  (is (= "git status" (:buf (keys->es "git" [:search-backward :down :up]))))
  (is (= "git stash pop" (:buf (keys->es "git" [:search-backward :down :down :down])))
      "stops at the last"))

(deftest enter-takes-the-line-to-edit
  (let [es (keys->es "draft" [:search-backward :backward-kill-line "gsp" :enter])]
    (is (= ["git stash pop" 13] (line es)))
    (is (nil? (:search es)) "the search is over")
    (is (nil? (:done es)) "and nothing ran")
    (is (= ["draft" 5] (line (editor/handle es [:action :undo] ctx))) "undo gives the line back")
    (is (= [:accept "git stash pop"] (:done (editor/handle es [:action :enter] ctx))) "Enter again runs it")))

(deftest undo-keeps-one-step
  (is (= [{:buf "draft" :cur 5}] (:undo (keys->es "draft" [:search-backward :backward-kill-line "gsp" :down :enter])))
      "taking a line is one step back to the line it replaced")
  (is (empty? (:undo (keys->es "draft" [:search-backward "x" :up [:ignore "\u001b"]])))
      "a search given up leaves none"))

(deftest scrolls-a-line-at-a-time
  (let [many (mapv #(str "cmd " %) (range 30))
        cx (assoc ctx :history (constantly many))
        go (fn [ks] (reduce (fn [es k] (editor/handle es (if (keyword? k) [:action k] k) cx)) (editor/fresh (e/state "")) ks))
        drawn (fn [es] (->> (:below (editor/view es {:width 80 :height 24})) rest (map #(str/replace % #"\u001b\[[0-9;]*m" ""))))
        down11 (go (into [:search-backward] (repeat 11 :down)))]
    (is (= 11 (count (drawn down11))) "11 hits under the query line on 24 rows")
    (is (= "  cmd 28" (first (drawn down11))) "past the last row the list moves one line")
    (is (= "> cmd 18" (last (drawn down11))))
    (is (= "  cmd 28" (first (drawn (editor/handle down11 [:action :up] cx)))) "and stays put going back up")))

(deftest escape-gives-the-line-back
  (doseq [k [[:action :vi-cmd-mode] [:ignore "\u001b"] [:action :cancel] [:ignore "\u0007"]]]
    (let [es (keys->es "draft" [:search-backward :backward-kill-line "git" :down k])]
      (is (= ["draft" 5] (line es)) (pr-str k))
      (is (nil? (:search es)))
      (is (nil? (:done es)) "Ctrl+C ends the search, not the line"))))

(deftest other-keys-take-the-line-and-act
  (let [es (keys->es "" [:search-backward "ls" :beginning-of-line])]
    (is (= ["ls src" 0] (line es)))
    (is (nil? (:search es)))))

(deftest lines-of-several-lines
  (let [es (keys->es "" [:search-backward "sq" :enter])]
    (is (= "(defn sq [x]\n  (* x x))" (:buf es)) "taken whole"))
  (let [rows (below (keys->es "" [:search-backward "sq"]))]
    (is (str/includes? (first rows) "history> sq_"))
    (is (str/includes? (second rows) "↵") "drawn on one row")
    (is (= 2 (count rows)))))

(deftest drawn-as-fzf-does
  (let [rows (below (keys->es "" [:search-backward "git"]))
        plain (map #(str/replace % #"\u001b\[[0-9;]*m" "") rows)]
    (is (= ["history> git_  2/5" "> git status" "  git stash pop"] plain))
    (is (str/includes? (second rows) "\u001b[7m") "the chosen one in reverse video")
    (is (str/includes? (nth rows 2) "\u001b[1;36mg") "matched letters bold"))
  (testing "a long line scrolls to its last matched letter"
    (let [l (str (apply str (repeat 100 \a)) "zz")
          r (-> (screen/search-lines {:query "zz" :sel 0 :cands [] :hits [{:line l :pos [100 101]}]} 40 5)
                second (str/replace #"\u001b\[[0-9;]*m" ""))]
      (is (str/starts-with? r "> …"))
      (is (str/ends-with? r "zz"))
      (is (<= (count r) 37)))))
