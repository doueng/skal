(ns skal.frames-test
  "Every redraw reaches the terminal as one write inside synchronized output
  (DEC mode 2026), drawn over the old frame in place: no erase (ESC[J,
  ESC[2J) before text that follows it, so a terminal that shows the screen
  between two writes never shows the input blank. The editor's loop runs on
  scripted keys with skal.term's output recorded: the instant prompt's
  handoff, typing, the completion pager, Ctrl+R, a vi mode switch, Ctrl+L
  and Enter; and Alt+E's explorer, key by key."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [skal.complete :as c]
            [skal.edit :as e]
            [skal.editor :as editor]
            [skal.explore :as explore]
            [skal.prompt :as prompt]
            [skal.term :as term]
            [skal.vi :as vi]))

(def ^:private sync-on "\u001b[?2026h")
(def ^:private sync-off "\u001b[?2026l")

(defn- visible
  "s without its escape sequences, carriage returns and newlines: what of it
  draws characters."
  [s]
  (-> s
      (str/replace #"\u001b\[[0-?]*[ -/]*[@-~]" "")
      (str/replace #"\u001b[^\[]" "")
      (str/replace #"[\r\n]" "")))

(defn- frame-problems
  "What is wrong with the writes one step made, or nil: one write, wrapped in
  2026, with no ESC[2J and no ESC[J before text drawn after it. clear? allows
  the ESC[H ESC[2J that Ctrl+L asks for, first in its frame."
  [writes & [clear?]]
  (let [[w :as ws] writes]
    (cond
      (not= 1 (count ws)) (str (count ws) " writes: " (pr-str ws))
      (not (str/starts-with? w sync-on)) (str "not opened with 2026: " (pr-str w))
      (not (some-> (str/last-index-of w sync-off) (#(subs w (+ % (count sync-off)))) visible empty?))
      (str "not closed with 2026: " (pr-str w))
      (str/includes? (cond-> w clear? (str/replace-first (str sync-on "\u001b[H\u001b[2J") "")) "\u001b[2J")
      (str "clears the screen: " (pr-str w))
      :else (let [i (str/index-of w "\u001b[J")]
              (when (and i (seq (visible (subs w i))))
                (str "erases before drawing: " (pr-str w)))))))

(def ^:private words ["bar" "baz" "buzz" "bun"])

(defn- ctx [early]
  {:step (fn [es a] (e/step es a {:history ["echo one" "echo two"]}))
   :vi vi/step
   :clamp vi/clamp
   :enter e/enter
   :incomplete? (constantly false)
   :history (constantly ["echo one" "echo two"])
   :history-now (constantly ["echo one" "echo two"])
   :spans (fn [buf _] [[0 (min 4 (count buf)) "\u001b[32m"]])
   :complete (fn [buf cur]
               (let [s (c/word-start buf cur) w (subs buf s cur)]
                 {:start s
                  :candidates (vec (for [v words :when (str/starts-with? v w)]
                                     {:value v :complete true :desc (str "about " v)}))}))
   :edit-state #(e/state "")
   :tries (constantly nil)
   :effect (fn [_ es] es)
   :early early})

(defn- run-editor
  "Runs read-line! on keys, returning its line and the writes each step
  made: the first before any key, then one entry per key."
  [keys & [early]]
  (let [steps (atom [[]]) ks (atom keys)]
    (with-redefs [term/emit! (fn [s] (swap! steps #(conj (pop %) (conj (peek %) s))))
                  term/size (constantly [80 24])
                  term/input-waiting? (constantly false)
                  term/read-key (fn [_] (let [k (first @ks)] (swap! ks rest) (swap! steps conj []) (or k [:eof])))]
      (let [line (editor/read-line! "λ\u00a0~/x\n\u00a0  " (ctx early))]
        {:line line :steps @steps}))))

(defn- text [s] [:text s])
(defn- act [a] [:action a])

(def ^:private session
  "A line typed, completed through the pager, searched with Ctrl+R, edited
  in vi's normal mode, the screen cleared, and run."
  [["type" (text "echo b")]
   ["Tab: shares nothing more" (act :complete)]
   ["Tab: opens the pager" (act :complete)]
   ["Tab: chooses" (act :complete)]
   ["Escape closes the pager" [:ignore "\u001b"]]
   ["Ctrl+R opens the search" (act :search-backward)]
   ["Ctrl+R: type a query" (text "two")]
   ["Ctrl+R: Escape" [:ignore "\u001b"]]
   ["vi: normal mode" (act :vi-cmd-mode)]
   ["vi: append (insert mode)" (text "A")]
   ["type more" (text "z")]
   ["Ctrl+L" (act :clear-screen)]
   ["Enter" (act :accept)]])

(deftest editor-frames-are-atomic
  (let [{:keys [line steps]} (run-editor (map second session) (do (reset! prompt/early "λ\u00a0~/x\n\u00a0  ") (prompt/take-early! 80)))]
    (is (string? line))
    (testing "the instant prompt's handoff and the first draw"
      (is (nil? (frame-problems (first steps)))))
    (doseq [[[what] ws] (map vector session (rest steps))]
      (testing what (is (nil? (frame-problems ws (= what "Ctrl+L"))))))))

(deftest a-frame-overwrites-in-place
  (testing "each line ends with ESC[K and one ESC[J follows the last"
    (let [{:keys [steps]} (run-editor [(text "echo b") (act :complete) (act :complete) [:ignore "\u001b"] (act :accept)])
          [pager-frame] (nth steps 3)
          [closed-frame] (nth steps 4)]
      (is (str/includes? pager-frame "\u001b[K"))
      (is (= 1 (count (re-seq #"\u001b\[J" closed-frame))) "what the pager drew is erased below the line"))))

(deftest explore-frames-are-atomic
  (let [writes (atom []) ks (atom [:down :down :right :up :q])]
    (with-redefs-fn {#'term/emit! (fn [s] (swap! writes conj s))
                     #'term/raw! (fn [])
                     #'term/restore! (fn [])
                     #'term/size (constantly [80 24])
                     #'explore/decode-key (fn [_] (let [k (first @ks)] (swap! ks rest) (if (= k :q) "q" k)))}
      #(explore/explore [{:a 1 :b 2} {:a 3 :b 4} {:a 5 :b 6}]))
    (let [frames (->> @writes (drop 1) butlast)]
      (is (= 5 (count frames)) "one write a key")
      (doseq [f frames] (is (nil? (frame-problems [f])))))))
