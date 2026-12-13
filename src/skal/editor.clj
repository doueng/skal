(ns skal.editor
  "skal's line editor: reads keys (skal.term), steps
  the buffer (skal.edit, and skal.vi in normal mode), and draws it
  (skal.screen) with colours, the history autosuggestion, a completion menu
  and Ctrl+R search. handle is the editor as a function from a state and a
  key to the next state; read-line! is the loop around it. It runs the same
  on bb and snabb, since it needs nothing but libc and System/in."
  (:require [clojure.string :as str]
            [skal.fuzzy :as fuzzy]
            [skal.screen :as screen]
            [skal.term :as term]))

(def cursor-insert "\u001b[?25l")             ; no cursor in insert mode
(def cursor-normal "\u001b[?25h\u001b[4 q")   ; underscore in normal mode
(def cursor-command "\u001b[?25h\u001b[0 q")  ; a command gets the terminal's cursor

(def cont-prompt "The prompt of each line after the first." "\u00a0. ")

;; ------------------------------------------------------------ bindings

(def ^:private named-widgets
  "JLine widget names a keymap may still use, as editor actions."
  {"history-incremental-search-backward" :search-backward
   "clear-screen" :clear-screen
   "complete-word" :complete "expand-or-complete" :complete "menu-complete" :complete
   "accept-line" :accept
   "skal-accept-suggestion-and-run" :accept-suggestion-and-run
   "up-history" :up "up-line-or-history" :up "up-line-or-search" :up
   "down-history" :down "down-line-or-history" :down "down-line-or-search" :down
   "undo" :undo "vi-cmd-mode" :vi-cmd-mode "redisplay" :nothing "redraw-line" :nothing
   "beep" :nothing})

(defn widget-action
  "The action a keymap string names: one of named-widgets, or an editor
  action of the same name (backward-kill-word), or nil."
  [s known?]
  (or (named-widgets s) (let [k (keyword s)] (when (known? k) k))))

(def ^:private base-insert
  "Keys the editor has before the keymap: Enter, Backspace, arrows, Home,
  End, Delete, Ctrl+_ undo."
  {"\r" :enter "\n" :enter
   "\u007f" :backward-delete-char "\b" :backward-delete-char
   "\u001b[D" :backward-char "\u001bOD" :backward-char
   "\u001b[C" :forward-char "\u001bOC" :forward-char
   "\u001b[A" :up "\u001bOA" :up "\u001b[B" :down "\u001bOB" :down
   "\u001b[H" :beginning-of-line "\u001bOH" :beginning-of-line "\u001b[1~" :beginning-of-line
   "\u001b[F" :end-of-line "\u001bOF" :end-of-line "\u001b[4~" :end-of-line
   "\u001b[3~" :delete-char
   "\u001f" :undo
   "\u001bp" :toggle-preview
   "\u001be" :explore})

(def ^:private base-normal
  {"\r" :enter "\n" :enter
   "\u001b" :nothing
   "\u007f" :backward-char "\b" :backward-char
   "\u001b[D" :backward-char "\u001bOD" :backward-char
   "\u001b[C" :forward-char "\u001bOC" :forward-char
   "\u001b[A" :up "\u001bOA" :up "\u001b[B" :down "\u001bOB" :down
   "\u001b[H" :beginning-of-line "\u001b[F" :end-of-line "\u001b[3~" :delete-char
   "u" :undo})

(defn tries
  "The key lookups for insert and normal mode from a prepared keymap
  (skal.keymap/prepare), with the problems found: unknown widget names."
  [km known?]
  (let [problems (atom [])
        table (fn [base tbl]
                (into base
                      (for [[k a seqs] (get km tbl)
                            :let [act (if (string? a)
                                        (or (widget-action a known?)
                                            (do (swap! problems conj (str "keymap: " k ": no widget " a)) nil))
                                        a)]
                            :when act
                            s seqs]
                        [s act])))
        vi? (not= :emacs (:editing-mode km))
        ins (table (cond-> base-insert vi? (assoc "\u001b" :vi-cmd-mode)) :insert)
        nor (table base-normal :normal)]
    {:insert (term/trie ins) :normal (term/trie nor) :problems @problems}))

;; ------------------------------------------------------------ state

(defn fresh
  "The editor's state for a new line: skal.edit's state, the mode, the
  undo list, and no menu, search or completion under way."
  [edit-state]
  (assoc edit-state :mode :insert :undo [] :comp nil :search nil :preview? false))

(defn- set-text
  "buf and cur set as typing does: any yank, history or token cycle ends."
  [es buf cur]
  (assoc es :buf buf :cur cur :yank nil :hist nil :tok nil :arg nil :last :self-insert))

(defn- insert [es s]
  (let [{:keys [buf cur]} es]
    (set-text es (str (subs buf 0 cur) s (subs buf cur)) (+ cur (count s)))))

(defn suggestion
  "The rest of the newest history line that starts with buf and is longer,
  or nil: the autosuggestion."
  [buf hist]
  (when-not (str/blank? buf)
    (some (fn [l] (when (and (str/starts-with? l buf) (not (str/blank? (subs l (min (count l) (count buf)))))) (subs l (count buf))))
          (rseq (vec hist)))))

(defn- common-prefix [xs]
  (reduce (fn [a b] (subs a 0 (count (take-while true? (map = a b))))) xs))

;; ------------------------------------------------------------ completion pager
;;
;; fish's pager. Tab completes a word alone, or inserts what all candidates
;; share; when that adds nothing, Tab opens the pager with nothing chosen.
;; There Tab and Shift+Tab, the arrows, Ctrl+P/N and Page Up/Down choose,
;; and the chosen one shows in the line; typing or Backspace edits the word
;; and narrows the pager to what still matches; Enter takes the chosen one;
;; Escape or Ctrl+C gives back the word as typed; any other key takes the
;; chosen one and acts. :comp holds it: the candidates, :sel (nil until one
;; is chosen), and the line around the word, :head, :word and :tail.

(defn- one-each
  "One candidate per value: the same name from two sources is noise."
  [cs]
  (let [seen (volatile! #{})]
    (filterv (fn [c] (when-not (@seen (:value c)) (vswap! seen conj (:value c)))) cs)))

(defn- comp-line
  "[buf cur] the pager shows: the chosen value in place of the word."
  [{:keys [head word tail sel cands]}]
  (let [v (if sel (:value (nth cands sel)) word)]
    [(str head v tail) (+ (count head) (count v))]))

(defn- with-comp [es comp]
  (let [[b c] (comp-line comp)] (assoc (set-text es b c) :comp comp)))

(defn- open-pager
  "es with the pager open on cands for the word from start to the cursor,
  or nil when there are none."
  [es start cands]
  (let [{:keys [buf cur]} es]
    (when (seq cands)
      (assoc es :comp {:cands cands :sel nil :head (subs buf 0 start) :word (subs buf start cur) :tail (subs buf cur)}))))

(defn- complete
  "Tab with no pager: the word completed when one candidate is left, else
  what they all start with inserted, else the pager opened."
  [es ctx]
  (let [{:keys [buf cur]} es
        {:keys [start candidates]} ((:complete ctx) buf cur)
        cands (one-each candidates)
        word (subs buf start cur)]
    (case (count cands)
      0 es
      1 (let [{:keys [value complete]} (first cands)
              v (str value (when complete " "))]
          (set-text es (str (subs buf 0 start) v (subs buf cur)) (+ start (count v))))
      (let [p (common-prefix (map :value cands))]
        (if (> (count p) (count word))
          (set-text es (str (subs buf 0 start) p (subs buf cur)) (+ start (count p)))
          (open-pager es start cands))))))

(defn pager-items
  "The pager's items: {:name :desc} for each candidate."
  [cands]
  (mapv (fn [c] {:name (or (:display c) (:value c)) :desc (:desc c)}) cands))

(defn pager-page
  "Rows the pager shows on a terminal height rows high under a buffer of
  buf: half the screen, at least 6 when it fits, the rest left for scrollback."
  [height buf]
  (let [lines (inc (count (filter #{\newline} (str buf))))]
    (max 1 (min (- height lines 2) (max 6 (quot height 2))))))

(defn- grid-move
  "The index after moving dir (:next :prev :down :up :right :left
  :page-down :page-up) from sel among n items in nrow rows filled down
  each column first; page rows show at once."
  [sel dir n nrow page]
  (let [r (when sel (mod sel nrow))]
    (if (nil? sel)
      (if (#{:prev :up :left :page-up} dir) (dec n) 0)
      (case dir
        (:next :down) (mod (inc sel) n)
        (:prev :up) (mod (dec sel) n)
        :right (let [j (+ sel nrow)]
                 (cond (< j n) j
                       (and (< (inc r) nrow) (< (inc r) n)) (inc r)
                       :else 0))
        :left (let [j (- sel nrow)]
                (cond (>= j 0) j
                      (zero? r) (dec n)
                      :else (let [r (dec r)] (+ r (* nrow (quot (- n 1 r) nrow))))))
        ;; A page of rows down or up the same column.
        :page-down (min (dec n) (+ (- sel r) (min (dec nrow) (+ r page))))
        :page-up (+ (- sel r) (max 0 (- r page)))))))

(def ^:private pager-moves
  {:complete :next :nextd-if-empty :next :complete-backward :prev
   :down :down :up :up :forward-char :right :backward-char :left})

(def ^:private pager-escapes
  {"\u001b[6~" :page-down "\u001b[5~" :page-up "\u001b[Z" :prev})

(defn- narrow
  "After a key that edited the word: the pager on what still matches it,
  or closed when the word ended or nothing matches."
  [es ctx start]
  (let [{:keys [buf cur]} es
        {s :start cands :candidates} ((:complete ctx) buf cur)]
    (or (when (= s start) (open-pager es s (one-each cands)))
        es)))

(defn- pager-key
  "A key while the pager is open."
  [es [kind v :as key] ctx handle]
  (let [{:keys [cands sel head tail] :as comp} (:comp es)
        n (count cands)
        closed (assoc es :comp nil)
        dir (or (when (= kind :action) (pager-moves v)) (when (= kind :ignore) (pager-escapes v)))]
    (cond
      dir (let [{:keys [nrow]} (screen/pager-layout (pager-items cands) (:width ctx 80))
                page (pager-page (:height ctx 24) (:buf es))]
            (with-comp es (assoc comp :sel (grid-move sel dir n nrow page))))
      (or (= v :cancel) (= v :vi-cmd-mode) (= key [:ignore "\u001b"]))
      (assoc (with-comp es (assoc comp :sel nil)) :comp nil)
      (and (= v :enter) sel)
      (let [{:keys [value complete]} (nth cands sel)
            v (str value (when complete " "))
            before (zipmap [:buf :cur] (comp-line (assoc comp :sel nil)))]
        (-> (set-text closed (str head v tail) (+ (count head) (count v)))
            (update :undo #(vec (take-last 100 (conj (or % []) before))))))
      (and (not= :normal (:mode es)) (or (= kind :text) (= v :backward-delete-char)))
      (narrow (handle closed key ctx) ctx (count head))
      :else (handle closed key ctx))))

(defn- search-show
  "es with the Ctrl+R search s, its hits for query found again when fresh?,
  and the chosen hit shown in the line, or the line as it was when none.
  :top, the first hit drawn, moves only as far as keeps the chosen one in
  view, as fzf scrolls."
  [es s fresh? ctx]
  (let [s (if fresh? (assoc s :hits (fuzzy/search (:cands s) (:query s)) :sel 0 :top 0) s)
        [buf cur] (if-let [h (get (:hits s) (:sel s))] [(:line h) (count (:line h))] (:saved s))
        rows (max 1 (dec (pager-page (:height ctx 24) buf)))
        {:keys [sel top]} s
        top (cond (< sel top) sel (>= sel (+ top rows)) (- sel (dec rows)) :else top)]
    (assoc (set-text es buf cur) :search (assoc s :top top))))

(defn- search-open
  "Ctrl+R: the history newest first, each line once, searched fzf's way
  (skal.fuzzy) for what the line holds."
  [es ctx]
  (search-show es {:query (:buf es) :saved [(:buf es) (:cur es)]
                   :cands (fuzzy/candidates ((:history ctx)))}
               true ctx))

(def ^:private search-moves
  {:search-backward 1 :down 1 :complete 1 :nextd-if-empty 1
   :up -1 :complete-backward -1})

(def ^:private search-pages {"\u001b[6~" :page-down "\u001b[5~" :page-up "\u001b[Z" -1})

(defn- search-query
  "The query after an editing key, or nil when v does not edit it."
  [q [kind v]]
  (cond (#{:text :paste} kind) (str q (str/replace v #"[\r\n]+" " "))
        (= v :backward-delete-char) (subs q 0 (max 0 (dec (count q))))
        (= v :backward-kill-word) (str/replace q #"\S*\s*$" "")
        (= v :backward-kill-line) ""))

(defn- search-key
  "A key while Ctrl+R searches, as fzf's: typing, Backspace, Ctrl+W and
  Ctrl+U edit the query; Ctrl+R, Down and Tab choose the next hit, Up and
  Shift+Tab the one before, PgDn and PgUp a page; Enter takes the chosen
  line to edit, not to run; Escape, Ctrl+C or Ctrl+G give the line back;
  any other key takes the line and acts on it."
  [es [kind v :as key] ctx handle]
  (let [{:keys [query saved hits sel] :as s} (:search es)
        n (count hits)
        page (pager-page (:height ctx 24) (:buf es))
        step (or (when (= kind :action) (search-moves v))
                 (case (when (= kind :ignore) (search-pages v)) :page-down page :page-up (- page) -1 -1 nil))
        ;; While it searches, no undo step is kept (handle's own skips
        ;; it); taking the line keeps one, back to the line it replaced.
        take-line (fn [] (cond-> (assoc es :search nil)
                          (not= (:buf es) (first saved))
                          (update :undo #(vec (take-last 100 (conj (or % []) (zipmap [:buf :cur] saved)))))))]
    (cond
      step (search-show es (assoc s :sel (max 0 (min (dec n) (+ sel step)))) false ctx)
      (#{:cancel :vi-cmd-mode :nothing} v) (assoc (set-text es (first saved) (second saved)) :search nil)
      (= kind :ignore) (assoc (set-text es (first saved) (second saved)) :search nil)
      (#{:enter :accept} v) (take-line)
      :else (if-let [q (search-query query key)]
              (search-show es (assoc s :query q) true ctx)
              (handle (take-line) key ctx)))))

(defn handle
  "The editor state after key, one of term/read-key's results. ctx holds
  the functions the editor calls: :step (skal.edit/step with the history),
  :vi (skal.vi/step), :clamp (skal.vi/clamp), :enter (skal.edit/enter),
  :incomplete? (skal.parse/incomplete?), :pair and :unpair (balanced typing,
  skal.parinfer; optional), :history (the lines), :complete
  (skal.complete/complete), and :width and :height, the terminal's size
  the pager moves by (80x24 if missing). A finished line has :done [:accept line],
  [:eof] or [:cancel]; :fx holds what the terminal must do first
  (:clear-screen, :edit-in-editor)."
  [es [kind v :as key] ctx]
  (cond
   (:comp es) (pager-key (dissoc es :fx :done) key ctx handle)
   (:search es) (search-key (dissoc es :fx :done) key ctx handle)
   :else
   (let [es (dissoc es :fx :done)
         before (select-keys es [:buf :cur])
         normal? (= :normal (:mode es))
         nx (cond
              (= kind :eof) (assoc es :done [:eof])
              (= kind :ignore) es
              (= kind :paste) (insert es (str/replace v #"\r\n?" "\n"))
              (= kind :text) (cond normal? ((:vi ctx) es v)
                                   :else (if-let [{:keys [buf cur]} (some-> (:pair ctx) (apply [(:buf es) (:cur es) v]))]
                                           (set-text es buf cur)
                                           (insert es v)))
              :else
              (case v
                :nothing es
                :enter (let [{:keys [buf cur]} es
                             e ((:enter ctx) buf cur)]
                         (cond
                           (and (= e :accept) ((:incomplete? ctx) buf)) (set-text es (str buf "\n") (inc (count buf)))
                           (= e :accept) (assoc es :done [:accept buf])
                           (= :insert (first e)) (insert es (second e))
                           :else (assoc es :buf (second e) :cur (count (second e)) :done [:accept (second e)])))
                :accept (assoc es :done [:accept (:buf es)])
                :backward-delete-char (if-let [{:keys [buf cur]} (and (not normal?) (some-> (:unpair ctx) (apply [(:buf es) (:cur es)])))]
                                        (assoc (set-text es buf cur) :last :backward-delete-char)
                                        ((:step ctx) es v))
                :accept-suggestion-and-run (let [s (suggestion (:buf es) ((:history ctx)))
                                                 b (str (:buf es) s)]
                                             (assoc es :buf b :cur (count b) :done [:accept b]))
                :vi-cmd-mode (let [{:keys [buf cur]} es]
                               ((:clamp ctx) (assoc es :mode :normal :cur (if (and (pos? cur) (not= \newline (.charAt ^String buf (dec cur)))) (dec cur) cur))))
                :undo (if-let [u (peek (:undo es))]
                        (-> (set-text es (:buf u) (:cur u)) (assoc :undo (pop (:undo es))))
                        es)
                (:complete :complete-backward) (complete es ctx)
                :prevd-if-empty (if (empty? (:buf es)) (assoc es :buf "prevd" :cur 5 :done [:accept "prevd"]) es)
                :nextd-if-empty (if (empty? (:buf es)) (assoc es :buf "nextd" :cur 5 :done [:accept "nextd"]) (complete es ctx))
                :search-backward (search-open es ctx)
                :toggle-preview (update es :preview? not)
                (:clear-screen :edit-in-editor :explore) (assoc es :fx [v])
                ;; Forward at the end of the line takes the autosuggestion.
                (:forward-char :end-of-line)
                (let [{:keys [buf cur]} es
                      s (when (and (= cur (count buf)) (not normal?)) (suggestion buf ((:history ctx))))]
                  (if s (set-text es (str buf s) (+ cur (count s))) ((:step ctx) es v)))
                (let [nx ((:step ctx) es v)]
                  (case (:signal nx)
                    :eof (assoc nx :done [:eof])
                    :cancel (assoc es :done [:cancel])
                    nx))))
         nx (if (and (= :normal (:mode nx)) (not (:done nx)) (not= kind :text)) ((:clamp ctx) nx) nx)]
     (if (and (not= (:buf nx) (:buf before)) (not= v :undo) (not (:search nx)) (not (and (= :self-insert (:last nx)) (= :self-insert (:last es)) (= kind :text))))
       (update nx :undo #(vec (take-last 100 (conj (or % []) before))))
       nx))))

;; ------------------------------------------------------------ drawing

(defn view
  "What screen/render draws for state es."
  [es {:keys [prompt width height spans schema-hint preview history-now] :or {height 24}}]
  (let [{:keys [buf cur comp search mode done preview?]} es
        hist (when history-now (history-now))
        sug (when (and (not done) (not search) (not comp) (= mode :insert) (= cur (count buf)) (seq hist))
              (suggestion buf hist))
        computed-spans (or (when spans
                             (try (spans buf cur)
                                  (catch clojure.lang.ArityException _ (spans buf))
                                  (catch Throwable _ [])))
                           [])
        hint (when (and (not done) (not search) (not comp) schema-hint)
               (try (schema-hint buf cur) (catch Throwable _ nil)))
        prev-lines (when (and preview? (not done) (not search) (not comp) preview)
                     (try (preview buf width) (catch Throwable _ nil)))]
    {:prompt prompt :cont cont-prompt :buf buf :cur (if done (count buf) cur)
     :spans computed-spans
     :suggestion (when-not done sug)
     :below (cond
              done nil
              search (screen/search-lines search width (pager-page height buf))
              comp (screen/pager-lines (pager-items (:cands comp)) (:sel comp) width (pager-page height buf))
              (seq prev-lines) (cond-> (vec prev-lines) hint (conj hint))
              hint [hint])
     :width width}))

;; ------------------------------------------------------------ the loop

(defn read-line!
  "Reads one line on the terminal after printing prompt. Returns the line,
  \"\" for Ctrl+C, or nil at Ctrl+D on an empty line or the end of input.
  ctx: as handle's, plus :tries (insert and normal mode), :spans,
  :edit-state (a fresh skal.edit state), :effect, called with an effect
  and the state, returning the state after it, and :early, codes that move
  back over the instant prompt (skal.prompt/take-early!) or nil.

  Each step reaches the terminal as one frame (term/frame!) drawn over the
  last: the instant prompt's handoff with the head, a cursor shape for a
  new mode, Ctrl+L's move home, and Enter's newline all go in the frame
  they belong to, so a terminal never shows a step half done."
  [prompt ctx]
  (let [i (str/last-index-of prompt "\n")
        head (if i (subs prompt 0 (inc i)) "")
        tail (if i (subs prompt (inc i)) prompt)
        row (atom 0)
        shown-mode (atom nil)
        draw! (fn [es {:keys [start? clear? end]}]
                (let [[w h] (term/size)
                      mode (if (= :normal (:mode es)) :normal :insert)
                      _ (when clear? (reset! row 0))
                      {:keys [out] r :row} (screen/render (assoc (view es (assoc ctx :prompt tail :width w :height h)) :prev-row @row))]
                  (reset! row r)
                  (term/frame! (str (when start? (:early ctx))
                                    (when clear? "\u001b[H\u001b[2J")
                                    (when (or start? clear?) (screen/over head w))
                                    (when start? "\u001b[?2004h")
                                    (when (not= mode @shown-mode)
                                      (reset! shown-mode mode)
                                      (if (= :normal mode) cursor-normal cursor-insert))
                                    out)
                               end)))]
    ;; The empty line draws before the edit state exists: at the first
    ;; prompt, (:edit-state ctx) waits for the rest of skal to load.
    (draw! (fresh {:buf "" :cur 0}) {:start? true})
    (let [es0 (fresh ((:edit-state ctx)))]
      (loop [es es0]
        (let [key (term/read-key ((:tries ctx) (:mode es)))
              nx (handle es key (if (or (:comp es) (:search es) (= key [:action :search-backward])) (let [[w h] (term/size)] (assoc ctx :width w :height h)) ctx))
              nx (reduce (fn [s fx] ((:effect ctx) fx s)) nx (:fx nx))]
          (cond
            (:done nx)
            (do (draw! nx {:end (str "\r\n\u001b[?2004l" cursor-command)})
                (let [[how line] (:done nx)]
                  (case how :accept line :cancel "" :eof nil)))
            (some #{:clear-screen} (:fx nx))
            (do (draw! nx {:clear? true}) (recur nx))
            :else
            (do (when-not (term/input-waiting?) (draw! nx {})) (recur nx))))))))
