(ns skal.repl
  "The interactive loop: skal's own line editor (skal.editor: vi keys with
  fish's emacs keys in insert mode from skal.keymap, skal.edit's actions,
  history, completion, autosuggestions), the fish prompt and
  cursor rules, then classify, evaluate or run, and print."
  (:require [clojure.string :as str]
            [skal.editor :as editor]
            [skal.prompt :as prompt]
            [skal.state :as st]
            [skal.term :as term]))

;; Only state, prompt and the editor's reader and screen load before the
;; first prompt; the rest loads on a background thread while the prompt is
;; up (see preload!). A lazy fn waits for preload! first: two threads
;; loading the same namespace at once can deadlock or see it half made (an
;; Enter typed under the instant prompt did).
(defonce ^:private preloaded (atom nil))
(defmacro ^:private lazy [sym] `(fn [& args#] (some-> @preloaded deref) (apply (requiring-resolve '~sym) args#)))
(def ^:private incomplete? (lazy skal.parse/incomplete?))
(def ^:private take-tty! (lazy skal.exec/take-tty!))
(def ^:private reap-jobs! (lazy skal.exec/reap-jobs!))
(def ^:private interrupt! (lazy skal.exec/interrupt!))
(def ^:private resume-report (lazy skal.resume/report))
(def ^:private may-exit? (lazy skal.exec/may-exit?))
(def ^:private hangup-jobs! (lazy skal.exec/hangup-jobs!))
(def ^:private history-lines (lazy skal.history/lines))
(def ^:private history-add! (lazy skal.history/add!))
(def ^:private history-record! (lazy skal.history/record!))
(def ^:private history-rich (lazy skal.history/rich-entries))
(def ^:private highlight-spans (lazy skal.highlight/spans))
(def ^:private highlight-schema-hint (lazy skal.highlight/schema-hint))
(def ^:private preview-lines (lazy skal.preview/preview-lines))
(def ^:private explore-val (lazy skal.explore/explore))
(def ^:private values-path (lazy skal.sgtg2/values-path))
(def ^:private write-values! (lazy skal.sgtg2/persist-values!))

(defn preload!
  "Loads everything the first line needs, off the main thread."
  []
  (reset! preloaded (future (try (require 'skal.run 'skal.complete 'skal.table 'skal.edit 'skal.vi
                                          'skal.history 'skal.highlight 'skal.preview 'skal.guixenv 'skal.facts
                                          'skal.sgtg2)
                                 ;; Before the first line runs: the Guix session's
                                 ;; variables when started from a stripped env.
                                 ((resolve 'skal.guixenv/load!) st/env)
                                 (catch Throwable _ nil)))))

(def cursor-insert editor/cursor-insert)
(def cursor-normal editor/cursor-normal)
(def cursor-command editor/cursor-command)

(def ^:private prompt-str skal.prompt/prompt-str)

;; ------------------------------------------------------------ evaluation and printing

(defonce ^:private nrepl (atom nil))

(defn start-nrepl!
  "Starts an nREPL server in this shell (live redefinition of commands and
  functions from your editor) and writes .nrepl-port in the config folder."
  [port]
  (if-let [s @nrepl]
    {:nrepl-port (:port s)}
    (let [start (requiring-resolve 'babashka.nrepl.server/start-server!)
          srv (start {:host "127.0.0.1" :port (or port 0) :quiet true})
          port (.getLocalPort ^java.net.ServerSocket (:socket srv))
          f (str (st/home) "/.config/skal/.nrepl-port")]
      (reset! nrepl {:server srv :port port})
      (clojure.java.io/make-parents f)
      (spit f (str port))
      {:nrepl-port port})))

(defn history-table []
  (history-rich))

(def ^:private print-value (lazy skal.run/print-value))
(def ^:private print-error (lazy skal.run/print-error))
(def ^:private eval-line (lazy skal.run/eval-line))

(defn- run-guarded
  "eval-line on a worker thread, so Ctrl+C can interrupt Clojure code. A
  thread that ignores the interrupt is left behind after a second."
  [line]
  (let [worker (atom nil)
        interrupted-at (atom nil)
        fut (future
              (reset! worker (Thread/currentThread))
              (try (eval-line line #(print-value % true))
                   (catch Throwable e e)))]
    (reset! st/interrupt-hook
            (fn []
              (reset! interrupted-at (System/currentTimeMillis))
              (interrupt!)
              (when-let [w @worker] (.interrupt ^Thread w))))
    (let [r (loop []
              (let [r (try (deref fut 50 ::pending)
                           ;; This thread interrupted: as Ctrl+C, never the shell's end.
                           (catch InterruptedException _
                             (when-let [f @st/interrupt-hook] (f))
                             ::pending))]
                (if (and (= r ::pending) @interrupted-at (> (- (System/currentTimeMillis) @interrupted-at) 1000))
                  (ex-info "interrupted; the evaluation ignored it and keeps running in the background" {:exit 130})
                  (if (= r ::pending) (recur) r))))]
      (reset! st/interrupt-hook nil)
      (reset! st/current-pgids #{})
      (take-tty!)
      r)))

(defonce ^:private persisted (atom {:slots [nil nil nil] :write nil}))

(defn- persist-values!
  "In a kaj pane, saves *1..*3 when they changed, on another thread so the
  prompt never waits for a large table. Values just restored count as
  changed: the pane has a new id, so a new file. Failing to save is silent;
  the shell works without it."
  []
  (when (get @st/env "KAJ_PANE")
    (let [slots (mapv #(some-> (ns-resolve (the-ns 'user) %) deref) '[*1 *2 *3])]
      (when-not (every? true? (map identical? slots (:slots @persisted)))
        (reset! persisted
                {:slots slots
                 :write (future
                          (try (when-let [path (values-path @st/env)]
                                 (write-values! (zipmap [:v1 :v2 :v3] slots) path))
                               (catch Throwable _ nil)))})))))

(defn- finish-persisting!
  "Waits for the last save. The next line may give kaj's socket to a program
  (skal.exec), whose messages must not mix with ours, or end the shell."
  []
  (some-> (:write @persisted) deref))

;; ------------------------------------------------------------ the editor's context

(def ^:private edit-step (lazy skal.edit/step))
(def ^:private edit-state (lazy skal.edit/state))
(def ^:private edit-enter (lazy skal.edit/enter))
(def ^:private vi-step (lazy skal.vi/step))
(def ^:private type-char (lazy skal.parinfer/type-char))
(def ^:private delete-back (lazy skal.parinfer/delete-back))
(def ^:private classify (lazy skal.parse/classify))

(defn- pair
  "Balanced typing (skal.parinfer) for text s typed at cur, in a Clojure
  line once the editor's code has loaded: {:buf :cur}, or nil to insert s."
  [buf cur s]
  (when (and @st/balanced-parens? (= 1 (count s)) (some-> @preloaded realized?)
             (= :clj (classify (str (subs buf 0 cur) s (subs buf cur)))))
    (type-char buf cur (first s))))

(defn- unpair [buf cur]
  (when (and @st/balanced-parens? (some-> @preloaded realized?) (= :clj (classify buf)))
    (delete-back buf cur)))
(def ^:private vi-clamp (lazy skal.vi/clamp))
(def ^:private complete (lazy skal.complete/complete))
(def ^:private run-line (lazy skal.exec/run-line))
(def ^:private parse-line (lazy skal.parse/parse))

(defn- edit-in-editor!
  "Ctrl+X Ctrl+E: the line in $VISUAL or $EDITOR, run as a foreground job with
  the terminal's own modes; the saved text comes back as the line, as in fish."
  [es]
  (let [f (java.io.File/createTempFile "skal-line" ".clj")
        editor (or (some #(not-empty (get @st/env %)) ["VISUAL" "EDITOR"]) "vi")]
    (try
      (spit f (:buf es))
      (term/emit! cursor-command)
      (prompt/restore-tty!)
      (run-line (parse-line (str editor " '" (.getPath f) "'")) {:mode :interactive :emit (fn [_])})
      (take-tty!)
      (term/raw!)
      (term/emit! cursor-insert)
      (let [s (str/replace (slurp f) #"\n+$" "")]
        (assoc es :buf s :cur (count s) :yank nil :hist nil :tok nil :arg nil))
      (finally (.delete f)))))

(defn- history-now [] (when (some-> @preloaded realized?) (history-lines)))

(defn- explore-in-prompt!
  "Alt+E: opens the interactive TUI explorer on *1; if the user yanks an
  access path with `y`, inserts it at the cursor."
  [es]
  (let [v (some-> (ns-resolve (the-ns 'user) '*1) deref)]
    (if (nil? v)
      es
      (do
        (term/emit! cursor-command)
        (prompt/restore-tty!)
        (let [yanked (try (explore-val v) (catch Throwable _ nil))]
          (term/raw!)
          (term/emit! cursor-insert)
          (if (and (string? yanked) (seq yanked))
            (let [{:keys [buf cur]} es
                  nb (str (subs buf 0 cur) yanked (subs buf cur))]
              (assoc es :buf nb :cur (+ cur (count yanked)) :yank nil :hist nil :tok nil :arg nil))
            es))))))

(defn- context
  "The editor's context: its functions and key lookups (skal.editor/handle)."
  [tries]
  {:step (fn [es a] (edit-step es a {:history (history-lines)}))
   :vi vi-step
   :clamp vi-clamp
   :enter edit-enter
   :pair pair
   :unpair unpair
   :incomplete? incomplete?
   :history history-lines
   :history-now history-now
   :spans (fn [buf cur] (when (and @st/prompt-highlight? (some-> @preloaded realized?)) (highlight-spans buf cur)))
   :schema-hint (fn [buf cur] (when (and @st/prompt-highlight? (some-> @preloaded realized?)) (highlight-schema-hint buf cur)))
   :preview (fn [buf width] (when (some-> @preloaded realized?) (preview-lines buf width)))
   :complete complete
   :edit-state edit-state
   :tries tries
   :effect (fn [fx es]
             (case fx
               :edit-in-editor (edit-in-editor! es)
               :explore (explore-in-prompt! es)
               es))})

(defn- keymap-tries
  "Insert and normal mode's key lookups from the keymap (skal.keymap),
  and its problems."
  []
  (let [km (try (if-let [f @st/keymap] @f ((requiring-resolve 'skal.keycache/prepared)))
                ;; A broken keymap file leaves the editor's own keys, never no shell.
                (catch Throwable e {:problems [(str "keymap: " (ex-message e))]}))
        ;; Any other widget name is taken as the editor action of that name;
        ;; loading skal.edit here to check it would race preload!.
        t (editor/tries km (constantly true))]
    {:tries {:insert (:insert t) :normal (:normal t)}
     :problems (into (vec (:problems km)) (:problems t))}))

;; ------------------------------------------------------------ the loop

(defn repl
  "Runs the interactive shell until exit or Ctrl+D. Returns the exit code."
  []
  (let [ran? (atom false)
        {:keys [tries problems]} (keymap-tries)
        ctx (context tries)]
    (doseq [p problems] (binding [*out* *err*] (println p)))
    ;; Ctrl+C while a line runs in the shell's own group (Clojure code).
    (term/on-signal! "INT" #(when-let [f @st/interrupt-hook] (f)))
    (preload!)
    (loop []
      (doseq [l (when (some-> @preloaded realized?) (reap-jobs!))] (binding [*out* *err*] (println l)))
      (when-let [s (and @ran? (resume-report true))] (term/emit! s))
      (persist-values!)
      ;; The editor's first frame moves back over the instant prompt and
      ;; draws over it: one write, never an erased prompt between two.
      (let [early (prompt/take-early! (term/width))
            _ (term/raw!)
            line (try (editor/read-line! (prompt-str) (assoc ctx :early early))
                      ;; A failing key, completion or colour must not end the shell.
                      (catch Throwable e (prompt/restore-tty!) (term/emit! cursor-command) (print-error e) ""))]
        (prompt/restore-tty!)
        ;; A Ctrl+C meant for a line that ended may have left the flag set;
        ;; it would end the next wait with InterruptedException and the shell.
        (Thread/interrupted)
        (finish-persisting!)
        (if (nil? line)
          (if (may-exit?)
            ;; The editor's last frame gave the command its cursor.
            (do (hangup-jobs!) @st/last-exit)
            (recur))
          (do
            (reset! ran? (not (str/blank? line)))
            (let [t0 (System/currentTimeMillis)
                  cwd-before @st/cwd
                  res (run-guarded line)
                  dur (- (System/currentTimeMillis) t0)
                  exit-code (cond
                              (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :skal/exit))
                              (:skal/exit (ex-data res))
                              (instance? Throwable res)
                              (or (:exit (ex-data res)) (when (instance? InterruptedException res) 130) 1)
                              :else (or @st/last-exit 0))]
              (history-record! line {:cwd cwd-before :exit exit-code :duration-ms dur :started-at t0})
              (cond
                (and (instance? clojure.lang.ExceptionInfo res) (contains? (ex-data res) :skal/exit))
                (do (hangup-jobs!) (:skal/exit (ex-data res)))
                (instance? Throwable res)
                (do (print-error res line)
                    (reset! st/last-exit exit-code)
                    (recur))
                :else (recur)))))))))
