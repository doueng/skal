(ns rex-session
  "skal in real Rex panes on a throwaway Rex server (never your own), run as
  rexdrive scenarios: each is data, run inside Rex's Lua engine with real key
  events and event waits, no fixed sleeps. Two run at once, each in its own
  session:

  - job control: the prompt, a Clojure value, a pipeline, Ctrl+Z, fg, Ctrl+C
    and its exit code, and Alt+Space doing nothing (each job step waits on
    the foreground process, Rex's process_changed event);
  - T330, the history autosuggestion stays on the input line: typing,
    deleting and Ctrl+C never move the prompt or leave lines behind. Each
    [:expect name] waits for the exact screen and cursor in
    test/rex/golden/suggestion.<name>.txt, then checks it holds 30 ms, so a
    late redraw fails too. REXDRIVE_UPDATE=1 rewrites the goldens.

  Run: snabb test/rex_session.clj. rexdrive comes from REXDRIVE or :rexdrive
  in local.edn, else beside :rexmux-test, else ~/guix's
  desktop/build/rexdrive/src; exits 2 when there is none."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(def local (try (read-string (slurp (str root "/local.edn"))) (catch Exception _ nil)))
(def rexdrive-src
  (or (System/getenv "REXDRIVE") (:rexdrive local)
      (when-let [t (or (System/getenv "REXMUX_TEST") (:rexmux-test local))]
        (str (fs/path t ".." ".." "rexdrive" "src")))
      (let [d (str (fs/path (fs/home) "guix" "desktop" "build" "rexdrive" "src"))] (when (fs/exists? d) d))
      (do (println "rex_session: no rexdrive; set REXDRIVE or :rexdrive in local.edn") (System/exit 2))))
(cp/add-classpath rexdrive-src)
(require '[rexdrive :as rd])

(def skal [(str (fs/which "snabb")) "-cp" (str root "/src") "-m" "skal.main"])

(defn jobctl [home]
  {:name "jobctl" :cmd skal :cwd root :size [100 30]
   :env {"XDG_DATA_HOME" (str home "/jobctl-data") "XDG_CONFIG_HOME" (str home "/none")}
   :steps [[:screen "λ"] [:raw]
           [:type "(+ 40 2)"] [:key "enter"] [:screen "\n42\n"]
           [:type "ls src | (map :name)"] [:key "enter"] [:screen "skal"]
           ;; The job is in the foreground before Ctrl+Z, by Rex's process event.
           [:type "sleep 30"] [:key "enter"] [:fg "sleep"]
           [:key "ctrl+z"] [:screen "[1] stopped"] [:raw]
           [:type "fg"] [:key "enter"] [:fg "sleep"]
           [:key "ctrl+c"] [:fg "snabb"] [:raw]
           [:type "echo code=$?"] [:key "enter"] [:screen "code=130"]
           ;; Alt+Space is a common multiplexer prefix; in skal it must do
           ;; nothing, so the next x is typed in insert mode, not a delete.
           [:key "alt+space"] [:type "echo alt-ok"] [:key "enter"] [:screen "\nalt-ok"]]})

(defn suggestion [home]
  ;; History, oldest first as skal writes it: \n is a newline in the line.
  (fs/create-dirs (str home "/data/skal"))
  (fs/create-dirs (str home "/work"))
  ;; Balanced typing (T351) would make (+  into (+ ) with the cursor inside,
  ;; where no suggestion shows; these goldens are about the suggestion.
  (fs/create-dirs (str home "/config/skal"))
  (spit (str home "/config/skal/init.clj") "(set-balanced-parens! false)\n")
  (spit (str home "/data/skal/history")
        (str "1:rex sessions\n2:rex server status\\n\n3:rex server status\\n\n"
             "4:(+ 1\\n   2)\n5:rex session\n"))
  {:name "suggestion" :cmd skal :cwd (str home "/work") :size [80 12] :golden (str root "/test/rex/golden")
   :env {"HOME" home "XDG_DATA_HOME" (str home "/data") "XDG_CONFIG_HOME" (str home "/config")}
   :steps [[:screen "λ"] [:raw] [:expect "start"]
           [:type "rex ser"] [:expect "rex-ser"]
           [:type "v"] [:expect "rex-serv"]
           [:key "backspace"] [:expect "one-backspace"]
           [:key "backspace"] [:expect "two-backspaces"]
           [:keys ["backspace" "backspace" "backspace"]] [:expect "back-to-rex"]
           ;; Ctrl+C keeps the line as typed, without its suggestion, then a new prompt.
           [:key "ctrl+c"] [:expect "ctrl-c"]
           ;; A multi-line history entry suggests on the input line only.
           [:type "(+ "] [:expect "multi-line"]]})

(defn -main []
  (let [home (str (fs/create-temp-dir {:prefix "skal-rex-"}))
        srv (rd/server!)]
    (System/exit
     (try
       (let [scenarios [(jobctl home) (suggestion home)]
             results (rd/run-all! srv scenarios :parallel 2)
             golden (mapcat #(rd/golden! (str root "/test/rex/golden") %) (rest results))
             ok (every? rd/report results)]
         (doseq [{:keys [file want got]} golden]
           (println "FAIL golden" file) (println "want:") (print want) (println "got:") (print got))
         (if (and ok (empty? golden)) 0 1))
       (finally (rd/stop! srv) (fs/delete-tree home))))))

(-main)
