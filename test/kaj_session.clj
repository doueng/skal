(ns kaj-session
  "skal in a pane of a throwaway headless Kaj (never your own), run as
  kajdrive scenarios (kaj's drive/kajdrive.clj): each is data, its keys sent
  as a terminal sends them, every wait on a state, never a fixed sleep. Two
  run at once, each in its own Kaj:

  - job control: the prompt, a Clojure value, a pipeline, Ctrl+Z, fg, Ctrl+C
    and its exit code, and Alt+Space doing nothing (each job step waits on
    the pane's foreground process);
  - T330, the history autosuggestion stays on the input line: typing,
    deleting and Ctrl+C never move the prompt or leave lines behind. Each
    [:expect name] waits for the exact screen and cursor in
    test/kaj/golden/suggestion.<name>.txt, then checks it holds 30 ms, so a
    late redraw fails too. KAJDRIVE_UPDATE=1 rewrites the goldens.

  Run: snabb test/kaj_session.clj. kajdrive comes from KAJDRIVE or :kajdrive
  in local.edn, else ~/projects/kaj/drive; exits 2 when there is none. KAJ_BIN
  picks kaj (else that checkout's zig-out/bin/kaj, else kaj on PATH)."
  (:require [babashka.classpath :as cp]
            [babashka.fs :as fs]))

(def root (str (fs/parent (fs/parent (fs/absolutize *file*)))))
(def local (try (read-string (slurp (str root "/local.edn"))) (catch Exception _ nil)))
(def kajdrive-src
  (or (System/getenv "KAJDRIVE") (:kajdrive local)
      (let [d (str (fs/path (fs/home) "projects" "kaj" "drive"))] (when (fs/exists? (str d "/kajdrive.clj")) d))
      (do (println "kaj_session: no kajdrive; set KAJDRIVE or :kajdrive in local.edn to kaj's drive/") (System/exit 2))))
(cp/add-classpath kajdrive-src)
(require '[kajdrive :as kd])

(def skal [(str (fs/which "snabb")) "-cp" (str root "/src") "-m" "skal.main"])

(defn jobctl [home]
  {:name "jobctl" :cmd skal :cwd root :size [100 30]
   :env {"XDG_DATA_HOME" (str home "/jobctl-data") "XDG_CONFIG_HOME" (str home "/none")}
   :steps [[:screen "λ"]
           [:type "(+ 40 2)"] [:key "enter"] [:screen "\n42\n"]
           [:type "ls src | (map :name)"] [:key "enter"] [:screen "skal"]
           ;; The job is in the foreground before Ctrl+Z, by the pane's process group.
           [:type "sleep 30"] [:key "enter"] [:fg "sleep"]
           [:key "ctrl+z"] [:screen "[1] stopped"]
           [:type "fg"] [:key "enter"] [:fg "sleep"]
           [:key "ctrl+c"] [:fg "snabb"]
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
  {:name "suggestion" :cmd skal :cwd (str home "/work") :size [80 12] :golden (str root "/test/kaj/golden")
   :env {"HOME" home "XDG_DATA_HOME" (str home "/data") "XDG_CONFIG_HOME" (str home "/config")}
   :steps [[:screen "λ"] [:expect "start"]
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
  (let [home (str (fs/create-temp-dir {:prefix "skal-kaj-"}))]
    (System/exit
     (try
       (if (every? kd/report (kd/run-all! [(jobctl home) (suggestion home)])) 0 1)
       (finally (fs/delete-tree home))))))

(-main)
