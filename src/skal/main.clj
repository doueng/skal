(ns skal.main
  "Entry point. skal starts the interactive shell; skal -c LINE runs one
  line; skal FILE runs a file of lines."
  (:require [babashka.ffi :as ffi]
            [skal.state :as st]))

;; skal.prompt loads in interactive!, after the terminal build has started.
(defn- pv [sym] @(ns-resolve 'skal.prompt sym))

(defn- libc [sym args ret & xs] (apply (ffi/cfn sym args ret) xs))

(def version "0.1.0")

(defn- setup-user-ns! []
  (binding [*ns* (create-ns 'user)]
    (refer-clojure)
    (require '[skal.api :refer :all]
             '[clojure.string :as str]
             '[clojure.set :as set]
             '[clojure.pprint :refer [pprint]])
    (doseq [s '[*1 *2 *3 *4 *5 *6 *7 *8 *9 *10 *e]] (intern *ns* s nil))))

(defn config-file [] (str (st/xdg-dir "XDG_CONFIG_HOME" ".config" false) "/init.clj"))

(defn- complain!
  "Prints msg below the instant prompt, which then stays: the editor draws a
  fresh one under the message."
  [msg]
  (when-let [early (and (find-ns 'skal.prompt) (pv 'early))]
    (when (some? @early) (reset! early nil) (println)))
  (binding [*out* *err*] (println msg)))

(defn- load-config! []
  (let [f (config-file)]
    (when (.exists (java.io.File. ^String f))
      (try (binding [*ns* (the-ns 'user)] (load-file f))
           (catch Throwable e (complain! (str "skal: error in " f ": " (ex-message e))))))))

(defn- run-lines
  "Runs lines without a terminal; prints values as plain tables."
  [lines]
  (let [eval-line (requiring-resolve 'skal.run/eval-line)
        print-value (requiring-resolve 'skal.run/print-value)]
    (loop [[l & more] lines buf ""]
      (if (nil? l)
        @st/last-exit
        (let [line (if (= "" buf) l (str buf "\n" l))]
          (if ((requiring-resolve 'skal.parse/incomplete?) line)
            (recur more line)
            (let [r (try (eval-line line #(print-value % nil)) (catch Throwable e e))]
              (cond (and (instance? clojure.lang.ExceptionInfo r) (contains? (ex-data r) :skal/exit))
                    (:skal/exit (ex-data r))
                    (instance? Throwable r)
                    (do ((requiring-resolve 'skal.run/print-error) r line)
                        (reset! st/last-exit (or (:exit (ex-data r)) 1))
                        (recur more ""))
                    :else (recur more "")))))))))

(defn- echo-off!
  "Turns off the terminal's echo until the editor is ready, so keys typed
  under the instant prompt are drawn once, by the editor. Returns a fn that
  puts the terminal's modes back: after each line the editor edits, and
  at the end."
  []
  (let [arena (ffi/global-arena)
        saved (ffi/alloc arena 64)
        quiet (ffi/alloc arena 64)]
    (when (and (zero? (libc "tcgetattr" [:int :pointer] :int 0 saved))
               (zero? (libc "tcgetattr" [:int :pointer] :int 0 quiet)))
      ;; struct termios: c_lflag at byte 12; ECHO is 0x8.
      (ffi/write quiet :int (bit-and-not (ffi/read quiet :int 12) 0x8) 12)
      (libc "tcsetattr" [:int :int :pointer] :int 0 0 quiet)
      (fn [] (libc "tcsetattr" [:int :int :pointer] :int 0 0 saved)))))

(defn- hangup-on-exit!
  "skal.exec/hangup-all! when anything ran; after a normal exit there is
  nothing left to hang up."
  []
  (when-let [f (and (find-ns 'skal.exec) (resolve 'skal.exec/hangup-all!))] (f)))

(defn- restore-values!
  "A file that cannot be read costs the old values, never the shell."
  [path]
  (try ((requiring-resolve 'skal.sgtg2/restore-values!) path)
       (catch Throwable e (complain! (str "skal: values not restored from " path ": " (ex-message e))))))

(defn- interactive!
  "Runs the shell on the terminal, with *1..*3 from the file values when given."
  [values]
  ;; The keymap loads on a thread of its own, from its cache when current;
  ;; only that thread loads skal.keys and skal.keymap, and the editor
  ;; waits for it.
  (let [_ (reset! st/keymap (future (require 'skal.keycache) ((resolve 'skal.keycache/prepared))))
        restore (echo-off!)
        _ (require 'skal.prompt)
        _ (reset! (pv 'restore-tty) restore)
        _ ((pv 'print-early!))
        ;; In a Rex pane, report skal for program resume while the
        ;; terminal is still ours alone to write to.
        _ (when (get @st/env "OSC7577_TOKEN")
            (when-let [s ((requiring-resolve 'skal.resume/report) true)] (print s) (flush)))
        _ (setup-user-ns!)
        _ (when values (restore-values! values))
        _ (require 'skal.repl)]
    (reset! st/tty 0)
    ;; Ignore SIGTSTP, SIGTTOU, SIGTTIN and SIGQUIT; lead our own process group
    ;; and own the terminal. skal.posix would cost 4 ms to load here.
    (doseq [s [20 22 21 3]] (libc "signal" [:int :pointer] :pointer s (ffi/segment 1)))
    (libc "setpgid" [:int :int] :int 0 0)
    (reset! st/shell-pgid (libc "getpgrp" [] :int))
    (libc "tcsetpgrp" [:int :int] :int 0 @st/shell-pgid)
    ;; The pane closes (SIGHUP) or SIGTERM: bb runs its exit hooks, and this
    ;; one hangs up every job, as bash does, so none outlives the shell.
    (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable hangup-on-exit!))
    (load-config!)
    (try ((requiring-resolve 'skal.repl/repl))
         (finally ((pv 'restore-tty!))))))

(defn -main [& args]
  ;; Refresh env and cwd from the live OS process (essential when skal
  ;; namespaces were baked into a static snabb core image).
  (reset! st/env (into (sorted-map) (System/getenv)))
  (reset! st/cwd (System/getProperty "user.dir"))
  (when (seq args) (setup-user-ns!))
  (let [code (case (first args)
               ("-v" "--version") (do (println "skal" version) 0)
               "--restore-values" (if (= 1 (libc "isatty" [:int] :int 0))
                                    (interactive! (second args))
                                    0)
               "-c" (do (load-config!) (run-lines (clojure.string/split-lines (or (second args) ""))))
               nil (if (= 1 (libc "isatty" [:int] :int 0))
                     (interactive! nil)
                     (do (setup-user-ns!) (run-lines (line-seq (java.io.BufferedReader. *in*)))))
               (run-lines (clojure.string/split-lines (slurp (first args)))))]
    (shutdown-agents)
    (System/exit (or code 0))))
