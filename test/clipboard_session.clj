#!/usr/bin/env snabb
;; pbcopy and pbpaste typed in a pty, as a person would. With a headless
;; Wayland compositor (segel --headless, or sway on the headless backend) in
;; a runtime folder of its own, they go through the real wl-copy and
;; wl-paste and the test reads and sets that clipboard from outside skal;
;; without one that part is skipped. Then OSC 52: an SSH session with no
;; display, where the copy is an escape sequence to the terminal and the
;; paste is the terminal's answer to one, and a Rex pane, which sends both.
;; Run from the project root by ./check.sh.
(ns clipboard-session
  (:require [babashka.process :as p]
            [clojure.string :as str]
            [snabb.pty :as pty])
  (:import [java.util Base64]))

(def latin1 "ISO-8859-1")
(defn- ->b [^String s] (String. (.getBytes s "UTF-8") latin1))
(defn- b64 [^String s] (.encodeToString (Base64/getEncoder) (.getBytes s "UTF-8")))
(def mark "\u00a0  ")
(defn- fail! [msg] (binding [*out* *err*] (println msg)) (System/exit 1))

(def queries
  ;; What skal asks a terminal at start, answered as Ghostty does.
  [[#"\x1b\[0?c" "\u001b[?62;22c"] [#"\x1b\[6n" "\u001b[1;1R"]])

(defn- fs-tmp [] (str (java.nio.file.Files/createTempDirectory "skal-clip-" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn session [env]
  (let [cfg (str (fs-tmp) "/config")
        env (merge (into {} (remove #(#{"WAYLAND_DISPLAY" "SSH_CONNECTION" "SSH_TTY" "TMUX" "STY" "TERM_PROGRAM"} (key %)))
                            (System/getenv))
                   {"TERM" "xterm-256color" "XDG_CONFIG_HOME" cfg} env)]
    {:p (pty/spawn ["snabb" "-cp" "src" "-m" "skal.main"] {:rows 40 :cols 120 :env env})
     :buf (StringBuilder.) :answered (volatile! 0) :replies (atom {})}))

(defn- send! [s ^String text] (pty/write (:p s) (.getBytes (->b text) latin1)))

(defn- pump [{:keys [p ^StringBuilder buf answered replies] :as s} ms]
  (let [data (pty/read p {:timeout-ms ms})]
    (when (nil? data) (fail! (str "skal exited: " (pr-str (str buf)))))
    (when (pos? (alength ^bytes data))
      (.append buf (String. ^bytes data latin1))
      (let [fresh (subs (str buf) @answered)]
        (doseq [[rx reply] (concat queries @replies) _ (re-seq rx fresh)]
          (pty/write p (.getBytes (->b reply) latin1)))
        (vreset! answered (.length buf))))))

(defn wait-for
  "Waits up to 10 s for text after position from; returns where it ends."
  [s text from]
  (let [needle (->b text) end (+ (System/currentTimeMillis) 10000)]
    (loop []
      (let [i (str/index-of (str (:buf s)) needle from)]
        (cond i (+ i (count needle))
              (> (System/currentTimeMillis) end)
              (fail! (str (pr-str text) " not seen; tail=" (pr-str (let [b (str (:buf s))] (subs b (max 0 (- (count b) 600)))))))
              :else (do (pump s 100) (recur)))))))

(defn type-line!
  "Types line and waits for the next prompt; returns the output between."
  [s line]
  (let [from (.length ^StringBuilder (:buf s))]
    (send! s (str line "\r"))
    ;; The line's last frame ends bracketed paste; the next prompt follows.
    (let [ran (wait-for s "\u001b[?2004l" from)
          end (wait-for s mark ran)]
      (subs (str (:buf s)) from end))))

(defn- settle!
  "Reads until nothing more comes for 300 ms."
  [{:keys [^StringBuilder buf] :as s}]
  (loop [n (.length buf)]
    (pump s 300)
    (when (> (.length buf) n) (recur (.length buf)))))

(defn- start!
  "skal on a pty with env, once its editor has drawn the prompt (the
  instant prompt comes first and is redrawn)."
  [env]
  (let [s (session env)] (wait-for s "\u001b[?2004h" 0) (settle! s) s))

(defn- check
  "Reports what; fails with the output when out does not have want."
  [what out want]
  (if (str/includes? out (->b want)) (println "ok:" what) (fail! (str "FAILED: " what "; wanted " (pr-str want) " in " (pr-str out)))))

;; ------------------------------------------------------------ a Wayland desktop

(defn- which [n] (some #(let [f (java.io.File. ^String % ^String n)] (when (.canExecute f) (str f)))
                       (str/split (System/getenv "PATH") #":")))

(defn compositor!
  "A headless compositor in a fresh runtime folder: {:env :proc}, or nil."
  []
  (when (and (which "wl-copy") (which "wl-paste"))
    (let [rt (fs-tmp)
          env (merge (into {} (System/getenv)) {"XDG_RUNTIME_DIR" rt "WAYLAND_DISPLAY" ""})
          cmd (cond (which "segel") ["segel" "--headless"]
                    (which "sway") ["sway" "-c" "/dev/null"])]
      (when cmd
        (let [proc (apply p/process {:env (cond-> env (= "sway" (first cmd)) (assoc "WLR_BACKENDS" "headless" "WLR_LIBINPUT_NO_DEVICES" "1"))
                                     :out :discard :err :discard} cmd)
              sock (loop [i 0]
                     (or (first (filter #(re-matches #"wayland-\d+" %) (seq (.list (java.io.File. rt)))))
                         (when (< i 100) (Thread/sleep 100) (recur (inc i)))))]
          (when sock
            (Thread/sleep 300)
            {:proc proc :env {"XDG_RUNTIME_DIR" rt "WAYLAND_DISPLAY" sock} :name (first cmd)}))))))

(defn- wl
  "Runs wl-copy or wl-paste on env's display. wl-copy's child keeps its
  output open, so nothing is read from it."
  [env & args]
  (let [env (merge (into {} (System/getenv)) env)]
    (if (= "wl-paste" (first args))
      (apply p/sh {:env env} args)
      @(apply p/process {:env env :out :discard :err :discard} args))))

(defn desktop []
  (if-let [{:keys [proc env name]} (compositor!)]
    (try
      (println "== Wayland, through" name)
      (let [s (start! env)]
        (type-line! s "printf 'héllo\\nworld\\n' | pbcopy")
        (check "a program's output reaches the clipboard" (->b (:out (wl env "wl-paste" "-n"))) "héllo\nworld\n")
        (type-line! s "ls | pbcopy")
        (check "data is copied as EDN" (subs (:out (wl env "wl-paste" "-n")) 0 7) "({:name")
        (wl env "wl-copy" "from outside")
        (check "pbpaste prints what another program copied" (type-line! s "pbpaste") "from outside")
        (wl env "wl-copy" "[{\"n\": 41}]")
        (check "pbpaste -d gives data to a pipeline" (type-line! s "pbpaste -d | :n | (map inc)") "42")
        @(p/process {:env (merge (into {} (System/getenv)) env) :in "\u0089PNG" :out :discard :err :discard} "wl-copy" "--type" "image/png")
        (check "an image is refused by name" (type-line! s "pbpaste") "holds no text, only image/png")
        (wl env "wl-copy" "--clear")
        (let [out (type-line! s "pbpaste")]
          (if (str/includes? out "pbpaste:") (fail! (str "FAILED: an empty clipboard is an error: " (pr-str out))) (println "ok: an empty clipboard prints nothing")))
        (pty/close (:p s)))
      (println "== a Rex pane on that desktop: the terminal gets the copy too, for a client on another device")
      (let [s (start! (assoc env "TERM_PROGRAM" "rex"))]
        (check "OSC 52 is sent in a Rex pane" (type-line! s "(str \"to the phone\") | pbcopy") (str "\u001b]52;c;" (b64 "to the phone") "\u0007"))
        (check "and the desktop has it" (:out (wl env "wl-paste" "-n")) "to the phone")
        (pty/close (:p s)))
      (finally (p/destroy-tree proc)))
    (println "skip: no headless Wayland compositor (segel or sway) or no wl-clipboard")))

;; ------------------------------------------------------------ OSC 52

(defn ssh []
  (println "== OSC 52, over SSH with no display")
  (let [s (start! {"SSH_CONNECTION" "10.0.0.2 5000 10.0.0.1 22"})]
    (check "pbcopy tells the terminal" (type-line! s "(str \"över ssh\") | pbcopy") (str "\u001b]52;c;" (b64 "över ssh") "\u0007"))
    (check "-p names the primary selection" (type-line! s "(str \"sel\") | pbcopy -p") (str "\u001b]52;p;" (b64 "sel") "\u0007"))
    (swap! (:replies s) assoc #"\x1b\]52;c;\?\x07" (str "\u001b]52;c;" (b64 "from the phone") "\u0007"))
    (check "pbpaste reads the terminal's answer" (type-line! s "pbpaste | (clojure.string/upper-case)") "FROM THE PHONE")
    (reset! (:replies s) {})
    (check "a terminal that does not answer is reported" (type-line! s "pbpaste") "no terminal answered")
    (check "the editor works after the read" (type-line! s "(+ 1 2)") "3")
    (pty/close (:p s))))

(desktop)
(ssh)
(println "clipboard session ok")
