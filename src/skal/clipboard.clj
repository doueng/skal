(ns skal.clipboard
  "pbcopy and pbpaste, as on macOS: the system clipboard from the shell.
  Two ways to reach it. A Wayland display (WAYLAND_DISPLAY) with wl-copy and
  wl-paste (wl-clipboard) is the desktop's clipboard. A terminal takes a copy
  by OSC 52 and puts it on the clipboard of the machine it runs on, which is
  the only way to reach yours over SSH or from a Rex pane on another device;
  some answer an OSC 52 read, most refuse or ask first."
  (:require [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [skal.state :as st]
            [skal.table :as table]
            [skal.term :as term]
            [skal.value :as value])
  (:import [java.io File FileOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]))

;; ------------------------------------------------------------ where the clipboard is

(defn- program
  "The file of program name on the shell's PATH, or nil."
  [name]
  (some (fn [d] (let [f (File. ^String d ^String name)] (when (and (.canExecute f) (not (.isDirectory f))) (str f))))
        (str/split (get @st/env "PATH" "") #":")))

(defn- wayland
  "{:copy path :paste path} of wl-clipboard when there is a Wayland display,
  else nil."
  []
  (when-not (str/blank? (get @st/env "WAYLAND_DISPLAY"))
    {:copy (program "wl-copy") :paste (program "wl-paste")}))

(defn- far-terminal?
  "Whether the terminal may be on another machine than the display: an SSH
  session, or a pane of a multiplexer that a remote client can attach to
  (Rex, tmux, screen)."
  []
  (let [e @st/env]
    (boolean (or (some #(not (str/blank? (get e %))) ["SSH_CONNECTION" "SSH_TTY" "TMUX" "STY"])
                 (= "rex" (get e "TERM_PROGRAM"))))))

(defn- tty-write!
  "Writes s to the controlling terminal; false when there is none."
  [^String s]
  (try (with-open [o (FileOutputStream. "/dev/tty")]
         (.write o (.getBytes s StandardCharsets/UTF_8)) (.flush o))
       true
       (catch Exception _ false)))

(def ^:private reply-ms
  "How long pbpaste waits for a terminal to answer an OSC 52 read."
  2000)

(defn- tty-query!
  "Writes query to the terminal on fd 0 and reads its reply, up to BEL or
  ST (ESC \\), raw meanwhile; nil when nothing comes within reply-ms or
  the shell has no terminal."
  [^String query]
  (when @st/tty
    (term/raw!)
    (try
      (term/emit! query)
      (loop [acc (StringBuilder.)]
        (let [b (term/byte-within reply-ms)]
          (cond (or (nil? b) (neg? b)) nil
                (= b 7) (str acc)
                (and (= b 0x5c) (pos? (.length acc)) (= \u001b (.charAt acc (dec (.length acc)))))
                (subs (str acc) 0 (dec (.length acc)))
                :else (recur (.append acc (char b))))))
      (finally (term/restore!)))))

(def ^:dynamic *terminal*
  "How OSC 52 reaches the terminal: :write takes a string and returns
  false when there is no terminal; :query writes one and returns the
  reply. Tests bind a fake."
  {:write tty-write! :query tty-query!})

(defn- osc52 [selection payload] (str "\u001b]52;" selection ";" payload "\u0007"))

(defn- b64 ^String [^String s] (.encodeToString (Base64/getEncoder) (.getBytes s StandardCharsets/UTF_8)))

;; ------------------------------------------------------------ arguments

(defn- split-args
  "[options input]: pbcopy and pbpaste are :skal/input commands, so the
  pipeline passes the input last, nil when nothing is piped in, and every
  word before it is from the command line."
  [args]
  [(set (butlast args)) (last args)])

(defn- fail! [cmd msg] (throw (ex-info (str cmd ": " msg) {:exit 1})))

(defn- check-options [cmd opts known]
  (when-let [bad (first (remove known opts))]
    (throw (ex-info (str cmd ": unknown option " bad "; it takes " (str/join " " (sort known))) {:exit 2}))))

;; ------------------------------------------------------------ pbcopy

(defn- lines? [x] (and (sequential? x) (every? string? x)))

(defn- readable
  "v with times as #inst (java.util.Date) and other objects that print as
  #object as their string, so the EDN it prints reads back."
  [v]
  (walk/postwalk (fn [x] (cond (instance? java.time.Instant x) (java.util.Date. (.toEpochMilli ^java.time.Instant x))
                               (instance? java.time.OffsetDateTime x) (java.util.Date. (.toEpochMilli (.toInstant ^java.time.OffsetDateTime x)))
                               (instance? java.time.ZonedDateTime x) (java.util.Date. (.toEpochMilli (.toInstant ^java.time.ZonedDateTime x)))
                               (or (nil? x) (string? x) (number? x) (keyword? x) (symbol? x) (boolean? x) (char? x) (coll? x)
                                   (instance? java.util.Date x) (instance? java.util.UUID x)) x
                               :else (str x)))
                 v))

(defn text-of
  "The text pbcopy puts on the clipboard for value v: a string as it is,
  lines (a program's output) one per line, other data as EDN, or as fmt
  says: :json, :edn or :table (the table skal shows, without colours)."
  [v fmt]
  (case fmt
    :json (value/to :json v)
    :edn (value/to :edn (readable v))
    :table (str (table/render v {:width Integer/MAX_VALUE :max-rows Integer/MAX_VALUE :color false}) "\n")
    (cond (string? v) v
          (lines? (if (seq? v) (doall v) v)) (value/value->string v)
          (or (number? v) (keyword? v) (boolean? v) (char? v)) (value/value->string v)
          :else (value/to :edn (readable v)))))

(defn- wl-copy! [path text primary?]
  ;; wl-copy forks a child that serves the clipboard and keeps its stdout and
  ;; stderr: a pipe there would never close, so stderr goes to a file.
  (let [err (File/createTempFile "skal-wl-copy" ".err")]
    (try
      (let [r @(apply p/process {:in text :out :discard :err err :env @st/env}
                                (cond-> [path "--type" "text/plain;charset=utf-8"] primary? (conj "--primary")))]
        (when-not (zero? (:exit r))
          (fail! "pbcopy" (str "wl-copy failed: " (str/trim (slurp err))))))
      (finally (.delete err)))))

(defn pbcopy
  "Puts what is piped in on the system clipboard, as text: ls | pbcopy.
  A string or a program's lines go as they are; other data as EDN, or
  --json, or --table for the table skal shows. -p (--primary) sets the
  primary selection, which the middle button pastes. Uses wl-copy with a
  Wayland display; in an SSH session or a Rex or tmux pane it also tells the
  terminal (OSC 52), which reaches the clipboard of the device you type on."
  {:skal/input true}
  [& args]
  (let [[opts in] (split-args args)
        _ (check-options "pbcopy" opts #{"-p" "--primary" "--json" "--edn" "--table"})
        primary? (boolean (some opts ["-p" "--primary"]))
        fmt (some {"--json" :json "--edn" :edn "--table" :table} opts)
        _ (when (nil? in) (fail! "pbcopy" "nothing to copy: pipe into it, as in ls | pbcopy or pbcopy < file"))
        text (text-of in fmt)
        {wl :copy :as w} (wayland)
        osc? (or (nil? wl) (far-terminal?))
        sent? (when osc? ((:write *terminal*) (osc52 (if primary? "p" "c") (b64 text))))]
    (cond wl (wl-copy! wl text primary?)
          sent? nil
          w (fail! "pbcopy" "no terminal, and no wl-copy on PATH (install wl-clipboard)")
          :else (fail! "pbcopy" "no clipboard: no Wayland display and no terminal"))
    nil))

;; ------------------------------------------------------------ pbpaste

(defn- wl-paste [path primary?]
  (let [run (fn [& more] @(apply p/process {:out :string :err :string :env @st/env}
                                           (into (cond-> [path] primary? (conj "--primary")) more)))
        r (run "--no-newline" "--type" "text")
        err (str/trim (:err r))]
    (cond (zero? (:exit r)) (:out r)
          (str/includes? err "Nothing is copied") ""
          :else
          (let [types (remove str/blank? (str/split-lines (str (:out (run "--list-types")))))]
            (if (and (seq types) (not-any? #(or (str/starts-with? % "text/") (#{"TEXT" "STRING" "UTF8_STRING"} %)) types))
              (fail! "pbpaste" (str "the clipboard holds no text, only " (str/join ", " types)))
              (fail! "pbpaste" (str "wl-paste failed: " err)))))))

(defn- osc52-paste [primary?]
  (let [sel (if primary? "p" "c")
        reply ((:query *terminal*) (osc52 sel "?"))
        [_ data] (some->> reply (re-find #"52;[a-z0-9]*;([A-Za-z0-9+/=]*)$"))]
    (if data
      (String. (.decode (Base64/getDecoder) ^String data) StandardCharsets/UTF_8)
      (fail! "pbpaste" (str "no clipboard: no Wayland display with wl-paste, and no terminal answered"
                        " an OSC 52 read (many refuse one); paste with the terminal's paste key")))))

(def ^:private formats
  {"--json" :json "--jsonl" :jsonl "--edn" :edn "--csv" :csv "--tsv" :tsv "--toml" :toml "--lines" :lines})

(defn- guess
  "Text read as JSON, else as EDN; throws when it is neither."
  [text]
  (first (or (try [(value/from :json text)] (catch Exception _ nil))
             (try (let [r (java.io.PushbackReader. (java.io.StringReader. text))
                        v (edn/read r)]
                    (when (= ::end (edn/read {:eof ::end} r)) [v]))
                  (catch Exception _ nil))
             (fail! "pbpaste" "-d: the clipboard is not JSON or EDN; try --lines, --csv or --toml"))))

(defn pbpaste
  "The text on the system clipboard, to print or pipe: pbpaste | wc -l.
  -d (--data) parses it as JSON or EDN; --json, --edn,
  --csv, --tsv, --toml, --jsonl and --lines parse it as that. -p
  (--primary) reads the primary selection. An empty clipboard is \"\".
  Uses wl-paste with a Wayland display, else asks the terminal (OSC 52)."
  {:skal/input true}
  [& args]
  (let [[opts] (split-args args)
        _ (check-options "pbpaste" opts (into #{"-p" "--primary" "-d" "--data"} (keys formats)))
        primary? (boolean (some opts ["-p" "--primary"]))
        wl (:paste (wayland))
        text (if wl (wl-paste wl primary?) (osc52-paste primary?))]
    (cond (some opts ["-d" "--data"]) (when-not (str/blank? text) (guess text))
          (some formats opts) (value/from (some formats opts) text)
          :else text)))
