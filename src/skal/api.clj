(ns skal.api
  "What the user namespace sees. Each function loads its implementation on
  first use, so start-up stays small."
  (:require [skal.state :as st]))

(defmacro ^:private lazy-fn [name sym doc]
  `(defn ~name ~doc [& args#] (apply (requiring-resolve '~sym) args#)))

(lazy-fn ls skal.builtins/ls "Files of directories as maps (:name :type :size :modified :mode). (ls), (ls \"-a\" \"/tmp\")")
(lazy-fn ps skal.builtins/ps "Processes as maps, read lazily from /proc.")
(lazy-fn df skal.builtins/df "Mounted file systems as maps.")
(lazy-fn find-files skal.builtins/find-files "Recursive file maps with :path. (find-files \"src\" \"-name\" \"*.clj\")")
(lazy-fn open skal.builtins/open "Reads a file, parsing .json .edn .csv .tsv .toml .jsonl into data.")
(lazy-fn http-get skal.builtins/http-get "GETs a URL; JSON bodies become data.")
(lazy-fn sys skal.builtins/sys "Host, kernel, uptime, memory and load.")
(lazy-fn du skal.builtins/du "Disk use as {:path :size :files} per entry of the folder, or per path given.")
(lazy-fn http skal.builtins/http "(http :post url body): get post put patch delete head; JSON in and out.")
(lazy-fn git-status skal.builtins/git-status "Changed paths as {:path :staged :worktree}; (meta (git-status)) has the branch.")
(lazy-fn jj-status skal.builtins/jj-status "The working-copy change's paths as {:path :status}; its ids are the metadata.")
(lazy-fn jj-log skal.builtins/jj-log "Revisions as maps; args go to jj log: (jj-log \"-r\" \"trunk()..@\").")
(lazy-fn services skal.builtins/services "Your Shepherd services as {:service :state}.")
(lazy-fn which skal.builtins/which "What names run, as {:name :kind :path}; -a lists every match: (which \"-a\" \"ls\").")
(lazy-fn from skal.value/from "(from :json text) parses :json :jsonl :edn :csv :tsv :toml :lines.")
(lazy-fn to skal.value/to "(to :csv rows) prints :json :jsonl :edn :csv :tsv.")
(lazy-fn parse skal.parsers/parse "(parse :df text) parses a program's output: :columns :df :ps :free :kv :ls-l :git-status :jj-diff :herd :pairs :passwd :mount :env.")
(lazy-fn table skal.table/render "(table v {:width 80}) renders v as the shell would.")

(defmacro ^:private lazy-std
  "Each name in skal.std/names as a fn that loads skal.std on first use;
  :skal/impl names the real fn, whose doc help shows."
  [& names]
  `(do ~@(for [n names]
           `(defn ~(vary-meta n assoc :skal/impl (list 'quote (symbol "skal.std" (name n)))) [& args#]
              (apply (requiring-resolve '~(symbol "skal.std" (name n))) args#)))))

(lazy-std where select reject column columns sort-desc top uniq uniq-by count-by group-rows sum avg stats
          rename insert update-col compact enumerate find-text transpose length each default flatten-rows window ago)

(lazy-fn help skal.help/help "(help), (help \"where\"), (help \"commands\"): the rules, one doc, or all commands.")
(lazy-fn describe skal.help/describe "What a value is: (describe (ls)) gives \"lazy seq of 23 maps {:name string, ...}\".")
(lazy-fn explore skal.explore/explore "Interactive TUI explorer for structured values (defaults to *1). Also bound to Alt+E.")

(defn sh
  "Runs a command line and returns its stdout as a string. Throws on a
  non-zero exit. (sh \"git rev-parse HEAD\")"
  [cmdline]
  ((requiring-resolve 'skal.exec/capture) cmdline))

(defn lines
  "Runs a command line and returns its stdout as a vector of lines. Given
  lines (a program's output as a stage, cat f | lines), returns them."
  [cmdline]
  (if (string? cmdline)
    (clojure.string/split-lines (sh cmdline))
    (seq cmdline)))

(defn sh-ok?
  "Runs a command line quietly; true when it exits 0."
  [cmdline]
  (try (sh cmdline) true (catch clojure.lang.ExceptionInfo _ false)))

(defn run
  "Runs a command line attached to the terminal, as typing it would.
  Returns its exit code."
  [cmdline]
  ((requiring-resolve 'skal.exec/run-line) ((requiring-resolve 'skal.parse/parse) cmdline)
   {:mode :interactive :src cmdline}))

(defn getenv ([] @st/env) ([k] (get @st/env (name k))))
(defn setenv! [k v] (swap! st/env assoc (name k) (str v)) v)
(defn cwd [] @st/cwd)

(defn defalias
  "Makes name expand to a command line: (defalias \"ll\" \"ls -lh\")."
  [name expansion]
  (swap! st/aliases assoc (str name) expansion) nil)

(defn defcmd
  "Makes name a command that calls f with its string arguments (and the
  pipeline input last, when there is one): (defcmd \"hello\" (fn [who] (str \"hi \" who)))"
  [name f]
  (swap! st/commands assoc (str name) f) nil)

(defn set-prompt!
  "Sets the prompt to (f), a string with ANSI styles allowed."
  [f]
  (reset! st/prompt-fn f) nil)

(defn set-balanced-parens!
  "Whether typing ( [ { or \" in a Clojure line inserts its closer, and
  Backspace in an empty pair deletes both; on by default. (set-balanced-parens! false)"
  [on?]
  (reset! st/balanced-parens? (boolean on?)) nil)

(defn set-prompt-symbol!
  "Sets the symbol that leads the default prompt, before the folder, such
  as \">\", \"$\" or \"🐟\"; λ by default."
  [s]
  (reset! st/prompt-symbol (str s)) nil)
