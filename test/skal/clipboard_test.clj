(ns skal.clipboard-test
  "pbcopy and pbpaste against a stand-in wl-clipboard (two shell scripts that
  keep the clipboard and the primary selection in files) and a stand-in
  terminal for OSC 52. test/clipboard_session.clj runs them in a pty against
  a real Wayland compositor."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [skal.clipboard :as clip]
            [skal.exec :as ex]
            [skal.parse :as p]
            [skal.state :as st])
  (:import [java.util Base64]))

(def ^:private wl-copy
  "#!/bin/sh
sel=clipboard; for a; do [ \"$a\" = --primary ] && sel=primary; done
rm -f \"$CLIP_DIR/$sel.type\"
cat > \"$CLIP_DIR/$sel\"
")

(def ^:private wl-paste
  "#!/bin/sh
sel=clipboard; types=0
for a; do case $a in --primary) sel=primary;; --list-types) types=1;; esac; done
f=$CLIP_DIR/$sel
[ -e \"$f\" ] || { echo 'Nothing is copied' >&2; exit 1; }
if [ -e \"$f.type\" ]; then
  [ $types = 1 ] && { cat \"$f.type\"; exit 0; }
  echo 'Clipboard content is not available as requested type \"text\"' >&2; exit 1
fi
[ $types = 1 ] && { echo text/plain; exit 0; }
cat \"$f\"
")

(def ^:private dir (atom nil))

(defn- with-clipboard [f]
  (binding [*ns* (create-ns 'user)] (refer-clojure))
  (let [d (str (fs/create-temp-dir {:prefix "skal-clip-"}))
        bin (str d "/bin")
        env @st/env]
    (fs/create-dirs bin)
    (doseq [[n s] {"wl-copy" wl-copy "wl-paste" wl-paste}]
      (spit (str bin "/" n) s)
      (fs/set-posix-file-permissions (str bin "/" n) "rwxr-xr-x"))
    (reset! dir d)
    (reset! st/cwd d)
    (try (f) (finally (reset! st/env env) (fs/delete-tree d)))))

(use-fixtures :each with-clipboard)

(def ^:private base-env
  (into {} (remove #(#{"WAYLAND_DISPLAY" "SSH_CONNECTION" "SSH_TTY" "TMUX" "STY" "TERM_PROGRAM"} (key %))) (System/getenv)))

(defn- desktop!
  "A Wayland desktop with the stand-in wl-clipboard, plus extra env."
  ([] (desktop! {}))
  ([extra] (reset! st/env (merge base-env {"WAYLAND_DISPLAY" "wayland-test" "CLIP_DIR" @dir
                                           "PATH" (str @dir "/bin:" (get base-env "PATH"))} extra))))

(defn- clipboard [sel] (let [f (str @dir "/" sel)] (when (fs/exists? f) (slurp f))))

(defn- run [line]
  (let [out (atom [])]
    [(ex/run-line (p/parse line) {:mode :capture-values :emit #(swap! out conj (if (seq? %) (doall %) %)) :src line}) @out]))

(defn- terminal
  "A stand-in terminal: what pbcopy wrote to it goes in sent; it answers an
  OSC 52 read with reply, or not at all when reply is nil."
  [sent reply]
  {:write (fn [s] (swap! sent conj s) true)
   :query (fn [s] (swap! sent conj s) reply)})

(defn- osc52-text [s]
  (let [[_ sel data] (re-matches #"\u001b\]52;([cp]);(.*)\u0007" s)]
    [sel (String. (.decode (Base64/getDecoder) ^String data) "UTF-8")]))

(deftest copies-text-as-it-is
  (desktop!)
  (testing "a program's lines, one per line, as cat would print them"
    (is (= [0 []] (run "printf 'a\\nb\\n' | pbcopy")))
    (is (= "a\nb\n" (clipboard "clipboard"))))
  (testing "a Clojure string as it is, UTF-8"
    (run "(str \"héllo λ\") | pbcopy")
    (is (= "héllo λ" (clipboard "clipboard"))))
  (testing "a file through <"
    (spit (str @dir "/f.txt") "one\ntwo\n")
    (run "pbcopy < f.txt")
    (is (= "one\ntwo\n" (clipboard "clipboard")))))

(deftest text-that-looks-like-an-option-is-text
  (desktop!)
  (spit (str @dir "/list.md") "- buy milk\n- eggs\n")
  (is (= [0 []] (run "open list.md | pbcopy")))
  (is (= "- buy milk\n- eggs\n" (clipboard "clipboard")))
  (run "(str \"--json\") | pbcopy -p")
  (is (= "--json" (clipboard "primary")))
  (run "(str \"-5 degrees\") | pbcopy --edn")
  (is (= "\"-5 degrees\"\n" (clipboard "clipboard"))))

(deftest copies-data-as-edn-json-or-a-table
  (desktop!)
  (run "[{:name \"a\" :size 1} {:name \"b\" :size 2}] | pbcopy")
  (is (= [{:name "a" :size 1} {:name "b" :size 2}] (read-string (clipboard "clipboard"))))
  (run "[{:name \"a\" :size 1}] | pbcopy --json")
  (is (= "[ {\n  \"name\" : \"a\",\n  \"size\" : 1\n} ]" (clipboard "clipboard")))
  (run "[{:name \"a\" :n 1} {:name \"bb\" :n 22}] | pbcopy --table")
  (is (= ["#  name   n" "─  ────  ──" "0  a      1" "1  bb    22"] (str/split-lines (clipboard "clipboard")))))

(deftest pastes-text-or-data
  (desktop!)
  (spit (str @dir "/clipboard") "{\"a\": [1, 2]}")
  (is (= [0 ["{\"a\": [1, 2]}"]] (run "pbpaste")))
  (is (= [0 [{:a [1 2]}]] (run "pbpaste -d")))
  (is (= [0 [{:a [1 2]}]] (run "pbpaste --json")))
  (is (= [0 [1]] (run "pbpaste --json | :a | (first)")))
  (spit (str @dir "/clipboard") "{:a #{1}}")
  (is (= [0 [{:a #{1}}]] (run "pbpaste -d")))
  (spit (str @dir "/clipboard") "false")
  (is (= [0 [false]] (run "pbpaste -d")))
  (spit (str @dir "/clipboard") "x\ny\n")
  (is (= [0 [["x" "y"]]] (run "pbpaste --lines | (vec)")))
  (is (= "2\n" (ex/capture "pbpaste | wc -l | tr -d ' '"))))

(deftest round-trips
  (desktop!)
  (testing "ls's times come back as #inst"
    (spit (str @dir "/f.txt") "x")
    (run "ls | pbcopy")
    (let [[exit [rows]] (run "pbpaste -d")]
      (is (= 0 exit))
      (is (some #(= "f.txt" (:name %)) rows))
      (is (every? #(instance? java.util.Date (:modified %)) rows))))
  (run "[{:a 1 :b [\"x\"]}] | pbcopy")
  (is (= [0 [[{:a 1 :b ["x"]}]]] (run "pbpaste --edn")))
  (run "[{:a 1}] | pbcopy --json")
  (is (= [0 [[{:a 1}]]] (run "pbpaste -d"))))

(deftest primary-selection
  (desktop!)
  (run "(str \"clip\") | pbcopy")
  (run "(str \"sel\") | pbcopy -p")
  (is (= ["clip" "sel"] [(clipboard "clipboard") (clipboard "primary")]))
  (is (= [0 ["sel"]] (run "pbpaste --primary"))))

(deftest empty-missing-and-non-text
  (desktop!)
  (testing "an empty clipboard is the empty string, and no data"
    (is (= "" (clip/pbpaste nil)))
    (is (nil? (clip/pbpaste "-d" nil))))
  (testing "an image is reported by its types"
    (spit (str @dir "/clipboard") "\u0089PNG")
    (spit (str @dir "/clipboard.type") "image/png\n")
    (is (thrown-with-msg? Exception #"pbpaste: the clipboard holds no text, only image/png" (clip/pbpaste nil))))
  (testing "nothing piped in"
    (is (thrown-with-msg? Exception #"pbcopy: nothing to copy" (clip/pbcopy nil)))
    (is (thrown-with-msg? Exception #"pbcopy: nothing to copy" (run "pbcopy --json"))))
  (testing "unknown options"
    (is (thrown-with-msg? Exception #"pbcopy: unknown option --yaml" (clip/pbcopy "--yaml" "x")))
    (is (thrown-with-msg? Exception #"pbpaste: unknown option --yaml" (run "pbpaste --yaml"))))
  (testing "-d on text that is not data"
    (spit (str @dir "/clipboard") "two words")
    (spit (str @dir "/clipboard.type") "")
    (fs/delete (str @dir "/clipboard.type"))
    (is (thrown-with-msg? Exception #"not JSON or EDN" (clip/pbpaste "-d" nil)))))

(deftest no-clipboard-at-all
  (reset! st/env (assoc base-env "PATH" "/nonexistent"))
  (binding [clip/*terminal* {:write (fn [_] false) :query (fn [_] nil)}]
    (is (thrown-with-msg? Exception #"pbcopy: no clipboard" (clip/pbcopy "x")))
    (is (thrown-with-msg? Exception #"pbpaste: no clipboard" (clip/pbpaste nil))))
  (desktop! {"PATH" "/nonexistent"})
  (binding [clip/*terminal* {:write (fn [_] false) :query (fn [_] nil)}]
    (is (thrown-with-msg? Exception #"install wl-clipboard" (clip/pbcopy "x")))))

(deftest osc52-without-a-display
  (testing "over SSH, with no display: the terminal gets the copy"
    (reset! st/env (assoc base-env "SSH_CONNECTION" "10.0.0.2 5000 10.0.0.1 22"))
    (let [sent (atom [])]
      (binding [clip/*terminal* (terminal sent nil)]
        (clip/pbcopy "héllo")
        (clip/pbcopy "-p" "sel"))
      (is (= [["c" "héllo"] ["p" "sel"]] (map osc52-text @sent)))))
  (testing "pbpaste asks the terminal and decodes its answer"
    (reset! st/env base-env)
    (let [sent (atom [])
          reply (str "\u001b]52;c;" (.encodeToString (Base64/getEncoder) (.getBytes "pasted λ" "UTF-8")))]
      (binding [clip/*terminal* (terminal sent reply)]
        (is (= "pasted λ" (clip/pbpaste nil)))
        (is (= ["\u001b]52;c;?\u0007"] @sent)))))
  (testing "a terminal that does not answer"
    (binding [clip/*terminal* (terminal (atom []) nil)]
      (is (thrown-with-msg? Exception #"no terminal answered an OSC 52 read" (clip/pbpaste nil))))))

(deftest rex-pane-copies-both-ways
  (testing "in a Rex pane both the desktop and the terminal get it, so a"
    "client on another device (the phone) gets it too")
  (desktop! {"TERM_PROGRAM" "rex"})
  (let [sent (atom [])]
    (binding [clip/*terminal* (terminal sent nil)]
      (run "(str \"both\") | pbcopy"))
    (is (= "both" (clipboard "clipboard")))
    (is (= [["c" "both"]] (map osc52-text @sent))))
  (testing "a local terminal on the desktop leaves the terminal alone"
    (desktop!)
    (let [sent (atom [])]
      (binding [clip/*terminal* (terminal sent nil)]
        (run "(str \"local\") | pbcopy"))
      (is (= [] @sent)))))
