#!/usr/bin/env bash
# skal's checks: unit and property tests, a scripted terminal session
# (job control, Ctrl+C, Ctrl+Z), the native build's microbenchmarks
# (bench/main.zig, zig build perf), then the benchmarks and their budgets
# (bench/budgets.edn). QUICK=1 runs fewer benchmark rounds.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"
# Zig keeps its own cache (musl, compiler_rt, snabb's C libraries): minutes
# to rebuild, and nothing of the shell's.
export ZIG_GLOBAL_CACHE_DIR=${ZIG_GLOBAL_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/zig}
# Sessions and benchmarks write history here, not into yours.
export XDG_DATA_HOME=$(mktemp -d)
export XDG_CACHE_HOME=$XDG_DATA_HOME/cache
trap 'rm -rf "$XDG_DATA_HOME"' EXIT

echo '== tests'
bb -cp src:test -m skal.test-runner

echo '== native build reaches into no other project (virke-guard)'
# deps/snabb links a snabb checkout, as Tern and segel's do; Zig 0.17.1 from its zig.scm.
if [ ! -e deps/snabb ] && [ -d ../snabb ]; then mkdir -p deps && ln -sfn "$PWD/../snabb" deps/snabb; fi
if command -v guix >/dev/null && [ -e deps/snabb/zig.scm ]; then
  guix shell -e "(load \"$PWD/deps/snabb/zig.scm\")" -- zig build test
  echo '== microbenchmarks on snabb (bench/main.zig): no allocation where none is allowed, no regression'
  # Instructions and allocations per op against bench/baseline.json (zig build
  # bench -- --save-baseline after a change meant to move them); QUICK skips
  # the regression gate. Before measuring, bench/main.zig checks that
  # native/width.zig and skal.width's Clojure agree on 5000 random strings.
  # Then skal.width's own budget: a line of ASCII and a prompt seen before
  # take under 1 us, natively (build/skal) and in Clojure (snabb-bb).
  if [ -n "${QUICK:-}" ]; then steps=check-allocations; else steps='check-allocations perf'; fi
  guix shell -e "(load \"$PWD/deps/snabb/zig.scm\")" -- zig build $steps
  bb -e '(let [rs (-> (slurp (str (or (System/getenv "XDG_STATE_HOME") (str (System/getProperty "user.home") "/.local/state")) "/virke/bench/skal/latest.json"))
                      cheshire.core/parse-string (get "results"))
               over (for [n ["width/ascii-60" "width/prompt-lambda-60" "clj-width/ascii-60" "clj-width/prompt-lambda-60"]
                          :let [r (some #(when (= n (get % "name")) %) rs)]
                          :when (or (nil? r) (>= (get r "median") 1000))]
                      n)]
           (when (seq over) (println "over the 1 us budget, or not measured:" over) (System/exit 1))
           (println "skal.width under 1 us"))'
else echo 'SKIPPED: needs guix and deps/snabb'; fi

echo '== pbcopy and pbpaste in a pty (a headless Wayland compositor, OSC 52)'
# test/clipboard_session.clj drives skal through snabb.pty; segel --headless
# or sway gives it a real clipboard of its own, else that part is skipped.
if snabb -e "(require 'snabb.pty)" >/dev/null 2>&1; then snabb test/clipboard_session.clj
else echo 'SKIPPED: this snabb has no snabb.pty'; fi

echo '== terminal session (job control)'
# No init.clj here, so the λ that leads the prompt is the built-in default.
mkdir -p "$XDG_DATA_HOME/noconfig"
out=$(XDG_CONFIG_HOME=$XDG_DATA_HOME/noconfig python3 -I bench/pty.py script '\u00a0  ' test/session/jobctl.json -- bb -cp src -m skal.main)
for want in 'λ' '[1] stopped' 'status=130' 'interrupted'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing '$want'"; exit 1; fi
done
# Cursor rules: hidden in insert mode, underscore in normal mode (after
# Escape), the terminal's own cursor while a command runs.
for want in $'\e[?25l' $'\e[?25h\e[4 q' $'\e[?25h\e[0 q'; do
  if ! grep -qF "$want" <<<"$out"; then echo "session: missing cursor code $(printf %q "$want")"; exit 1; fi
done
echo 'session ok'

echo '== instant prompt and type-ahead'
# Keys typed under the instant prompt are drawn once, by the editor (the
# kernel echo is off until then), and the terminal's echo is back on exit.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/typeahead.json -- \
  bash -c 'bb -cp src -m skal.main; echo TTY $(stty -a | grep -oE "(^| )-?echo( |$)")')
before=${out%%$'\e[J'*}
if grep -qF 'typed-ahead' <<<"$before"; then echo 'type-ahead: echoed before the editor drew it'; exit 1; fi
if ! grep -qF 'TTY echo' <<<"$out"; then echo 'type-ahead: terminal echo not restored on exit'; exit 1; fi
echo 'type-ahead ok'

echo '== history prefix search, exit with jobs'
# Up recalls lines starting with what is typed (fish); the first exit with a
# job left warns, the second hangs the job up.
python3 -I bench/pty.py script '\u00a0  ' test/session/history.json -- \
  bash -c 'bb -cp src -m skal.main; echo SLEEPS $(pgrep -fx "sleep 30" | wc -l)' >/dev/null
echo 'history ok'

echo '== multi-line Clojure'
# Enter in an open form indents a new line; Enter on a blank line closes the
# forms by their indentation (skal.parinfer) and runs them.
python3 -I bench/pty.py script '\u00a0  ' test/session/multiline.json -- bb -cp src -m skal.main >/dev/null
echo 'multi-line ok'

echo '== balanced parens and ='
# Typing keeps brackets paired outside strings and comments, Backspace
# deletes an empty pair, a paste stays as pasted, and == in normal mode
# formats the form at the cursor (test/vt.py reads the screen).
python3 -I test/paren_session.py

echo '== wide text: the cursor where Ghostty draws'
# CJK, emoji ZWJ sequences, flags, keycaps and Indic conjuncts typed in a
# pty, replayed through libghostty-vt: the cursor ends just after the text
# and each Left lands on a character's first cell. Exit 2: no libghostty-vt.
status=0; python3 -I test/width_session.py || status=$?
if [ $status = 2 ]; then echo 'skip: no libghostty-vt (guix build libghostty-vt)'; elif [ $status != 0 ]; then exit $status; fi

echo '== keys (fish defaults, Rex encodings, bracketed paste, Ctrl+X Ctrl+E)'
# Ctrl+W, Ctrl+A, Alt+F, Ctrl+E, Ctrl+Y, Alt+., Ctrl+U, Alt+B, Ctrl+K, Shift+Enter
# as Rex sends it (CSI 27;2;13~), Alt+Up (CSI 1;3A), Ctrl+X Ctrl+E through
# \$VISUAL, a bracketed paste, Ctrl+L, Ctrl+D, Ctrl+C and Ctrl+Z at the prompt,
# and Ctrl+D on an empty line ending the shell. Each step waits for its output.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/keys.json -- \
  env VISUAL='sed -i s/before-edit/after-edit/' bash -c 'bb -cp src -m skal.main; echo SHELL-ENDED')
if ! grep -qF 'SHELL-ENDED' <<<"$out"; then echo 'keys: Ctrl+D did not end the shell'; exit 1; fi
if tr -d '\r' <<<"$out" | grep -qx 'never-ran'; then echo 'keys: Ctrl+C ran the line'; exit 1; fi
echo 'keys ok'

# Local paths (local.edn, ignored by git; see local.example.edn).
local() { bb -e "(print (or (get (try (read-string (slurp \"local.edn\")) (catch Exception _ nil)) $1) \"\"))"; }

if command -v quint >/dev/null; then
  echo '== Quint models (verify/quint) and model-based tests'
  if [ -n "${QUINT_SRC:-$(local :quint-src)}" ]; then
    # Typecheck, tests and a seeded simulation of every model; TLC too unless QUICK.
    bb verify:quint ${QUICK:+--quick}
  else
    echo 'skipping bb verify:quint: no QUINT_SRC or :quint-src in local.edn'
  fi
  # Quint traces replayed on the real editor, Enter, and job control (in a pty).
  bb -cp src:test -m skal.test-runner skal.editor-mbt-test skal.reader-mbt-test
  bash test/jobs_mbt.sh
fi

if [ -r "$HOME/.guix-home/setup-environment" ]; then
  echo '== stripped environment'
  # Started with almost no environment, as a Rex autostart does, skal loads
  # the Guix session's variables before the first line runs.
  python3 -I bench/pty.py script '\u00a0  ' test/session/stripped_env.json -- \
    env -i HOME="$HOME" PATH="$PATH" TERM=xterm-256color bb -cp src -m skal.main >/dev/null
  echo 'stripped env ok'
fi

echo '== fish habits'
# Ctrl+O and Tab at an empty prompt walk the folder history, .. climbs, !!
# and !$ recall the last line and its last word, Tab elsewhere completes.
out=$(python3 -I bench/pty.py script '\u00a0  ' test/session/fish_habits.json -- bb -cp src -m skal.main)
n=$(grep -cF $'\e[0 qBANG-OUT' <<<"$out" || true)
if [ "$n" != 3 ]; then echo "fish habits: !! and !\$ ran $n of 3 times"; exit 1; fi
echo 'fish habits ok'

echo '== resize'
# After the window shrinks (SIGWINCH) the next table fits the new width.
python3 -I bench/pty.py script '\u00a0  ' test/session/resize.json -- bb -cp src -m skal.main | python3 -I test/resize_check.py

echo '== Clojure jobs'
# (form) & runs on a thread: reported at a prompt with its value in *1; fg
# waits for one, where Ctrl+Z does nothing and Ctrl+C interrupts it (130).
python3 -I bench/pty.py script '\u00a0  ' test/session/clj_jobs.json -- bb -cp src -m skal.main >/dev/null
echo 'Clojure jobs ok'

echo '== hangup and SIGTERM'
# Closing the pane or SIGTERM ends the shell and every job it started.
python3 -I test/hangup_session.py

echo '== a day in the life'
bash test/day_in_the_life.sh

echo '== streaming'
# A slow endless stream prints as it comes, and Ctrl+C ends it.
python3 -I bench/pty.py script '\u00a0  ' test/session/stream.json -- bb -cp src -m skal.main >/dev/null
echo 'streaming ok'

echo '== value-aware completion'
# Tab after : offers the keys of what flows in: ls's, before it ran.
python3 -I bench/pty.py script '\u00a0  ' test/session/complete.json -- bb -cp src -m skal.main >/dev/null
echo 'completion ok'

echo '== Rex pane: job control, and the autosuggestion stays on the input line'
# skal in panes of a throwaway Rex server, as rexdrive scenarios (guix's
# desktop/build/rexdrive): the prompt, Ctrl+Z, fg, Ctrl+C and Alt+Space; and
# T330's history autosuggestion, each screen and cursor against
# test/rex/golden. Exit 2 means no rexdrive was found: skipped.
status=0; bb test/rex_session.clj || status=$?
if [ $status = 2 ]; then echo 'skip: no rexdrive (REXDRIVE or :rexdrive in local.edn)'; elif [ $status != 0 ]; then exit $status; fi

echo '== benchmarks'
bb bench/bench.clj ${QUICK:+--quick}
